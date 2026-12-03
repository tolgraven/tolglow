(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.show.recovery :as recovery]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])
(import '[java.io File PushbackReader StringReader]
        '[java.nio ByteBuffer]
        '[java.nio.charset StandardCharsets]
        '[java.nio.file Files LinkOption OpenOption]
        '[java.nio.file.attribute FileAttribute]
        '[java.security MessageDigest]
        '[java.util HexFormat])

(def legacy-path [:extensions :tolglow.signal-tracks/recordings :recordings])

(defn runtime []
  (show/create-runtime {:workers 1 :workspace-options nil
                        :sink {:send! (fn [_ _]) :close! (fn [])}}))

(defn model [rt] (:model @(:state rt)))

(defn commit! [rt receipt t]
  (show/tick! rt t)
  (deref receipt 5000 {:status :timed-out}))

(defn load! [rt ^File file]
  (let [ack (commit! rt (show/load-show! rt (.getPath file)) 125.0)]
    (assert (= :accepted (:status ack)) (pr-str ack))
    ack))

(defn sidecar-directory [^File file] (io/file (str file ".signal-tracks")))

(defn sidecar-file [manual {:keys [hash]}]
  (let [[_ hex] (re-matches #"sha256:([a-f0-9]{64})" hash)]
    (assert hex "The archived filename uses a SHA-256 reference")
    (io/file (sidecar-directory manual) (str hex ".edn"))))

(defn read-fixture-bundle [manual id {:keys [hash bytes summary] :as ref}]
  (assert (and (pos-int? bytes) (< bytes 4096) (= id (:id summary))))
  ;; An intentionally tiny read limit for these known synthetic fixture files.
  (let [path (.toPath ^File (sidecar-file manual ref))
        data (with-open [stream (Files/newInputStream path (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
               (.readNBytes stream (int (inc bytes))))
        observed-hash (str "sha256:" (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") data)))]
    (when-not (and (= bytes (alength data)) (= hash observed-hash))
      (throw (ex-info "The archived reference and file differ" {:code :sidecar-bytes-mismatch :id id})))
    (let [source (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap data)))
          end (Object.)
          options {:readers {} :eof end :default (fn [tag _] (throw (ex-info "Unexpected fixture tag" {:tag tag})))}]
      (with-open [reader (PushbackReader. (StringReader. source))]
        (let [bundle (edn/read options reader)]
          (assert (= id (get-in bundle [:recording :id])))
          (assert (identical? end (edn/read options reader)))
          bundle)))))

(defn load-reference-only [fixture]
  (let [rt (runtime)]
    (try
      (assert (empty? (get-in (model rt) legacy-path)))
      (let [ack (load! rt fixture)
            refs (get-in (model rt) legacy-path)]
        (assert (= 2 (count refs)))
        (assert (empty? (recorder/recordings rt)))
        (assert (every? #(nil? (recorder/bundle rt %)) (keys refs)))
        {:status (:status ack) :ids (sort (keys refs)) :refs refs})
      (finally (show/stop! rt)))))

(defn assert-automatic-recovery [scratch source expected-refs]
  (let [rt (runtime)
        folder (recovery/show-directory scratch (:show-id (model rt)))
        target (io/file folder "recovery.transit")
        owner (recovery/start! (recovery/options {:enabled? false :directory scratch}) false nil nil)]
    (try
      (io/make-parents target)
      (io/copy source target)
      (reset! (:recovery rt) owner)
      (let [ack (commit! rt (show/load-latest-show! rt :recovery) 125.0)]
        (assert (= :accepted (:status ack)) (pr-str ack))
        (assert (= expected-refs (get-in (model rt) legacy-path)))
        (assert (empty? (recorder/recordings rt)))
        {:status (:status ack) :reference-count (count expected-refs) :inline-recording-count 0})
      (finally (show/stop! rt)))))

(let [[fixture-directory profile] *command-line-args*
      suite (io/file fixture-directory)
      manual (io/file suite "manual.show")
      automatic (io/file suite "recovery.transit")
      scratch (.toFile (Files/createTempDirectory "tolglow-sidecar-fixture-" (make-array FileAttribute 0)))
      bare (io/file scratch "bare.show")
      corrupt (io/file scratch "corrupt.show")
      untouched (io/file scratch "untouched.show")
      inline (io/file scratch "inline.show")
      check-order? (= profile "ordered")]
  (try
    (assert (contains? #{"legacy-inline" "ordered"} profile))
    (io/copy manual bare)
    (io/copy manual corrupt)
    (let [{:keys [refs] :as pristine} (load-reference-only manual)
          bundles (into (sorted-map) (map (fn [[id ref]] [id (read-fixture-bundle manual id ref)])) refs)
          [first-id first-ref] (first (sort-by key refs))]
      (assert (= pristine (load-reference-only bare) (load-reference-only automatic)))
      (doseq [[_ ref] refs]
        (let [file (sidecar-file corrupt ref)]
          (io/make-parents file)
          (io/copy (sidecar-file manual ref) file)))
      (let [corrupted-file (sidecar-file corrupt first-ref)
            source (slurp corrupted-file :encoding "UTF-8")]
        (spit corrupted-file (str "[" (subs source 1)) :encoding "UTF-8")
        (assert (= (.length corrupted-file) (:bytes first-ref)))
        (assert (= :sidecar-bytes-mismatch
                   (try (read-fixture-bundle corrupt first-id first-ref)
                        (catch clojure.lang.ExceptionInfo error (:code (ex-data error)))))))
      (assert (= pristine (load-reference-only corrupt)))
      (prn :plain-owner-loads {:full-sidecars :accepted :no-sidecars :accepted :corrupt-sidecar :accepted
                               :reference-ids (:ids pristine) :inline-recordings 0})
      (prn :automatic-owner-load (assert-automatic-recovery scratch automatic refs))
      (let [rt (runtime)]
        (try
          (load! rt manual)
          (show/save-show! rt (.getPath untouched))
          (assert (not (.exists (sidecar-directory untouched))))
          (assert (= pristine (load-reference-only untouched)))
          (prn :ordinary-resave {:references-kept true :copied-sidecars 0})
          (let [receipts (mapv (fn [idx [id bundle]]
                                  [id (select-keys (commit! rt (recorder/store! rt bundle) (+ 250.0 (* idx 125.0)))
                                                   [:status :message])])
                                (range) bundles)]
            (if check-order?
              (do
                (assert (every? #(= :accepted (:status (second %))) receipts) (pr-str receipts))
                (let [{recordings :recordings contents :tracks} (tracks/stored (model rt))]
                  (assert (= 2 (count recordings) (count contents)))
                  (assert (= refs (get-in (model rt) legacy-path))))
                (show/save-show! rt (.getPath inline))
                (assert (not (.exists (sidecar-directory inline))))
                (let [fresh (runtime)]
                  (try
                    (load! fresh inline)
                    (assert (= bundles (into (sorted-map) (map (fn [id] [id (recorder/bundle fresh id)])) (keys bundles))))
                    (prn :inline-round-trip {:recordings (count bundles) :unique-tracks 2
                                             :all-recording-metadata-rows-and-hashes-equal true})
                    (finally (show/stop! fresh)))))
              (do
                (assert (every? #(= :rejected (:status (second %))) receipts) (pr-str receipts))
                (assert (empty? (recorder/recordings rt)))))
            (prn :explicit-order-aware-bundle-put profile receipts))
          (finally (show/stop! rt)))))
    (finally
      (doseq [file (reverse (file-seq scratch))] (io/delete-file file true)))))
(shutdown-agents)
