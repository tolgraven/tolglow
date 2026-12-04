(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.test :as test]
         '[clojure.walk :as walk]
         '[tolglow.perf.pixel-modifiers :as pixels]
         '[tolglow.show :as show]
         '[tolglow.typed-layers-host-test])

(import '[java.nio.charset StandardCharsets]
        '[java.security MessageDigest]
        '[java.util HexFormat])

(defn fixture [name]
  (deref (ns-resolve 'tolglow.typed-layers-host-test name)))

(def frame-count 40)
(def case-order [:keyhole :keyhole-translucent :hue :shade :guard :guard-sparkle :guard-hdr])
(def timed-cases #{:keyhole :keyhole-translucent})
(def typed-route {:afterglow.render.typed-layers/typed true})
(def old-rich-fallback {:afterglow.render.typed-layers/fallback :member-writes})

(defn check! [condition message data]
  (when-not condition
    (throw (ex-info message data))))

(defn sample [case-id spec route timed?]
  (let [runtime ((fixture 'runtime) spec false (not= route {}))
        tick! show/tick!
        times (volatile! [])
        time-tick! (fn [runtime time]
                     (let [start (System/nanoTime)
                           output (tick! runtime time nil)
                           elapsed (- (System/nanoTime) start)]
                       (vswap! times conj elapsed)
                       output))
        assertions (ref test/*initial-report-counters*)
        capture (fn []
                  (binding [test/*report-counters* assertions]
                    (mapv (fn [index]
                            (let [packets ((fixture 'tick-capture) runtime index (:cues spec))
                                  {:keys [values target-order]} (:output @(:state runtime))
                                  actual-route ((fixture 'composition) runtime)
                                  context {:case case-id :frame (inc index)}]
                              (check! (= route actual-route) "Unexpected composition path"
                                      (assoc context :expected route :actual actual-route))
                              (check! (and (= (fixture 'fixture-ids) target-order)
                                           (= (set target-order) (set (keys values))))
                                      "Expected the full rich fixture output" context)
                              {:values values :target-order target-order :packets packets}))
                          (range frame-count))))]
    (try
      (let [frames (if timed? (with-redefs [show/tick! time-tick!] (capture)) (capture))]
        (check! (zero? (+ (:fail @assertions) (:error @assertions)))
                "Stock capture fixture reported failed assertions" {:case case-id :counts @assertions})
        (check! (= (if timed? frame-count 0) (count @times))
                "Unexpected timing sample count" {:case case-id :count (count @times)})
        {:frames frames :ns @times})
      (finally (show/stop! runtime)))))

(defn verify-frames! [case-id reference candidate]
  (check! (= (count reference) (count candidate) frame-count) "Frame count changed" {:case case-id})
  (doseq [[index a b] (map vector (range) reference candidate)]
    (let [context {:case case-id :frame (inc index)}]
      (check! (= (:values a) (:values b)) "Rich fixture values changed" context)
      (check! (= (:target-order a) (:target-order b)) "Target order changed" context)
      (check! (pixels/packets-equal? (:packets a) (:packets b)) "ArtDMX packet changed" context))))

(defn canonical [value]
  (walk/postwalk (fn [node] (if (map? node) (into (sorted-map) node) node)) value))

(defn frame-digests [frames]
  (let [rich (MessageDigest/getInstance "SHA-256")
        packets (MessageDigest/getInstance "SHA-256")
        hex (HexFormat/of)]
    (doseq [{:keys [target-order values] captured :packets} frames]
      (let [^String line (str (pr-str (canonical [target-order values])) "\n")]
        (.update rich (.getBytes line StandardCharsets/UTF_8)))
      (doseq [universe (sort (keys captured))]
        (.update packets ^bytes (get captured universe))))
    {:rich-state-sha256 (.formatHex hex (.digest rich))
     :artdmx-sha256 (.formatHex hex (.digest packets))}))

(defn write-packets! [directory case-id frames]
  (with-open [out (io/output-stream (io/file directory (str (name case-id) ".artdmx")))]
    (doseq [{:keys [packets]} frames
            universe (sort (keys packets))]
      (.write out ^bytes (get packets universe)))))

(defn report-timing [times]
  (let [ordered (vec (sort times))
        ms (fn [quantile] (/ (nth ordered (dec (long (Math/ceil (* quantile (count ordered)))))) 1e6))]
    {:p50-ms (ms 0.50) :p95-ms (ms 0.95) :p99-ms (ms 0.99)
     :within-25ms (count (filter #(<= % 25000000) times))
     :samples-ns times}))

(let [[variant baseline-file capture-dir] *command-line-args*
      case? (#{"baseline" "candidate"} variant)
      _ (check! case? "Expected baseline or candidate" {:variant variant})
      old-digests (when (= "candidate" variant)
                    (->> (edn/read-string (str "[\n" (slurp baseline-file) "\n]"))
                         (filter #(= :baseline (:kind %)))
                         (map (juxt :case :digests))
                         (into {})))]
  (prn {:kind :environment :variant (keyword variant)
        :tolglow (System/getenv "TOLGLOW_EVIDENCE_TOLGLOW_SHA")
        :afterglow (System/getenv "TOLGLOW_EVIDENCE_AFTERGLOW_SHA")
        :java (System/getProperty "java.version")
        :os [(System/getProperty "os.name") (System/getProperty "os.arch")]
        :processors (.availableProcessors (Runtime/getRuntime))
        :max-heap-bytes (.maxMemory (Runtime/getRuntime))
        :java-tool-options (System/getenv "JAVA_TOOL_OPTIONS")})
  (doseq [case-id case-order]
    (let [spec ((fixture 'cases) case-id)
          old? (= "baseline" variant)
          route (if (and old? (not= :hue case-id)) old-rich-fallback typed-route)
          reference (:frames (sample case-id spec {} false))
          specialized (:frames (sample case-id spec route false))]
      (verify-frames! case-id reference specialized)
      (when (and capture-dir (timed-cases case-id))
        (write-packets! capture-dir case-id specialized))
      (let [digests (frame-digests reference)
            row {:case case-id :typed-enabled-route route :frames frame-count
                 :artdmx-packets (* frame-count (count (fixture 'expected-universes)))
                 :digests digests}]
        (if old?
          (prn (assoc row :kind :baseline))
          (do
            (check! (= digests (old-digests case-id)) "Pinned baseline digests changed"
                    {:case case-id :old (old-digests case-id) :current digests})
            (prn (assoc row :kind :candidate :matches-pinned-baseline true))
            (when (timed-cases case-id)
              (doseq [[pass mode] (map vector (iterate inc 1) [:general :typed :typed :general])]
                (let [expected (if (= :typed mode) typed-route {})
                      {:keys [frames ns]} (sample case-id spec expected true)]
                  (verify-frames! case-id reference frames)
                  (prn (merge (dissoc row :typed-enabled-route :digests)
                              {:kind :timing :mode mode :pass pass :route expected}
                              (report-timing ns)))))))))))
  (when capture-dir
    (write-packets! capture-dir :wash
                    (:frames (sample :wash {:cues [:wash]} {} false)))))
