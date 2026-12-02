(require '[clojure.data.json :as json]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])

(defn check! [condition context]
  (when-not condition (throw (ex-info context {}))))

(defn await! [promise description]
  (let [result (deref promise 30000 ::timeout)]
    (check! (not= ::timeout result) (str "Timed out waiting for " description))
    result))

(defn run-thread! [description f]
  (let [result (promise)
        thread (Thread. (fn [] (try (deliver result {:value (f)})
                                    (catch Throwable error (deliver result {:error error}))))
                        description)]
    (.setDaemon thread true)
    (.start thread)
    (fn [] (let [{:keys [value error]} (await! result description)]
             (if error (throw error) value)))))

(defn capture-bundle [row-count]
  (let [id "level"
        rows (mapv (fn [i] [(/ i 20.0) (* i 25.0) (/ (mod i 128) 127.0) 1.0]) (range row-count))
        track {:id id :source :port :kind :audio :source-id :level :unit :normalized
               :range [0.0 1.0] :rows rows :dropped 0 :truncated? false}
        recording (tracks/new-recording {:id "admission-probe" :attached-to {:kind :rehearsal-take}})]
    (tracks/finish (assoc recording :tracks {id track} :track-order [id] :frames row-count))))

(defn options [] {:model (passage/model 120) :workspace-options nil :recovery false})

(defn thread-name [] (.getName (Thread/currentThread)))

(defn capture-admission [row-count]
  (let [rt (show/create-runtime (assoc (options) :sink {:send! (fn [& _])}))
        bundle (capture-bundle row-count)
        stage (atom :submit)
        original tracks/content-hash
        calls (atom [])]
    (try
      (show/tick! rt 0.0)
      (with-redefs [tracks/content-hash (fn [track]
                                         (swap! calls conj {:stage @stage :thread (thread-name) :rows (count (:rows track))})
                                         (original track))]
        (let [receipt ((run-thread! "capture-submitter" #(recorder/store! rt bundle)))]
          (reset! stage :owner-tick)
          ((run-thread! "capture-owner-tick" #(show/tick! rt 25.0)))
          (let [ack (await! receipt :admission)
                kept? (= bundle (recorder/bundle rt "admission-probe"))]
            (check! (and (= :accepted (:status ack)) kept? (= 1 (count @calls))) "Admission result differed")
            {:input-rows row-count :receipt ack :stored-bundle-matches? kept? :hash-calls @calls})))
      (finally (show/stop! rt)))))

(defn record-progress! [state visited key frame]
  (let [next (swap! state (fn [stage]
                            (if (and (= :blocked (:phase stage)) (number? frame) (pos? frame))
                              (update stage key conj frame)
                              stage)))]
    (when (and (>= (count (:owner-frames next)) 3) (>= (count (:published-frames next)) 3))
      (deliver visited true))))

(defn restore-backup [source bundle]
  (let [rt (show/create-runtime (assoc (options) :sink {:send! (fn [& _])}))]
    (try
      (show/tick! rt 0.0)
      (let [receipt (show/submit! rt :import {:source source})]
        (show/tick! rt 25.0)
        (let [ack (await! receipt :restore)
              restored (recorder/bundle rt "admission-probe")]
          (check! (and (= :accepted (:status ack)) (= bundle restored)) "Backup restore changed the bundle")
          {:receipt-status (:status ack) :utf8-bytes (alength (.getBytes ^String source "UTF-8"))
           :signal-format (get-in restored [:recording :signal-tracks/version])
           :restored-rows (count (:rows (tracks/track restored "level"))) :bundle-matches? (= bundle restored)}))
      (finally (show/stop! rt)))))

(defn capture-blocked-import []
  (let [observed (atom {:phase :starting :owner-frames (sorted-set) :published-frames (sorted-set)})
        visited (promise)
        entered (promise)
        release (promise)
        rt (show/start! (options)
                        (constantly {:send! (fn [_ frame] (record-progress! observed visited :published-frames frame))}))
        bundle (capture-bundle 4096)
        digest tracks/content-hash
        commits (atom [])
        hashes (atom [])
        apply-var (ns-resolve 'tolglow.signal-tracks 'apply-prepared-operation)
        apply-original @apply-var]
    (try
      (show/attach-observer! rt ::committed-frames
                             (fn [] {:frame! (fn [frame]
                                               (record-progress! observed visited :owner-frames
                                                                 (get-in frame [:model :frame-number])))
                                     :events! (fn [& _]) :tracing? (constantly false) :close! (fn [])}))
      (let [process
            (with-redefs-fn {#'tracks/content-hash
                             (fn [track]
                               (swap! hashes conj {:stage :submit :thread (thread-name) :rows (count (:rows track))})
                               (swap! observed assoc :phase :blocked :owner-frame-at-start
                                      (get-in @(:state rt) [:model :frame-number]))
                               (deliver entered true)
                               (await! release :digest-release)
                               (digest track))
                             apply-var
                             (fn [model operation]
                               (let [{:keys [ack] :as result} (apply-original model operation)]
                                 (swap! commits conj {:receipt ack :thread (thread-name)})
                                 result))}
              (fn []
                (let [submit-returned? (atom false)
                      submit (run-thread! "capture-submitter" #(let [receipt (recorder/store! rt bundle)]
                                                               (reset! submit-returned? true) receipt))]
                  (await! entered :caller-blocked)
                  (await! visited :frame-progress)
                  (let [empty-store? (nil? (recorder/bundle rt "admission-probe"))
                        commit-count (count @commits)
                        blocked? (not @submit-returned?)
                        {:keys [owner-frame-at-start owner-frames published-frames]}
                        (first (swap-vals! observed assoc :phase :released))]
                    (check! (and blocked? empty-store? (zero? commit-count)) "Caller or store advanced during suspension")
                    (deliver release true)
                    (let [ack (await! (submit) :prepared-owner-commit)
                          model (:model @(:state rt))
                          stored (tracks/stored-bundle model "admission-probe")]
                      (check! (and (= :accepted (:status ack)) (= bundle stored) (= 1 (count @commits))
                                   (= 1 (count @hashes)) (= ack (:receipt (first @commits)))) "Operation did not commit once")
                      {:before-release {:caller-blocked? blocked? :store-empty? empty-store?
                                        :store-commit-count commit-count :owner-frame-at-start owner-frame-at-start
                                        :owner-frame-ids (vec owner-frames) :published-frame-ids (vec published-frames)}
                       :after-release {:receipt ack :owner-commits @commits :hash-calls @hashes
                                       :stored-recordings (count (:recordings (tracks/stored model)))
                                       :stored-tracks (count (:tracks (tracks/stored model)))
                                       :stored-rows (count (:rows (tracks/track stored "level")))
                                       :stored-bundle-matches? (= bundle stored)}})))))]
        (assoc process :backup-restore (restore-backup (show/export-show-source rt) bundle)))
      (finally (deliver release true) (show/stop! rt)))))

(let [[mode tolglow-revision afterglow-revision] *command-line-args*]
  (try
    (let [admissions (mapv capture-admission [1 4096])
          expected (if (= "candidate" mode) :submit :owner-tick)]
      (check! (every? #(= expected (get-in % [:hash-calls 0 :stage])) admissions) "Unexpected digest stage")
      (println (json/write-str (cond-> {:mode mode :tolglow tolglow-revision :afterglow afterglow-revision
                                        :manual-admissions admissions}
                                 (= "candidate" mode) (assoc :scheduled-admission (capture-blocked-import))))))
    (finally (shutdown-agents))))
