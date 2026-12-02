(require '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder]
         '[tolglow.rehearsal.passage :as passage])

(defn capture-bundle [size]
  (let [id "level"
        rows (mapv (fn [i] [(/ i 20.0) (* i 25.0) (/ (mod i 128) 127.0) 1.0]) (range size))
        track {:id id :source :port :kind :audio :source-id :level :unit :normalized
               :range [0.0 1.0] :rows rows :dropped 0 :truncated? false}
        recording (tracks/new-recording {:id "admission-probe" :attached-to {:kind :rehearsal-take}})]
    (tracks/finish (assoc recording :tracks {id track} :track-order [id] :frames size))))

(defn store-capture [size]
  (let [rt (show/create-runtime {:model (passage/model 120)
                                 :sink {:send! (fn [_ _])}
                                 :workspace-options nil})
        bundle (capture-bundle size)
        digest tracks/content-hash
        stage (atom :submit)
        calls (atom [])]
    (try
      (show/tick! rt 0.0)
      (with-redefs [tracks/content-hash (fn [track]
                                          (swap! calls conj {:stage @stage
                                                             :thread (.getName (Thread/currentThread))
                                                             :rows (count (:rows track))})
                                          (digest track))]
        (let [receipt (recorder/store! rt bundle)
              tick-error (promise)
              tick-thread (Thread. (fn []
                                     (try (show/tick! rt 25.0)
                                          (deliver tick-error nil)
                                          (catch Throwable t (deliver tick-error t))))
                                   "capture-owner-tick")]
          (reset! stage :tick)
          (.start tick-thread)
          (.join tick-thread 10000)
          (assert (realized? tick-error))
          (when-let [err @tick-error] (throw err))
          (let [ack (deref receipt 1000 :timeout)]
            (assert (= :accepted (:status ack)))
            (assert (= bundle (recorder/bundle rt "admission-probe")))
            {:receipt ack :hash-calls @calls})))
      (finally (show/stop! rt)))))

(doseq [size [1 4096]] (prn (store-capture size)))
(shutdown-agents)
