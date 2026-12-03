(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.signal-tracks.recorder :as recorder]
         '[tolglow.signal-tracks.session :as signals])

(defn accepted! [runtime command]
  (let [receipt @(show/submit! runtime (assoc command :source {:adapter :repl :session-id "capture-proof"}))]
    (assert (= :accepted (:status receipt)) (pr-str receipt))
    receipt))

(let [[port dir] *command-line-args*
      work (doto (io/file dir) .mkdirs)
      packets (atom {:count 0 :digests #{}})
      sink {:description {:type :capture}
            :send! (fn [universes _context]
                     (let [digest (hash (into (sorted-map) (map (fn [[universe buffer]] [universe (vec buffer)])) universes))]
                       (swap! packets (fn [{:keys [count digests]}]
                                        {:count (inc count) :digests (conj digests digest)}))))
            :close! (constantly nil)}
      runtime (show/start! {:model (demo/model) :workspace-options nil :recovery false
                            :workers 2 :live-runs {:record-id "studio-signal-proof"}}
                           (constantly sink))
      listener (try (studio/listen! runtime {:host "127.0.0.1" :port (Long/parseLong port)})
                    (catch Throwable error (show/stop! runtime) (throw error)))
      blank-backup (show/export-show-source runtime)
      in #(io/file work %)
      triggered? #(.exists (in %))
      write! (fn [name value] (spit (in name) (json/write-str value)))
      publish! (:features! (show/audio-callbacks runtime))]
  (try
    (write! "ready.json" {:port (:port listener)})
    (loop [done #{}]
      (when-not (triggered? "stop")
        (let [step (some #(when (and (not (done %)) (triggered? %)) %) ["move" "end" "pause" "inspect" "restore" "replace-arm"])]
          (case step
            "replace-arm" (let [session-id (slurp (in "replace-arm"))
                                {:keys [identity capture]} (signals/action! runtime :status {})
                                _ (assert (= (:session-id capture) session-id))
                                _ (signals/action! runtime :cancel (assoc identity :id (:id capture)))
                                next (:capture (signals/action! runtime :arm
                                                 (assoc identity :session-id session-id :cue-id :ember :sources #{:port :control})))]
                            (assert (not= (:id capture) (:id next)))
                            (write! "replace-arm.json" {:old-id (:id capture) :new-id (:id next)}))
            "move" (let [{:keys [id]} (some #(when (= :ember (:cue-id %)) %) (:instances (show/snapshot runtime)))]
                     (assert id "An ordinary Ember launch must be running")
                     (doseq [[value rms] [[0.24 0.31] [0.83 0.62] [0.48 0.42]]]
                       (publish! {:time-ms (get-in @(:state runtime) [:model :time-ms]) :rms rms})
                       (accepted! runtime {:op :param/set :instance-id id :param :level :value value})
                       (Thread/sleep 185))
                     (write! "move.json" {:instance-id id :levels [0.24 0.83 0.48]}))
            "end" (let [{:keys [id]} (some #(when (= :ember (:cue-id %)) %) (:instances (show/snapshot runtime)))]
                    (accepted! runtime {:op :instance/end :instance-id id})
                    (write! "end.json" {:released id}))
            "pause" (do (accepted! runtime {:op :transport/set :transport {:playing? false}})
                         (write! "pause.json" {:paused true}))
            "inspect" (write! "inspect.json" {:recordings (recorder/recordings runtime)
                                              :captured-dmx-packets (:count @packets)
                                              :distinct-dmx-packets (count (:digests @packets))})
            "restore" (let [old-epoch (:epoch (show/snapshot runtime))
                             receipt @(show/submit! runtime :import {:source blank-backup})]
                         (assert (= :accepted (:status receipt)) (pr-str receipt))
                         (write! "restore.json" {:old-epoch old-epoch :epoch (:epoch (show/snapshot runtime))}))
            nil)
          (Thread/sleep 100)
          (recur (cond-> done step (conj step))))))
    (finally (try ((:stop! listener)) (finally (show/stop! runtime))))))
(shutdown-agents)
