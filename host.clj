(require '[clojure.java.io :as io]
         '[clojure.data.json :as json]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(defn marker [filename] (io/file (System/getenv "CONTROL") filename))

(defn write-result [name result]
  (let [temp (marker (str name ".tmp"))]
    (spit temp (json/write-str result))
    (assert (.renameTo temp (marker name)))))

(defn make-host [name band]
  (let [config (cond-> {:band band}
                 (.exists (marker "fix-durations")) (assoc :window {:bars 3} :morph {:beats 4/3}))
        model (lfo/configure (demo/model) {:lfo-id :wash :name name :config config})]
    (show/create-runtime {:model model :recovery false :workspace-options nil :workers 1
                          :sink {:description {:type :preview} :send! (fn [_ _])}})))

(defn lfo-state [runtime]
  (let [snapshot (show/snapshot runtime)]
    (let [{:keys [band window morph]} (get-in @(:state runtime) [:model :audio-lfos :lfos :wash :config])]
      (assoc (select-keys snapshot [:show-id :epoch :revision])
             :runtime-id (:id runtime) :output (get-in snapshot [:status :output :type])
             :band band :window (pr-str window) :morph (pr-str morph)))))

(defn enter-epoch! [runtime source request-file]
  (let [reply (show/submit! runtime :import {:source source})]
    (show/tick! runtime 250)
    (let [receipt (deref reply 2000 nil)]
      (assert (= :accepted (:status receipt)) (pr-str receipt))
      (write-result (str request-file ".json") (assoc (lfo-state runtime) :receipt (select-keys receipt [:status :epoch :revision]))))))

(let [runtime (make-host "Original LFO" :bass)
      other-runtime (make-host "Restarted LFO" :sub)
      replacement-runtime (make-host "Imported LFO" :mid)
      _ (doseq [host [runtime other-runtime replacement-runtime]] (show/tick! host 0))
      original (show/export-show-source runtime)
      replacement (show/export-show-source replacement-runtime)
      listener (atom (studio/listen! runtime {:host "127.0.0.1" :port 0}))
      port (:port @listener)]
  (try
    (write-result "ready.json" (assoc (lfo-state runtime) :port port))
    (loop [current runtime]
      (when-not (.exists (marker "stop"))
        (when (= current runtime)
          (doseq [[flag source] [["import-replacement" replacement] ["import-original" original]]
                  :when (and (.exists (marker flag)) (not (.exists (marker (str flag ".json")))))]
            (enter-epoch! runtime source flag)))
        (when (and (= current runtime) (.exists (marker "restart-runtime")))
          ((:stop! @listener))
          (reset! listener (studio/listen! other-runtime {:host "127.0.0.1" :port port}))
          (write-result "restart-runtime.json" (lfo-state other-runtime)))
        (let [current (if (.exists (marker "restart-runtime.json")) other-runtime current)]
          (show/tick! current 250)
          (let [result (lfo-state current)]
            (when (and (= :high (:band result)) (not (.exists (marker "stale-applied.json"))))
              (write-result "stale-applied.json" result))
            (when (and (= :low-mid (:band result)) (not (.exists (marker "retry-applied.json"))))
              (write-result "retry-applied.json" result))
            (when (and (= "{:bars 2}" (:morph result)) (not (.exists (marker "morph-applied.json"))))
              (write-result "morph-applied.json" result)))
          (Thread/sleep 50)
          (recur current))))
    (finally
      ((:stop! @listener))
      (doseq [host [runtime other-runtime replacement-runtime]] (show/stop! host))
      (shutdown-agents))))
