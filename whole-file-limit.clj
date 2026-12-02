(require '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as signals]
         '[tolglow.signal-tracks.recorder :as recorder])

(let [mib 1048576
      model (assoc-in (demo/model) [:extensions :review/other] (.repeat "x" (* 15 mib)))
      runtime (show/create-runtime {:model model :workspace-options nil})
      track {:id "review/level" :source :port :kind :audio :unit :normalized
             :range [0.0 1.0] :rows [[0.0 0.0 0.2 1.0]] :dropped 0 :truncated? false}
      digest (signals/content-hash track)
      finished (signals/finish
                (signals/new-recording {:id "size-review"
                                        :attached-to {:kind :rehearsal-take :notes (.repeat "y" (* 2 mib))}}))
      bundle {:recording (assoc-in (:recording finished) [:tracks "review/level"] digest)
              :tracks {digest track}}]
  (try
    (let [source (show/export-show-source runtime)]
      (println :original-save-bytes (alength (.getBytes source "UTF-8"))))
    (let [reply (recorder/store! runtime bundle)]
      (show/tick! runtime 0.0)
      (prn :put-receipt (deref reply 5000 nil)))
    (try
      (let [source (show/export-show-source runtime)]
        (println :updated-save-bytes (alength (.getBytes source "UTF-8"))))
      (catch clojure.lang.ExceptionInfo error
        (prn :updated-save-refused (ex-data error))))
    (finally
      (show/stop! runtime)
      (shutdown-agents))))
