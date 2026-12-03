(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.application :as app]
         '[tolglow.bench-show :as bench]
         '[tolglow.connections :as connections]
         '[tolglow.demo :as demo])
(import '[java.io File])
(let [[flag control stop] *command-line-args*
      runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                           :show {:model (demo/model) :sink (bench/capture-sink)
                                  :workspace-options nil :recovery false}
                           :web-server {:host "127.0.0.1" :port 0}})
      manager (connections/audio (:connections runtime))]
  (try
    (spit flag (get-in runtime [:application :modules :web-server :port]))
    (loop [previous ::initial]
      (when-not (.exists (File. stop))
        (let [data (try (edn/read-string (slurp control)) (catch Exception _ previous))]
          (when (not= previous data)
            (swap! (:state manager) update :public assoc
                   :state (:state data) :running? (:running? data) :timing-valid? (:timing-valid? data)
                   :metrics (cond-> {:blocks 9} (:drift data) (assoc :clock-drift (:drift data)))))
          (Thread/sleep 80)
          (recur data))))
    (finally (app/stop! runtime) (shutdown-agents))))
