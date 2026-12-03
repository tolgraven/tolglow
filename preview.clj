(require '[clojure.java.shell :as shell]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo])

(let [[script output] *command-line-args*
      model (-> (demo/model)
                (assoc :show-id :timeline-touch-qa)
                (update :transport merge {:playing? true :bpm 120.0 :beat 16.0
                                          :meter {:beats-per-bar 4 :bars-per-phrase 4}}))
      runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                           :show {:model model :workspace-options nil :recovery false}
                           :web-server {:host "127.0.0.1" :port 0}})
      origin (str "http://127.0.0.1:" (get-in runtime [:application :modules :web-server :port]))]
  (try
    (let [{:keys [exit out err]} (shell/sh "node" script origin output)]
      (print out)
      (when-not (zero? exit)
        (binding [*out* *err*] (print err) (flush))
        (throw (ex-info "Timeline touch capture failed" {:exit exit}))))
    (finally
      (app/stop! runtime)
      (shutdown-agents))))
