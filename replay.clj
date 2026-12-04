(require '[clojure.java.io :as io]
         '[clojure.java.shell :as shell]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show])

(defn accepted! [receipt]
  (let [result (deref receipt 10000 nil)]
    (when-not (= :accepted (:status result))
      (throw (ex-info "Studio waveform-shape setup command failed" {:receipt result})))
    result))

(let [[script directory] *command-line-args*
      output (io/file directory)
      signal (io/file output "replace-from-repl")
      host (app/start! {:init {:components [:show] :modules [:web-server]}
                        :show {:model (demo/model) :workspace-options nil :recovery false}
                        :web-server {:host "127.0.0.1" :port 0}})]
  (try
    (.mkdirs output)
    (let [id (:instance-id (accepted! (show/submit! host :command {:op :cue/launch :cue-id :breathe
                                                                   :launch {:mode :persistent}})))
          origin (str "http://127.0.0.1:" (get-in host [:application :modules :web-server :port]))
          original {:type :lfo :waveform :pulse :period {:beats 4}
                    :phase-reference :transport :phase 1/4 :from 0.2 :to 0.8
                    :inputs {:duty 1/2 :slope 0}}
          bind! #(accepted! (show/submit! host :modulation-bind {:instance-id id :param :level :binding %}))]
      (io/delete-file signal true)
      (bind! original)
      (let [repl (future (loop []
                           (if (.exists signal)
                             (do (io/delete-file signal) (bind! (assoc original :waveform :sine :inputs {})))
                             (do (Thread/sleep 50) (recur)))))]
        (try
          (let [{:keys [exit out err]} (shell/sh "node" script origin id directory)]
            (print out)
            (flush)
            (when-not (zero? exit)
              (throw (ex-info "Studio browser waveform-shape replay failed" {:exit exit :stderr err}))))
          (finally (future-cancel repl)))))
    (finally (app/stop! host) (shutdown-agents))))
