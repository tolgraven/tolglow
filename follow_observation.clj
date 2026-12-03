(ns tolglow.qa.follow-observation
  "Loopback preview host for a disposable two-PR browser capture."
  (:require [clojure.data.json :as json]
            [tolglow.demo :as demo]
            [tolglow.show :as show]
            [tolglow.studio :as studio]))

(defn- emit! [value]
  (println (str "FOLLOW-QA " (json/write-str value)))
  (flush))

(defn- serve! [read-observation projections]
  (let [runtime (show/start! {:model (demo/model) :workspace-options nil :recovery false})
        web (studio/listen! runtime {:host "127.0.0.1" :port 0})
        hub (some :observation-stream (vals @(:observers runtime)))]
    (try
      (when-not hub (throw (ex-info "No observation hub attached" {})))
      (emit! {:port (:port web)})
      (doseq [line (line-seq (java.io.BufferedReader. *in*))
              :let [{:strs [op cue session profile base]} (json/read-str line)]]
        (emit!
         (case op
           "stats" {:leases (count @(:clients hub)) :projections @projections
                    :frame (get-in @(:state runtime) [:model :frame-number])}
           "launch" (let [result @(show/submit! runtime :command
                                  {:op :cue/launch :cue-id (keyword cue) :launch {:mode :persistent}})]
                       (select-keys result [:status :code :frame-number]))
           "restart" (select-keys @(show/submit! runtime :command {:op :show/restart}) [:status :code])
           "read" (read-observation runtime @(:state runtime)
                                    {:session session :profile profile :base base})
           (throw (ex-info "Unknown capture command" {:op op})))))
      (finally ((:stop! web)) (show/stop! runtime) (shutdown-agents)))))

(defn -main [& _]
  (let [read-observation show/agent-observation
        projections (atom 0)]
    (with-redefs [show/agent-observation
                  (fn
                    ([runtime options] (read-observation runtime @(:state runtime) options))
                    ([runtime committed options]
                     (swap! projections inc)
                     (read-observation runtime committed options)))]
      (serve! read-observation projections))))
