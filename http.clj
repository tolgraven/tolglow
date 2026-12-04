(require '[afterglow.control.model :as model] '[tolglow.show :as show] '[tolglow.studio :as studio])
(let [[bench out] *command-line-args*
      rt (show/start! {:model (model/new-show {:show-id :pinch :rig {:fixtures []}})
                       :timeline-window {:bars 8} :frame-rate 12 :workspace-options nil :recovery false}
                      (constantly nil))]
  (try
    (let [{:keys [port stop!]} (studio/listen! rt {:host "127.0.0.1" :port 0})]
      (try
        (let [p (.start (.inheritIO (ProcessBuilder. ^java.util.List
                              ["node" bench (str "http://127.0.0.1:" port) out])))]
          (when-not (zero? (.waitFor p)) (throw (ex-info "Failed browser probe" {}))))
        (println "Owner window after reconnect:" (:request (show/timeline rt)))
        (finally (stop!))))
    (finally (show/stop! rt))))

(require '[clojure.test :as test] '[tolglow.surface.push-timeline-zoom-test])
(let [r (test/run-tests 'tolglow.surface.push-timeline-zoom-test)]
  (when (pos? (+ (:fail r) (:error r))) (System/exit 1)))

(shutdown-agents)
