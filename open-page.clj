(require '[tolglow.application :as app] '[tolglow.demo :as demo] '[clojure.java.shell :as sh])
(let [host (app/start! {:init {:components [:show] :modules [:web-server]}
                        :show {:model (demo/model) :workspace-options nil :recovery false}
                        :web-server {:host "127.0.0.1" :port 0}})
      origin (str "http://127.0.0.1:" (get-in host [:application :modules :web-server :port]))]
  (try
    (let [{:keys [exit out err]} (sh/sh "node" "open-page.mjs" origin (System/getenv "QA_OUTPUT"))]
      (print out) (flush)
      (when-not (zero? exit) (throw (ex-info "Open-page replay failed" {:error err}))))
    (finally (app/stop! host) (shutdown-agents))))
