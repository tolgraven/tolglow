(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(let [[port dir] *command-line-args*
      sink {:description {:type :capture}
            :send! (fn [_universes _context] nil)
            :close! (constantly nil)}
      runtime (show/start! {:model (demo/model) :workspace-options nil :recovery false :workers 2}
                           (constantly sink))
      listener (try (studio/listen! runtime {:host "127.0.0.1" :port (Long/parseLong port)})
                    (catch Throwable error (show/stop! runtime) (throw error)))]
  (try
    (spit (io/file dir "ready.json") (json/write-str {:port (:port listener)}))
    (while (not (.exists (io/file dir "stop")))
      (Thread/sleep 100))
    (finally (try ((:stop! listener)) (finally (show/stop! runtime))))))
(shutdown-agents)
