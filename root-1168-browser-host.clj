(require '[clojure.java.io :as io] '[tolglow.integrations.phrase-capture-host-test :as fixture]
         '[tolglow.show :as show] '[tolglow.studio :as studio])
(let [dir (first *command-line-args*) file #(io/file dir %) rt (#'fixture/runtime {})
      server (studio/listen! rt {:host "127.0.0.1" :port 0})]
  (try
    (#'fixture/perform! rt)
    (assert (= 1 (:capture-id (show/capture-phrase! rt))))
    (spit (file "port") (:port server))
    (while (not (.exists (file "stop")))
      (when (and (.exists (file "another")) (not (.exists (file "second"))))
        (let [saved (show/capture-phrase! rt)
              bytes (:bytes (show/capture-action! rt :smf {:download-id (:download-id saved)}))]
          (assert (= 2 (:capture-id saved)))
          (with-open [out (io/output-stream (file "repl.mid"))] (.write out ^bytes bytes))
          (spit (file "second") (:download-id saved))))
      (Thread/sleep 20))
    (finally ((:stop! server)) (show/stop! rt) (shutdown-agents))))
