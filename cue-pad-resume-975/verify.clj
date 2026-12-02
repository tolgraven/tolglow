(require '[clojure.test :as test]
         'tolglow.visualization.cue-pads-test)

(let [[capture-file & args] *command-line-args*
      trace-status (try
                     (binding [*command-line-args* args] (load-file capture-file))
                     0
                     (catch AssertionError error
                       (binding [*out* *err*] (println (.getMessage error)))
                       1))
      {:keys [fail error]} (binding [*out* *err* test/*test-out* *err*]
                             (test/run-tests 'tolglow.visualization.cue-pads-test))
      status (if (zero? (+ trace-status fail error)) 0 1)]
  (when (and (zero? status) (= "1" (System/getenv "CUE_PAD_RUN_PURE")))
    (binding [*out* *err* test/*test-out* *err*]
      ((requiring-resolve 'tolglow.test-runner/-main) "pure")))
  (shutdown-agents)
  (System/exit status))
