(require '[clojure.test :as test])
(load-file "test/tolglow/recorded_signal_grid_test.clj")
(let [result (test/run-tests 'tolglow.recorded-signal-grid-test)]
  (when-not (test/successful? result)
    (shutdown-agents)
    (System/exit 1)))
(let [[script output] *command-line-args*]
  (binding [*command-line-args* [output]]
    (load-file script)))
