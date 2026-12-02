(require '[clojure.test :as t] 'tolglow.studio.connections-host-test)
(binding [t/*report-counters* (ref t/*initial-report-counters*)]
  (dotimes [_ 8]
    (t/test-vars [#'tolglow.studio.connections-host-test/restore-disconnects-old-controller-session-and-ignores-late-input]))
  (prn @t/*report-counters*)
  (shutdown-agents)
  (System/exit (if (t/successful? @t/*report-counters*) 0 1)))
