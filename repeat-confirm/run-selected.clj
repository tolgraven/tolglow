(require '[clojure.test :as test]
         '[tolglow.controllers.content-browser-display-test :as suite])
(binding [test/*report-counters* (ref test/*initial-report-counters*)]
  (test/test-vars [#'suite/captured-devices-restore-through-the-owner-and-open-a-fresh-session])
  (let [{:keys [fail error] :as result} @test/*report-counters*]
    (prn result)
    (shutdown-agents)
    (System/exit (if (zero? (+ fail error)) 0 1))))
