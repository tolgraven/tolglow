(require '[clojure.test :as test]
         '[tolglow.signal-tracks-test :as tracks]
         '[tolglow.studio-test :as studio])
(let [names '[operator-gesture-traces-record-each-commit-even-when-another-write-wins-the-frame
              a-bounded-continuous-curve-replays-in-the-raw-operation-order-and-keeps-integer-steps
              crossed-controller-writes-survive-transit-and-full-restore-in-committed-order
              a-blocked-track-writer-does-not-delay-committed-frames
              a-run-recorder-keeps-its-end-fence-when-the-writer-refuses-the-ending-frame]
      tests (into (mapv #(ns-resolve 'tolglow.signal-tracks-test %) names)
                  (keep (fn [[sym var]] (when (re-find #"(?i)signal" (str sym)) (when (:test (meta var)) var))))
                  (ns-publics 'tolglow.studio-test))]
  (binding [test/*report-counters* (ref test/*initial-report-counters*)]
    (test/test-vars tests)
    (prn @test/*report-counters*)
    (shutdown-agents)
    (System/exit (if (test/successful? @test/*report-counters*) 0 1))))
