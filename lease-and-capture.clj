(require '[clojure.test :as test] '[tolglow.studio.state-stream-test])
(let [names '[the-room-leases-a-packed-window-from-the-committed-pixel-frame
              packed-slots-match-the-browser-spelling-and-refuse-unknown-indices]
      vars (mapv #(ns-resolve 'tolglow.studio.state-stream-test %) names)]
  (assert (every? some? vars))
  (let [result (binding [test/*report-counters* (ref test/*initial-report-counters*)]
                 (test/test-vars vars)
                 @test/*report-counters*)]
    (prn :jetty-lease-and-slot-tests result)
    (assert (test/successful? result))))
(let [[script output] *command-line-args*]
  (binding [*command-line-args* [output]]
    (load-file script)))
