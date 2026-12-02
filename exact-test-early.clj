(require '[clojure.test :as test]
         '[tolglow.studio.state-stream-test :as suite])

(import '[java.util.concurrent LinkedBlockingQueue])

(defn kept-wire-packet? [packet]
  (and (= :full (:kind packet))
       (= 10 (count (get-in packet [:view :subscriptions])))))

(let [send! @#'suite/send-control
      receive! @#'suite/receive]
  (try
    (with-redefs-fn {#'suite/send-control
                     (fn
                       ([client data]
                        (let [result (send! client data)]
                          (when (and (= :queries (:op data)) (= 10 (count (:queries data))))
                            (#'suite/eventually
                             "drop on the already-published frame 5"
                             #(kept-wire-packet? (.peek ^LinkedBlockingQueue (:messages client))))
                            (prn {:event :kept-wire-packet-queued-before-frame-6
                                  :frame (get-in (.peek ^LinkedBlockingQueue (:messages client))
                                                 [:view :frame-number])}))
                          result))
                       ([client data deadline] (send! client data deadline)))
                     #'suite/receive
                     (fn [client]
                       (let [packet (receive! client)]
                         (when (kept-wire-packet? packet)
                           (prn {:event :original-follower-received-kept-queries
                                 :frame (get-in packet [:view :frame-number])}))
                         packet))}
      (fn []
        (binding [test/*report-counters* (ref test/*initial-report-counters*)]
          (test/test-vars [#'suite/blocked-samplers-hold-a-bounded-number-of-threads])
          (prn @test/*report-counters*)
          (when-not (= {:test 1 :pass 5 :fail 0 :error 1} @test/*report-counters*)
            (throw (ex-info "Original regression did not surface as expected" @test/*report-counters*))))))
    (finally (shutdown-agents))))
