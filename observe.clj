(require '[clojure.test :as test]
         '[tolglow.authoring.variation-control-test :as variations]
         '[tolglow.studio.display :as display])
(import '(java.util.concurrent CountDownLatch TimeUnit))

(defn observe [mode]
  (let [transport display/transport
        report test/report
        gate (CountDownLatch. 1)
        entered? (atom false)
        exception (atom nil)
        counts (ref test/*initial-report-counters*)]
    (try
      (binding [test/*report-counters* counts]
        (with-redefs [display/transport
                      (fn [options]
                        (let [capture (get-in options [:capture :capture!])]
                          (transport (assoc-in options [:capture :capture!]
                                               (fn [handle view]
                                                 (when (compare-and-set! entered? false true)
                                                   (case mode
                                                     :delayed (.await gate 5 TimeUnit/SECONDS)
                                                     :failed (throw (ex-info "Injected fixture capture failure" {}))))
                                                 (capture handle view))))))
                      test/report
                      (fn [event]
                        (if (= :error (:type event))
                          (do (test/inc-report-counter :error)
                              (reset! exception [(.getMessage ^Throwable (:actual event))
                                                 (ex-data (:actual event))]))
                          (report event)))]
          (test/test-var #'variations/push-3-pad-selection-waits-for-transfer-and-compares-the-presented-owner-basis)))
      (finally (.countDown gate)))
    {:mode mode :capture-entered? @entered? :exception @exception :assertions @counts}))

(doseq [[mode expected-worker-status] [[:delayed :active] [:failed :failed]]]
  (let [{:keys [exception capture-entered? assertions] :as report} (observe mode)
        [message {:keys [frame poll-attempt poll-elapsed-ms display-worker]}] exception]
    (prn report)
    (assert capture-entered?)
    (assert (= {:test 1 :pass 0 :fail 0 :error 1} assertions))
    (assert (= "Expected captured display projection" message))
    (assert (nil? frame))
    (assert (= 1 poll-attempt))
    (assert (<= 1950.0 poll-elapsed-ms))
    (assert (= {:status expected-worker-status :submitted 1 :captured 0 :dropped 0}
               (select-keys display-worker [:status :submitted :captured :dropped])))
    (assert (= (when (= :failed mode) "Injected fixture capture failure") (:error display-worker)))))

(println "Verified delayed and failed display workers report distinct state at the same bounded poll.")
(shutdown-agents)
