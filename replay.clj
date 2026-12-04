(require '[afterglow.control.devices.push-3.display :as push-3-display]
         '[clojure.test :as test]
         '[tolglow.authoring.variation-control-test :as variations]
         '[tolglow.show :as show]
         '[tolglow.studio.display :as display])
(import '[java.util.concurrent CountDownLatch TimeUnit])

(def fixture #'variations/push-3-pad-selection-waits-for-transfer-and-compares-the-presented-owner-basis)

(defn replay [mode]
  (let [transport display/transport
        report test/report
        open-sink push-3-display/sink
        connect! show/connect-device!
        midi-packets (atom 0)
        usb-writes (atom 0)
        first-capture? (atom true)
        entered (promise)
        released (promise)
        initial-receipt (promise)
        release (CountDownLatch. 1)
        errors (atom [])
        counts (ref test/*initial-report-counters*)
        started (System/nanoTime)
        delay-task (when (= mode :delayed)
                     (future
                       (when (deref entered 10000 nil)
                         (try (Thread/sleep 2600)
                              (deliver released (System/nanoTime))
                              (finally (.countDown release))))))]
    (try
      (binding [test/*report-counters* counts]
        (with-redefs [show/connect-device!
                      (fn [runtime device options]
                        (let [open-midi! (get-in options [:midi :open!])]
                          (connect! runtime device
                                    (assoc-in options [:midi :open!]
                                              (fn [receive!]
                                                (open-midi! (fn [bytes]
                                                              (swap! midi-packets inc)
                                                              (receive! bytes))))))))
                      push-3-display/sink
                      (fn [options]
                        (let [write! (get-in options [:backend :write!])]
                          (open-sink (assoc-in options [:backend :write!]
                                               (fn [handle bytes]
                                                 (let [attempt (swap! usb-writes inc)]
                                                   (when (and (= mode :payload-failed) (= 2 attempt))
                                                     (throw (ex-info "injected initial USB payload failure" {})))
                                                   (write! handle bytes)))))))
                      display/transport
                      (fn [options]
                        (let [capture (get-in options [:capture :capture!])
                              render (get-in options [:sink :render-with-receipt!])]
                          (transport
                            (-> options
                                (assoc-in [:capture :capture!]
                                          (fn [handle view]
                                            (when (compare-and-set! first-capture? true false)
                                              (deliver entered (System/nanoTime))
                                              (case mode
                                                (:delayed :missing) (.await release 12 TimeUnit/SECONDS)
                                                :failed (throw (ex-info "injected failure before first capture" {}))
                                                nil))
                                            (capture handle view)))
                                (assoc-in [:sink :render-with-receipt!]
                                          (fn [handle view receipt]
                                            (render handle view
                                                    #(do (deliver initial-receipt (System/nanoTime))
                                                         (receipt)))))))))
                      test/report (fn [event]
                                    (if (= :error (:type event))
                                      (do (test/inc-report-counter :error)
                                          (swap! errors conj [(ex-message (:actual event)) (ex-data (:actual event))]))
                                      (report event)))]
          (test/test-var fixture)))
      (finally (.countDown release)
               (when delay-task (future-cancel delay-task))))
    (let [millis (fn [begin end] (/ (- end begin) 1e6))]
      {:mode mode :capture-entered (realized? entered) :counts @counts :errors @errors
       :midi-packets @midi-packets :usb-writes @usb-writes
       :total-ms (millis started (System/nanoTime))
       :release-after-capture-ms (when (realized? released) (millis @entered @released))
       :presentation-after-capture-ms (when (realized? initial-receipt) (millis @entered @initial-receipt))})))

(let [candidate? (= "candidate" (first *command-line-args*))
      cases (mapv replay [:normal :delayed :missing :failed :payload-failed])
      [normal delayed missing failed payload-failed] cases
      status (fn [entry] (get-in entry [:errors 0 1 :display-worker]))
      err (fn [entry] (ffirst (:errors entry)))
      active {:status :active :submitted 1 :captured 0 :dropped 0}]
  (println "FIXTURE" (:file (meta fixture)))
  (doseq [entry cases] (prn entry))
  (assert (every? :capture-entered cases))
  (assert (= {:test 1 :pass 18 :fail 0 :error 0} (:counts normal)))
  (assert (number? (:presentation-after-capture-ms normal)))
  (if candidate?
    (do
      (assert (= (:counts normal) (:counts delayed)))
      (assert (< 2000 (:presentation-after-capture-ms delayed)))
      (assert (= "Expected initial live Push 3 display presentation" (err missing) (err failed) (err payload-failed))))
    (do
      (assert (= "Expected captured display projection" (err delayed) (err missing) (err failed) (err payload-failed)))
      (assert (= active (status delayed)))
      (assert (nil? (:presentation-after-capture-ms delayed)))))
  (assert (= active (status missing)))
  (assert (= (assoc active :status :failed :error "injected failure before first capture") (status failed)))
  (assert (= (assoc active :status :failed :error "injected initial USB payload failure") (status payload-failed)))
  (assert (every? (comp nil? :presentation-after-capture-ms) [missing failed payload-failed]))
  (assert (every? (comp zero? :midi-packets) [missing failed payload-failed]))
  (assert (= [0 0 2] (mapv :usb-writes [missing failed payload-failed]))))
(shutdown-agents)
