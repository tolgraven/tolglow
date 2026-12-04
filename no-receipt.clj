(require '[clojure.test :as test]
         '[afterglow.control.devices.push-3.display :as push-display]
         '[tolglow.show :as show]
         '[tolglow.studio.display :as display])
(def test-var 'tolglow.authoring.variation-control-test/push-3-pad-selection-waits-for-transfer-and-compares-the-presented-owner-basis)

(defn check-dropped-initial-receipt [fixture-file revision]
  (load-file fixture-file)
  (let [transport display/transport
        sink push-display/sink
        connect show/connect-device!
        base-report test/report
        counts (ref test/*initial-report-counters*)
        first-completion (promise)
        first-packet (promise)
        sink-writes (atom 0)
        overlay-frames (atom 0)
        packets (atom 0)
        failure (promise)]
    (binding [test/*report-counters* counts]
      (with-redefs [push-display/sink
                    (fn [options]
                      (let [write! (get-in options [:backend :write!])]
                        (sink (assoc-in options [:backend :write!]
                                        (fn [handle payload]
                                          (write! handle payload)
                                          (swap! sink-writes inc))))))
                    display/transport
                    (fn [options]
                      (let [render (get-in options [:sink :render-with-receipt!])]
                        (transport (assoc-in options [:sink :render-with-receipt!]
                                             (fn [handle view receipt]
                                               (when (:pad-overlay view) (swap! overlay-frames inc))
                                               (render handle view
                                                       #(when-not (deliver first-completion (System/nanoTime))
                                                          (receipt))))))))
                    show/connect-device!
                    (fn [runtime device options]
                      (let [open! (get-in options [:midi :open!])]
                        (connect runtime device
                                 (assoc-in options [:midi :open!]
                                           (fn [receive]
                                             (open! (fn [packet]
                                                      (deliver first-packet (System/nanoTime))
                                                      (swap! packets inc)
                                                      (receive packet))))))))
                    test/report (fn [event]
                                  (if (= :error (:type event))
                                    (do (test/inc-report-counter :error)
                                        (deliver failure {:message (ex-message (:actual event))
                                                          :data (ex-data (:actual event))}))
                                    (base-report event)))]
        (test/test-var (find-var test-var))))
    {:revision revision
     :first-receipt-withheld (realized? first-completion)
     :captured-usb-writes @sink-writes
     :overlay-frames @overlay-frames
     :midi-packets @packets
     :first-midi-after-withheld-ms (when (and (realized? first-completion) (realized? first-packet))
                                    (/ (- @first-packet @first-completion) 1e6))
     :test-counts @counts
     :failure (deref failure 0 nil)}))

(let [[baseline-path baseline-rev candidate-path candidate-rev] *command-line-args*
      before (check-dropped-initial-receipt baseline-path baseline-rev)
      after (check-dropped-initial-receipt candidate-path candidate-rev)
      status (get-in after [:failure :data :display-worker])]
  (prn before)
  (prn after)
  (assert (every? :first-receipt-withheld [before after]))
  (assert (every? (comp pos? :captured-usb-writes) [before after]))
  (assert (= {:test 1 :pass 18 :fail 0 :error 0} (:test-counts before)))
  (assert (pos? (:midi-packets before)))
  (assert (= {:test 1 :pass 0 :fail 0 :error 1} (:test-counts after)))
  (assert (= "Expected initial live Push 3 display presentation" (get-in after [:failure :message])))
  (assert (= 0 (:midi-packets after) (:overlay-frames after)))
  (assert (= {:status :active :submitted 1 :captured 1 :dropped 0} status)))
(shutdown-agents)
