(require '[afterglow.control.devices.repl :as devices]
         '[clojure.test :as t]
         '[tolglow.studio.output-isolation-test :as fixture])
(let [snapshot-var (ns-resolve 'tolglow.studio.output-isolation-test 'retirements)
      snapshot @snapshot-var
      close-device devices/close!
      allow-close (promise)
      reads (atom [])
      trigger (parse-long (first *command-line-args*))
      done? (fn [runtime] (not (contains? (:closing (snapshot runtime)) "browser-push")))
      observed (fn [runtime]
                 (let [result (snapshot runtime)
                       recorded (swap! reads conj (select-keys result [:pending :retired]))]
                   (when (= trigger (count recorded))
                     (assert (= {:pending 2 :retired 0} (peek recorded)))
                     (deliver allow-close true)
                     (let [end (+ (System/nanoTime) 5000000000)]
                       (while (and (not (done? runtime)) (< (System/nanoTime) end))
                         (Thread/sleep 1)))
                     (assert (done? runtime)))
                   result))
      close (fn [device]
              (when (= "browser-push" (get-in device [:options :session-id]))
                (assert (deref allow-close 8000 false)))
              (close-device device))
      result (try
               (with-redefs-fn {snapshot-var observed #'devices/close! close}
                 #(binding [t/*report-counters* (ref t/*initial-report-counters*)]
                    (t/test-vars [#'fixture/blocked-display-writes-leave-output-untouched-through-an-epoch-change])
                    @t/*report-counters*))
               (finally (deliver allow-close true) (shutdown-agents)))]
  (prn {:result result :reads @reads})
  (System/exit (if (t/successful? result) 0 1)))
