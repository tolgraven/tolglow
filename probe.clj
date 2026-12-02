(require '[clojure.test :as t]
         '[tolglow.studio.query-stream :as qs]
         '[tolglow.studio.state-stream-test :as st])
(let [start (atom nil) seen (atom #{}) store (atom nil)
      timeline [::st/timeline]
      report (fn [phase desc]
               (when (and @start (not (@seen phase)))
                 (swap! seen conj phase)
                 (let [queries (:queries (qs/sampling-status @store))]
                   (println (format "TRACE\t%s\t%.3f\t%d\t%s\t%s"
                                    (name phase) (/ (- (System/nanoTime) @start) 1e6)
                                    (count (filter #(get-in queries [[::st/stuck %] :in-flight?]) (range 6)))
                                    (boolean (get-in queries [[::st/pads 0] :in-flight?])) desc)))))
      sample qs/sample! result qs/result serve qs/serve-when-sampled!]
  (binding [t/*report-counters* (ref t/*initial-report-counters*)]
    (with-redefs [qs/sample! (fn [s leases committed]
                               (let [entries (sample s leases committed)]
                                 (when (= 1 (get-in committed [:model :frame-number]))
                                   (reset! store s)
                                   (reset! start (System/nanoTime))
                                   (report :admitted (str (contains? (qs/awaiting entries) timeline))))
                                 entries))
                  qs/serve-when-sampled! (fn [s entries waiters callback]
                                           (serve s entries waiters
                                                  (fn [item]
                                                    (let [v (result (get entries timeline))]
                                                      (report :delivery (str (get-in v [:value :frame]) " / " (get-in v [:stale :reason]))))
                                                    (callback item))))
                  qs/result (fn [entry]
                              (let [v (result entry)]
                                (when (and @start (= {:value {:frame 1}} v))
                                  (report :completed "1"))
                                v))]
      (t/test-vars [#'st/grouped-and-capped-surfaces-leave-the-pool-to-the-others]))
    (println @t/*report-counters*)
    (System/exit (if (and (= @seen #{:admitted :delivery :completed})
                          (zero? (+ (:error @t/*report-counters*) (:fail @t/*report-counters*)))) 0 1))))
