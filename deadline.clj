(require '[afterglow.runtime.executor :as executor]
         '[clojure.test :as test]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal-test :as rehearsal-test]
         '[tolglow.show :as show])
(import '(java.lang.management ManagementFactory)
        '(java.util.concurrent CountDownLatch))

(def ^:dynamic *take* nil)
(def ^:dynamic *tick* nil)
(def target-ms 51000.0)

(defn cgroup-cpu []
  (try (slurp "/sys/fs/cgroup/cpu.stat") (catch java.io.IOException _ nil)))

(defn clocks [{:keys [model]}]
  (assoc (select-keys model [:time-ms :frame-number]) :beat (get-in model [:transport :beat])
         :transport-time-ms (get-in model [:transport :time-ms])))

(defn elapsed-ms [start] (/ (double (- (System/nanoTime) start)) 1e6))

(defn log! [record] (prn record) (flush))

(defn expected-injection? [injected? faults counters failures flags window]
  (let [[fault] faults
        [before held resumed] (first window)
        [expected-status expected-report] failures
        status {:type :fail :file "rehearsal_test.clj" :line 146 :message nil}
        flag "Take a. Render failed on 1 tick at 51000.0 ms. Latest error: Frame worker deadline exceeded"]
    (and injected?
         (= {:test 1 :pass 29 :fail 2 :error 0} counters)
         (= [flag] flags)
         (= [status (assoc status :line 148 :message (pr-str [flag]))] [expected-status expected-report])
         (= 1 (count faults))
         (= :a (:take fault))
         (= target-ms (:tick fault))
         (= {:type ::executor/timeout :timeout-ms 500} (get-in fault [:error :details]))
         (= (select-keys (:before fault) [:time-ms :frame-number])
            (select-keys (:after fault) [:time-ms :frame-number]))
         (= [50875.0 target-ms] (mapv :transport-time-ms [(:before fault) (:after fault)]))
         (= [50875.0 target-ms 51125.0] (mapv :t [before held resumed]))
         (some? (:dmx-hash before))
         (= (:dmx-hash before) (:dmx-hash held))
         (some? (:dmx-hash resumed))
         (not= (:dmx-hash held) (:dmx-hash resumed)))))

(defn run-trial [mode]
  (let [tick! show/tick!
        map-work executor/map-work
        run-take rehearsal/run-take
        injected? (atom false)
        faults (atom [])
        failures (atom [])
        test-report test/report
        result (delay (rehearsal/concert 670))
        counters (ref test/*initial-report-counters*)
        gc (fn [] (mapv (fn [bean] [(.getName bean) (.getCollectionCount bean) (.getCollectionTime bean)])
                         (ManagementFactory/getGarbageCollectorMXBeans)))]
    (log! {:trial mode :cpu-start (cgroup-cpu) :gc-start (gc)})
    (binding [test/*report-counters* counters]
      (with-redefs [rehearsal-test/concert-review result
                    rehearsal/run-take (fn [passage & args] (binding [*take* (:take passage)] (apply run-take passage args)))
                    test/report (fn [event]
                                  (if (#{:fail :error} (:type event))
                                    (let [failure (select-keys event [:type :message :file :line])]
                                      (test/inc-report-counter (:type event))
                                      (swap! failures conj failure)
                                      (log! failure))
                                    (test-report event)))
                    show/tick! (fn [runtime t & [slot]]
                                  (let [before (clocks @(:state runtime))
                                        start (System/nanoTime)
                                        result (binding [*tick* t] (tick! runtime t slot))
                                        state @(:state runtime)
                                        error (get-in state [:status :error])]
                                    (when (or error (= t target-ms))
                                      (let [observation {:trial mode :take *take* :tick t :before before :after (clocks state)
                                                         :error error :owner-wall-ms (elapsed-ms start)}]
                                        (when error (swap! faults conj observation))
                                        (log! observation)))
                                    result))
                    executor/map-work (fn [pool f jobs]
                                        (let [start (System/nanoTime)]
                                          (try
                                            (if (and (= :injected mode) (= :a *take*) (= target-ms *tick*) (seq jobs)
                                                     (compare-and-set! injected? false true))
                                              (let [gate (CountDownLatch. 1)]
                                                (try
                                                  (map-work pool (fn [job] (.await gate) (f job)) jobs)
                                                  (finally (.countDown gate))))
                                              (map-work pool f jobs))
                                            (finally
                                              (let [elapsed (elapsed-ms start)]
                                                (when (or (>= elapsed 200) (= target-ms *tick*))
                                                  (log! {:trial mode :take *take* :tick *tick* :worker-wall-ms elapsed
                                                         :configured-deadline-ms (:timeout-ms pool)})))))))]
        (test/test-var #'rehearsal-test/two-concert-takes-keep-their-anchors-and-vary-fills-stems-and-gestures)))
    (let [{:keys [flags raw]} @result
          window (mapv (fn [snapshot] (->> (:frames snapshot)
                                          (filter #(<= (- target-ms 125.0) (:t %) (+ target-ms 125.0)))
                                          (mapv #(select-keys % [:t :beat :dmx-hash])))) raw)
          verdict (case mode
                    :natural (if (and (= {:test 1 :pass 31 :fail 0 :error 0} @counters)
                                      (empty? @faults) (empty? flags))
                               :passed :unexpected-failure)
                    :injected (if (expected-injection? @injected? @faults @counters @failures flags window)
                                :expected-timeout :unexpected-failure))]
      (log! {:trial mode :result verdict :checks @counters :injected? @injected? :faults @faults
             :flags flags :frame-window window :gc-end (gc) :cpu-end (cgroup-cpu)})
      verdict)))

(let [modes (mapv keyword *command-line-args*)]
  (when-not (and (seq modes) (every? #{:natural :injected} modes))
    (throw (ex-info "Choose natural or injected deadline trials" {:modes modes})))
  (let [verdicts (try (mapv run-trial modes) (finally (shutdown-agents)))]
    (System/exit (if (some #{:unexpected-failure} verdicts) 1 0))))
