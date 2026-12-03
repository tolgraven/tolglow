(load-file (str (.getParent (java.io.File. *file*)) "/profile.clj"))
(require '[afterglow.control.params :as params]
         '[afterglow.control.system :as system]
         '[afterglow.time :as musical-time])

(alter-var-root #'stages into
                [[:launch-parameter-check #'model/check-params!]
                 [:launch-parameter-resolve #'params/resolve-values]
                 [:launch-timing-option #'model/timing-option]
                 [:launch-clock #'model/clock]
                 [:clock-meter #'musical-time/normalize-meter]
                 [:launch-system #'system/initialize]])
(alter-var-root #'frame-metrics (fn [_] (long-array (* (count stages) metric-count))))

(defn stock-replay [{:keys [inputs prepared committed expected]}]
  (let [installed (volatile! 0)
        baseline-bytes (.getCurrentThreadAllocatedBytes threads)
        baseline-cpu (.getCurrentThreadCpuTime threads)
        result (binding [spatial/*prepared-launches* {:lookup prepared :outcome (fn [_ outcome]
                                                                                 (assert (= outcome :installed))
                                                                                 (vswap! installed inc))}
                         aim/*committed-values* committed]
                 (apply timing/advance (conj inputs @#'show/command)))
        cpu (- (.getCurrentThreadCpuTime threads) baseline-cpu)
        bytes (- (.getCurrentThreadAllocatedBytes threads) baseline-bytes)]
    (assert (= 64 @installed))
    (assert (= result expected))
    [cpu bytes]))

(defn capture-due-frames []
  (let [{:keys [rt clock heads]} (#'bench/burst-runtime true)
        {:keys [redefs] :as recorder} (#'bench/stage-recorder rt)
        captures (atom [])
        advance (redefs #'timing/advance)]
    (try
      (with-redefs-fn
        (assoc redefs #'bench/mid-frame! (fn [] (Thread/sleep 120))
               #'timing/advance
               (fn [model identity now leases apply-command]
                 (let [at (get-in model [:transport :beat])
                       pending (get-in model [:control :tolglow.cue-timing/queue :state :pending])
                       due? (and (= 64 (count pending))
                                 (every? #(<= (get-in % [:receipt :due-beat]) at) (vals pending)))
                       command-ids (when due? (keys pending))
                       lookup (:lookup spatial/*prepared-launches*)
                       snapshots (when due? (into {} (map #(vector % (lookup %))) command-ids))
                       committed aim/*committed-values*
                       result (advance model identity now leases apply-command)]
                   (when due?
                     (when-not (and (every? map? (vals snapshots))
                                    (= 64 (count (timing/fired-outcomes result))))
                       (throw (ex-info "Capture requires a completely prepared due frame" {})))
                     (swap! captures conj {:inputs [model identity now leases]
                                           :prepared snapshots
                                           :committed committed
                                           :expected result}))
                   result)))
        (fn []
          (dotimes [_ 3]
            (#'bench/burst! recorder clock heads)
            (dotimes [_ 30] (#'bench/measured-tick! recorder clock)))))
      @captures
      (finally (show/stop! rt)))))


(def captured-frames (capture-due-frames))
(prn {:captured-beats (count captured-frames)})
(assert (= 3 (count captured-frames)))

(defn profile-admission [{:keys [inputs prepared committed expected]}]
  (java.util.Arrays/fill frame-metrics 0)
  (vreset! measured? true)
  (try
    (let [counts (atom {})
          result (binding [spatial/*prepared-launches* {:lookup prepared :outcome (fn [_ outcome] (swap! counts update outcome (fnil inc 0)))}
                           aim/*committed-values* committed]
                   (apply timing/advance (conj inputs @#'show/command)))]
      (when-not (and (= expected result) (= {:installed 64} @counts))
        (throw (ex-info "Instrumented replay changed admission" {})))
      {:grid-breakdown
       (into {} (map-indexed (fn [index [stage]]
                               (let [offset (* index metric-count)]
                                 [stage (mapv #(aget frame-metrics (+ offset %)) (range metric-count))]))
                             stages))})
    (finally (vreset! measured? false))))

(defn replay-stage-report [frames]
  (with-redefs-fn (into {}
                       (map-indexed
                        (fn [index [_ v]] [v (wrap-stage index @v)])
                        stages))
    (fn []
      (dotimes [i 30] (profile-admission (nth frames (mod i (count frames)))))
      (let [observations (mapv #(profile-admission (nth frames (mod % (count frames)))) (range 30))
            bench-observations (mapv #(assoc % :ms 0 :cpu-ms 0 :alloc-kb 0) observations)]
        (prn (select-keys (summarize-stages bench-observations) [:grid-breakdown :grid-raw]))))))

(dotimes [i 30] (stock-replay (nth captured-frames (mod i 3))))
(prn {:stock-cpu-ns-and-bytes (mapv #(stock-replay (nth captured-frames (mod % 3))) (range 30))})
(replay-stage-report captured-frames)
