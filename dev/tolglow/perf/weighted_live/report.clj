(ns tolglow.perf.weighted-live.report
  "Inspect a saved weighted venue capture without starting a show."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.util Locale]))

(defn- elapsed [start end]
  (when (and (number? start) (number? end) (<= start end))
    (- end start)))

(defn- duration-ms [nanos]
  (when (number? nanos) (/ nanos 1e6)))

(defn- stage-summary [span]
  (let [wall (elapsed (or (:started-ns span) (:start-ns span))
                      (or (:finished-ns span) (:end-ns span)))]
    (assoc (select-keys span [:stage :thread-id :outcome])
           :wall-ms (duration-ms wall) :thread-cpu-ms (duration-ms (:thread-cpu-ns span)))))

(defn- stage-rows [{:keys [frame-stage-receipts native-material-timing]}]
  (let [native (group-by :slot (:frames native-material-timing))
        producer (group-by #(get-in % [:frame :slot]) frame-stage-receipts)]
    (fn [slot]
      (mapv stage-summary (mapcat :spans (concat (get producer slot) (get native slot)))))))

(defn- output-summary [row]
  (select-keys row [:slot :deadline-ms :frame-id :source-time-ms :source :sink-at-ms
                    :expired-before-send? :failed? :safety-output?]))

(defn- missed-wake-summary [{:keys [start-at-ms started-at-ms] :as row}]
  (assoc (select-keys row [:slot :deadline-ms :started-at-ms])
         :wake-lag-ms (elapsed start-at-ms started-at-ms)))

(defn- near-render? [{:keys [slot started-at-ms ready-at-ms]} wake]
  ;; Render and missed-wake tickets are distinct. Include observed wakes and
  ;; missed targets that fall in the render interval, while keeping both times.
  (or (= slot (:slot wake))
      (some #(and (number? %) (<= started-at-ms % ready-at-ms))
            [(:deadline-ms wake) (:started-at-ms wake)])))

(defn- fresh-source? [{:keys [frame-id source-time-ms safety-output?]}]
  (and (number? frame-id) (pos? frame-id) (number? source-time-ms) (not safety-output?)))

(defn- union-length [intervals]
  (loop [[[start end] & more] (sort-by first intervals), right nil, total 0]
    (if start
      (recur more (max end (or right end)) (+ total (max 0 (- end (max start (or right start))))))
      total)))

(defn- pause-overlap [{:keys [status clock pauses]} start-ms ready-ms]
  (when (= :aligned status)
    (let [[covered-from covered-to] (:coverage-ns clock)
          [low high] (:offset-ns clock)
          start (* (double start-ms) 1e6)
          ready (* (double ready-ms) 1e6)
          ;; The saved render times are floating-point milliseconds. Round
          ;; the interval outward for coverage/upper and inward for lower.
          from (Math/floor start)
          to (Math/ceil ready)
          intersection (fn [frame-start frame-end start-shift end-shift]
                         (keep (fn [{:keys [start-ns end-ns]}]
                                 (let [left (max frame-start (+ start-ns start-shift))
                                       right (min frame-end (+ end-ns end-shift))]
                                   (when (< left right) [left right]))) pauses))]
      (when (<= covered-from from to covered-to)
        (let [possible (intersection from to low high)
              certain (intersection (Math/ceil start) (Math/floor ready) high low)]
          {:lower-ms (duration-ms (union-length certain))
           :upper-ms (duration-ms (union-length possible))
           :possible-pauses (count possible)})))))

(defn analyze
  "Rank completed producer rows in the measured window by actual start-to-ready
  wall time. Compare each target slot with observed deliveries of its own source."
  [{:keys [first-slot last-slot period-ms renders outputs missed-wakes receipt-error
           window-resources source-revisions gc-pauses] :as capture} limit]
  (when-not (and (integer? first-slot) (integer? last-slot) (<= first-slot last-slot)
                 (number? period-ms) (pos? period-ms) (sequential? renders) (sequential? outputs))
    (throw (ex-info "Expected a saved weighted live capture with slot and timing rows" {})))
  (let [in-window? #(<= first-slot (:slot %) last-slot)
        render-rows (filter in-window? renders)
        ready-rows (filter :ready-at-ms render-rows)
        timed-rows (keep (fn [{:keys [started-at-ms ready-at-ms] :as row}]
                          (when-some [wall-ms (elapsed started-at-ms ready-at-ms)]
                            (assoc row :wall-ms wall-ms))) ready-rows)
        attempts-by-slot (group-by :slot outputs)
        sent (when-not receipt-error (filter :sink-at-ms outputs))
        sources-by-time (group-by (comp double :source-time-ms) (filter fresh-source? sent))
        stages-at (stage-rows capture)
        nominal-slots (inc (- last-slot first-slot))]
    {:source-revisions source-revisions
     :nominal-slots nominal-slots
     :duration-ms (* nominal-slots period-ms)
     :completed-renders (count ready-rows)
     :timed-renders (count timed-rows)
     :source-counts (when-not receipt-error (frequencies (map #(get % :source :unclassified)
                                                               (filter in-window? sent))))
     :missed-wakes (when (some? missed-wakes) (mapv missed-wake-summary (filter in-window? missed-wakes)))
     :window-resources (select-keys window-resources [:process-cpu-ms :collector-time-ms])
     :gc-pauses (select-keys gc-pauses [:status :reason])
     :slowest
     (mapv (fn [{:keys [slot deadline-ms started-at-ms ready-at-ms] :as row}]
             (assoc (select-keys row [:slot :deadline-ms :start-at-ms :started-at-ms :ready-at-ms
                                      :wall-ms :wake-lag-ms])
                    :target-outputs (mapv output-summary (get attempts-by-slot slot))
                    ;; The scheduler stamps source-time-ms with the producer's target.
                    ;; A later publisher slot can deliver that same source repeatedly.
                    :source-deliveries (when (and (not receipt-error) (number? deadline-ms))
                                         (mapv output-summary (get sources-by-time (double deadline-ms))))
                    :missed-wakes (when (some? missed-wakes)
                                    (mapv missed-wake-summary (filter #(near-render? row %) missed-wakes)))
                    :gc-overlap (pause-overlap gc-pauses started-at-ms ready-at-ms)
                    :stages (stages-at slot)))
           (take limit (sort-by (juxt (comp - :wall-ms) :slot) timed-rows)))}))

(defn- format-report [pattern & args]
  (String/format Locale/ROOT pattern (to-array args)))

(defn- ms [value]
  (if (number? value) (str (format-report "%.3f" (double value)) " ms") "unknown"))

(defn- slots-text [outputs]
  (if (seq outputs)
    (str/join ", " (map (fn [{:keys [slot source frame-id expired-before-send? failed? sink-at-ms safety-output?]}]
                          (str "slot " slot " " (cond expired-before-send? "expired before send"
                                                       failed? "failed"
                                                       (nil? sink-at-ms) "without sink receipt"
                                                       source (name source)
                                                       :else "delivered, source unclassified")
                               (when frame-id (str " frame " frame-id))
                               (when safety-output? " (safety output)")
                               (when sink-at-ms (str " at " (ms sink-at-ms))))) outputs))
    "none recorded"))

(defn- wakes-text [wakes]
  (cond
    (nil? wakes) "unknown"
    (empty? wakes) "none recorded"
    :else (str/join ", " (map (fn [{:keys [slot deadline-ms started-at-ms wake-lag-ms]}]
                                 (str "slot " slot " targeted " (ms deadline-ms) ", woke at "
                                      (ms started-at-ms) " (wake lag " (ms wake-lag-ms) ")")) wakes))))

(defn- gc-overlap-text [{:keys [lower-ms upper-ms possible-pauses] :as overlap} capture]
  (if overlap
    (str "[" (ms (/ (Math/floor (* lower-ms 1000)) 1000.0)) ", "
         (ms (/ (Math/ceil (* upper-ms 1000)) 1000.0)) "] from " possible-pauses
         " possible JFR pause(s)")
    (str "unknown" (when (seq capture)
                     (str " (" (name (or (:reason capture) :outside-recording-coverage)) ")")))))

(defn print-analysis [{:keys [source-revisions nominal-slots duration-ms completed-renders timed-renders source-counts
                             missed-wakes window-resources gc-pauses slowest]}]
  (when (seq source-revisions)
    (println "Tolglow" (:tolglow source-revisions) "Afterglow" (:afterglow source-revisions)))
  (println (format-report "%d completed producer renders (%d timed) over %d nominal slots (%.3f s)."
                   completed-renders timed-renders nominal-slots (/ duration-ms 1000.0)))
  (println (if source-counts
             (format-report "Publisher slots with sink receipts  %d current, %d held, %d other."
                     (get source-counts :current 0) (get source-counts :held 0)
                     (reduce + (vals (dissoc source-counts :current :held))))
             "Publisher current/held counts unknown because sink receipts did not match."))
  (println "Missed producer wakes in measured target slots —" (wakes-text missed-wakes))
  (println "Whole-window process CPU" (ms (:process-cpu-ms window-resources))
           "and JVM collector time" (ms (:collector-time-ms window-resources)))
  (doseq [{:keys [slot started-at-ms ready-at-ms deadline-ms wall-ms wake-lag-ms target-outputs
                  source-deliveries missed-wakes stages gc-overlap]} slowest]
    (println)
    (println "Producer slot" slot "—" (ms started-at-ms) "to" (ms ready-at-ms)
             "on the capture clock," (ms wall-ms) "wall elapsed")
    (println "  Target deadline" (ms deadline-ms) "and producer wake lag" (ms wake-lag-ms))
    (println "  Publisher at target —" (slots-text target-outputs))
    (println "  Deliveries of this producer source —" (if (nil? source-deliveries) "unknown" (slots-text source-deliveries)))
    (println "  Missed wakes by target or wake time in this interval —" (wakes-text missed-wakes))
    (println "  Per-render GC pause overlap" (gc-overlap-text gc-overlap gc-pauses))
    (if (seq stages)
      (doseq [{:keys [stage thread-id wall-ms thread-cpu-ms outcome]} stages]
        (println "  Stage" stage (str "wall " (ms wall-ms) ", thread CPU " (ms thread-cpu-ms))
                 (if thread-id (str "(thread " thread-id ")") "") (or outcome "")))
      (println "  Per-render stage wall times and thread CPU unknown"))))

(defn -main [path & [top & extra]]
  (let [limit (if top (parse-long top) 5)]
    (when-not (and path (pos-int? limit) (empty? extra))
      (throw (ex-info "Use CAPTURE.edn [positive top count]" {})))
    (with-open [reader (java.io.PushbackReader. (io/reader path))]
      (print-analysis (analyze (edn/read reader) limit)))))
