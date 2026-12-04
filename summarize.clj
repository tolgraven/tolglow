(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pp])
(import '[java.util.zip GZIPInputStream])

(defn- read-report [path]
  (with-open [source (-> path io/input-stream GZIPInputStream. io/reader java.io.PushbackReader.)]
    (edn/read source)))

(defn- percentile [fraction values]
  (when (seq values)
    (let [ordered (vec (sort values))]
      (nth ordered (dec (long (Math/ceil (* fraction (count ordered)))))))))

(defn- distribution [samples]
  {:count (count samples) :p50 (percentile 0.5 samples) :p95 (percentile 0.95 samples)})

(defn- received? [{:keys [sink-at-ms frame-id]}]
  (and sink-at-ms (pos? (or frame-id 0))))

(defn- effect-records [renders]
  (mapcat (fn [{:keys [slot beat show-ms effects]}]
            (map (fn [[instance entry]]
                   (assoc entry :instance instance :slot slot :beat beat :show-ms show-ms)) effects))
          renders))

(defn- calls [row] (get-in row [:worker :calls] 0))

(defn- outcome [{:keys [window applied retains-identical-origin-target-result?] :as row}]
  (cond
    (:forecast-failed? window) :forecast-fallback
    (not window) (if (pos? (calls row)) :direct :no-call-without-window)
    (pos? (calls row)) :endpoint
    retains-identical-origin-target-result? :constant-reused
    (and applied (< 0.0 (:progress window) 1.0)) :adaptive-interpolated
    applied :adaptive-zero-call-other
    :else :authored-zero-call))

(defn- effect-summary [rows]
  (let [applied (filter :applied rows)
        transitions (mapcat #(partition 2 1 %) (vals (group-by :instance rows)))
        crossings (keep (fn [[before after]]
                          (let [origin (get-in after [:window :origin-clock])
                                previous-target (get-in before [:window :target-clock])
                                when-ms (:time-ms origin)
                                due-ms (:time-ms previous-target)
                                origin-values (flatten (get-in after [:window :origin]))
                                prior-values (flatten (get-in before [:window :target]))]
                            (when (and (:applied after) when-ms (pos? (calls after)))
                              {:case (cond (nil? due-ms) :first-window
                                           (> when-ms due-ms) :past-end
                                           (= when-ms due-ms) :exact-end
                                           :else :before-end)
                               :slot (:slot after)
                               :owner-skipped-slots (dec (- (:slot after) (:slot before)))
                               :elapsed-past-target-ms (when due-ms (- when-ms due-ms))
                               :past-a-full-prior-window?
                               (when (and due-ms (= :ms (get-in before [:window :unit])))
                                 (>= (- when-ms due-ms) (get-in before [:window :span])))
                               :native-origin-vs-previous-target
                               (when (and due-ms (seq origin-values) (seq prior-values))
                                 (reduce max 0.0 (map #(abs (- %1 %2)) origin-values prior-values)))
                               :changed-stride? (and due-ms (not= (:applied before) (:applied after)))
                               :changed-clock-or-phase?
                               (and due-ms
                                    (or (not= (select-keys origin [:bpm :meter :playing?])
                                              (select-keys previous-target [:bpm :meter :playing?]))
                                        (not= (:phase before) (:phase after))))})))
                        transitions)]
    {:renders (count rows)
     :worker-calls (reduce + (map calls rows))
     :worker-sample-wall-ms (distribution (keep #(get-in % [:worker :total-ms]) rows))
     :applied-spans (frequencies (map #(get-in % [:applied :ms]) applied))
     :outcomes (frequencies (map outcome rows))
     :applied-outcomes (frequencies (map outcome applied))
     :endpoint-boundaries (frequencies (map :case crossings))
     :endpoint-stride-changes (count (filter :changed-stride? crossings))
     :endpoint-clock-or-phase-changes (count (filter :changed-clock-or-phase? crossings))
     :past-full-prior-windows (count (filter :past-a-full-prior-window? crossings))
     :past-end-ms (distribution (keep #(when (= :past-end (:case %)) (:elapsed-past-target-ms %)) crossings))
     :closest-past-end (first (sort-by :elapsed-past-target-ms (filter #(= :past-end (:case %)) crossings)))
     :largest-native-difference-from-prior-target
     (last (sort-by :native-origin-vs-previous-target (filter :native-origin-vs-previous-target crossings)))
     :first-request-slot (:slot (first applied))
     :largest-next-stride (when-let [xs (seq (keep #(get-in % [:policy :stride]) rows))] (apply max xs))
     :first-example (when-let [row (first (filter #(= :adaptive-interpolated (outcome %)) applied))]
                      (select-keys row [:instance :slot :beat :show-ms :window :witness :applied]))
     :legacy-interpolation-with-identical-native-data
     (count (filter #(and (= :interpolated (:legacy-report %))
                          (:retains-identical-origin-target-result? %)) rows))}))

(defn- stage-summary [report accepted-slots]
  (let [spans (mapcat :spans (filter #(accepted-slots (get-in % [:frame :slot])) (:frame-stage-receipts report)))
        elapsed (fn [{:keys [start-ns end-ns]}] (/ (- end-ns start-ns) 1e6))]
    (into {} (map (fn [[stage rows]]
                    [stage {:owner-cpu-ms (distribution (map #(/ % 1e6) (keep :thread-cpu-ns rows)))
                            :wall-ms (distribution (map elapsed rows))}]))
          (group-by :stage spans))))

(defn- pulse-byte [beat]
  (let [phase (+ (* 2.0 beat) 0.04)
        fraction (- phase (Math/floor phase))]
    (if (>= (+ 0.12 fraction) 1.0) 255 0)))

(defn- scheduler-checks [report renders outputs]
  (let [by-source (into {} (map (juxt :deadline-ms identity)) renders)
        wire-by-time (into {} (map (juxt :at-ms identity)) (:wire report))
        active? (fn [frame effect] (some #(= effect (:effect-id %)) (vals (:effects frame))))
        joined (filter #(and (received? %) (contains? by-source (:source-time-ms %))) outputs)
        values (map (fn [entry]
                      [(get-in by-source [(:source-time-ms entry) :packed])
                       (get-in wire-by-time [(:sink-at-ms entry) :bytes])])
                    joined)
        known-events (into #{} (mapcat :recent) renders)]
    {:sent (count (filter :sink-at-ms outputs))
     :sent-current (count (filter #(and (received? %) (= (:deadline-ms %) (:source-time-ms %))) outputs))
     :joined-active-sends (count joined)
     :joined-byte-mismatches (count (remove (fn [[expected actual]] (= expected actual)) values))
     :universe-coverage-frequencies (frequencies (map #(count (:coverage %)) (:wire report)))
     :event-outcomes (sort-by :event-id (filter :event-id known-events))
     :pulse-engine-failures (count (filter #(and (contains? (:packed %) :pulse)
                                                 (not= (pulse-byte (:beat %)) (get-in % [:packed :pulse])))
                                           renders))
     :shutter-engine-failures (count (filter #(and (contains? (:packed %) :shutter)
                                                   (not= (if (active? % :shutter) 255 0) (get-in % [:packed :shutter])))
                                             renders))
     :producer-lit-pulse-frames (count (filter #(pos? (get-in % [:packed :pulse] 0)) renders))
     :producer-open-shutter-frames (count (filter #(pos? (get-in % [:packed :shutter] 0)) renders))
     :sink-lit-pulse-frames (count (filter #(pos? (get-in (second %) [:pulse] 0)) values))
     :sink-open-shutter-frames (count (filter #(pos? (get-in (second %) [:shutter] 0)) values))}))

(defn- summarize-window [report first-slot last-slot]
  (let [within? #(<= first-slot (:slot %) last-slot)
        renders (filter #(and (:ready-at-ms %) (:frame %)) (filter within? (:renders report)))
        outputs (filter within? (:outputs report))
        effect-rows (effect-records renders)
        comparable (fn [r]
                     (select-keys r [:slot :instance :effect-id :applied :beat :show-ms :witness :window]))
        overruns (filter #(> (:cost-ms %) 25.0) renders)]
    {:slots [first-slot last-slot]
     :producer-ready (count renders)
     :producer-ready-on-time (count (filter #(not (neg? (:slack-ms %))) renders))
     :producer-cost-ms (distribution (map :cost-ms renders))
     :producer-over-25-ms (count overruns)
     :producer-slot-distance (frequencies (map (fn [[a b]] (- (:slot b) (:slot a))) (partition 2 1 renders)))
     :errors (mapv (juxt :slot :status :faults) (filter #(or (get-in % [:status :error]) (seq (:faults %))) renders))
     :effects (into (sorted-map) (map (fn [[k rs]] [(str k) (effect-summary rs)]))
                    (group-by :effect-id effect-rows))
     :earliest-slower-windows (mapv comparable (take 3 (filter :applied effect-rows)))
     :stages (stage-summary report (into #{} (map :slot) renders))
     :checks (scheduler-checks report renders outputs)}))

(doseq [file *command-line-args*]
  (let [{:keys [options setup] :as report} (read-report file)
        slots (:slots options)
        cutoff (if (> slots 520) 160 120)]
    (pp/pprint {:file file :options options :setup setup
                :whole (summarize-window report 1 slots)
                :startup (summarize-window report 1 cutoff)
                :following (summarize-window report (inc cutoff) slots)})))
