(require '[clojure.edn :as edn] '[clojure.java.io :as io] '[clojure.set :as set])
(import '[java.util.zip GZIPInputStream])
(defn read-report [path]
  (with-open [r (-> path io/input-stream GZIPInputStream. io/reader java.io.PushbackReader.)]
    (edn/read r)))
(defn sum [xs] (reduce + 0.0 xs))
(defn stages [stages started ready]
  (reduce (fn [m {:keys [stage start-ns end-ns thread-cpu-ns]}]
            (let [wall (max 0 (- (min ready (/ end-ns 1e6))
                                 (max started (/ start-ns 1e6))))]
              (-> m
                  (update-in [stage :wall] (fnil + 0.0) wall)
                  (update-in [stage :cpu] (fnil + 0.0) (/ thread-cpu-ns 1e6)))))
          {} stages))
(defn assess [by-slot outputs [before row]]
  (let [{:keys [slot wake-lag-ms lead-ms cost-ms started-at-ms ready-at-ms deadline-ms effects]} row
        detailed (stages (mapcat :spans (by-slot slot)) started-at-ms ready-at-ms)
        present (fn [s] (get-in detailed [s :wall] 0.0))
        child [:spatial :engine :resolve-frame]
        exclusive (merge (select-keys (update-vals detailed :wall) (conj child :complete))
                         {:render-other (max 0 (- (present :render-frame) (sum (map present child))))
                          :producer-other (max 0 (- cost-ms (present :render-frame) (present :complete)))})
        effect-ids (fn [frame] (into #{} (map :effect-id) (vals (:effects frame))))
        output (outputs slot)]
    (assoc (select-keys row [:slot :beat :show-ms :cost-ms :slack-ms :wake-lag-ms :lead-ms])
           :deadline-missed? (> ready-at-ms deadline-ms)
           :cost-exceeded-lead? (> cost-ms lead-ms)
           :dominant (first (apply max-key val exclusive))
           :wit (sort (set/difference (effect-ids row) (effect-ids before)))
           :stage-spans detailed :exclusive-wall exclusive
           :sink-current? (and (:sink-at-ms output) (= deadline-ms (:source-time-ms output))))))
(let [report (read-report (first *command-line-args*))
      frames (group-by #(get-in % [:frame :slot]) (:frame-stage-receipts report))
      outputs (into {} (map (juxt :slot identity)) (:outputs report))
      complete (filter #(and (:ready-at-ms %) (:frame %) (<= (:slot %) (get-in report [:options :slots]))) (:renders report))
      rows (mapv (partial assess frames outputs) (partition 2 1 (cons {} complete)))
      late (filter :deadline-missed? rows)]
  (prn :rollup {:n (count rows) :late (count late) :late-with-cost-over-lead (count (filter :cost-exceeded-lead? late))
                :late-exclusive-dominants (frequencies (map :dominant late))
                :late-beat-changed-effects (count (filter #(seq (:wit %)) late))
                :late-owned-stage-counts (frequencies (map #(count (:stage-spans %)) late))
                :late-worst-wake-lag (:wake-lag-ms (apply max-key :wake-lag-ms late))
                :late-sent-current (count (filter :sink-current? late))
                :on-time (count (remove :deadline-missed? rows))
                :source-cost-over25 (count (filter #(> (:cost-ms %) 25.0) rows))})
  (doseq [r rows :when (some #{:tube-sparkle :aim-lfo :bloom-halo :beam-shafts} (:wit r))]
    (prn :showcase-launch (select-keys r [:slot :beat :show-ms :cost-ms :slack-ms :wake-lag-ms :lead-ms
                                       :wit :stage-spans :exclusive-wall])))
  (doseq [r (take 8 (sort-by :slack-ms late))] (prn :late r))
  (doseq [r (take 5 (sort-by (comp - :cost-ms) (remove :deadline-missed? rows)))] (prn :on-time r)))
