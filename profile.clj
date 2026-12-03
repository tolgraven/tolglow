(require '[afterglow.control.model :as model]
         '[afterglow.control.pages :as pages]
         '[afterglow.control.quantization :as quantization]
         '[afterglow.runtime.events :as events]
         '[tolglow.aim-paths :as aim]
         '[tolglow.bench-reload-takeover :as bench]
         '[tolglow.bench-show :as bench-show]
         '[tolglow.compiler.capability :as capability]
         '[tolglow.cue-timing :as timing]
         '[tolglow.effects.prefabs :as prefabs]
         '[tolglow.show :as show]
         '[tolglow.spatial :as spatial]
         '[tolglow.spatial.targets :as targets])

(def stages
  [[:grid #'timing/advance]
   [:pending-projection #'quantization/pending]
   [:quantization-tick #'quantization/tick]
   [:grid-fire #'timing/fire]
   [:show-command #'show/command]
   [:prefab-command #'prefabs/prepare-command]
   [:spatial-command #'spatial/apply-command]
   [:aim-check #'aim/launch-problem]
   [:prepared-lookup #'spatial/prepared-launch]
   [:afterglow-command #'model/apply-command]
   [:instance-launch #'model/launch-instance]
   [:command-history #'model/remember]
   [:page-activity #'pages/record-launch]
   [:capability #'capability/admit-launch]
   [:preparation-count #'spatial/note-prepared!]
   [:aim-stretch #'aim/stretch-launch]
   [:target-memory #'targets/remember]
   [:grid-settle #'quantization/settle]
   [:grid-history #'quantization/remember]
   [:grid-emit #'timing/emit]
   [:event-collect #'events/collect]])

(def ^com.sun.management.ThreadMXBean threads
  (java.lang.management.ManagementFactory/getThreadMXBean))
(def ^Thread owner (Thread/currentThread))
(def ^:const metric-count 5)
(def ^"[J" frame-metrics (long-array (* (count stages) metric-count)))
(def ^"[J" stack-cpu (long-array 16))
(def ^"[J" stack-bytes (long-array 16))
(def ^"[J" stack-stage (long-array 16))
(def depth (volatile! 0))
(def measured? (volatile! false))

(defn wrap-stage [index f]
  (let [offset (* index metric-count)]
    (fn [& args]
      (let [d (long @depth)]
        (if (and (identical? owner (Thread/currentThread))
                 @measured?
                 (if (pos? d) (not= index (aget stack-stage (dec d))) (zero? index))
                 (or (pos? index) (seq (get-in (first args) [:control :tolglow.cue-timing/queue :state :pending]))))
          (let [start-cpu (.getCurrentThreadCpuTime threads)
                start-bytes (.getCurrentThreadAllocatedBytes threads)]
            (vreset! depth (inc d))
            (aset-long stack-cpu d 0)
            (aset-long stack-bytes d 0)
            (aset-long stack-stage d index)
            (try
              (apply f args)
              (finally
                (let [end-bytes (.getCurrentThreadAllocatedBytes threads)
                      end-cpu (.getCurrentThreadCpuTime threads)
                      cpu (- end-cpu start-cpu)
                      bytes (- end-bytes start-bytes)]
                  (aset-long frame-metrics offset (inc (aget frame-metrics offset)))
                  (aset-long frame-metrics (+ offset 1) (+ (aget frame-metrics (+ offset 1)) cpu))
                  (aset-long frame-metrics (+ offset 2) (+ (aget frame-metrics (+ offset 2)) bytes))
                  (aset-long frame-metrics (+ offset 3) (+ (aget frame-metrics (+ offset 3)) (- cpu (aget stack-cpu d))))
                  (aset-long frame-metrics (+ offset 4) (+ (aget frame-metrics (+ offset 4)) (- bytes (aget stack-bytes d))))
                  (when (pos? d)
                    (aset-long stack-cpu (dec d) (+ (aget stack-cpu (dec d)) cpu))
                    (aset-long stack-bytes (dec d) (+ (aget stack-bytes (dec d)) bytes)))
                  (vreset! depth d)))))
          (apply f args))))))

(def measured-tick @#'bench/measured-tick!)
(def summarize @#'bench/summary)

(defn measure-tick [recorder clock]
  (java.util.Arrays/fill frame-metrics 0)
  (vreset! measured? true)
  (try
    (let [observation (measured-tick recorder clock)]
      (cond-> observation
        (pos? (aget frame-metrics (* 3 metric-count)))
        (assoc :grid-breakdown
               (into {} (map-indexed (fn [index [stage]]
                                       (let [offset (* index metric-count)]
                                         [stage (mapv #(aget frame-metrics (+ offset %)) (range metric-count))]))
                                     stages)))))
    (finally (vreset! measured? false))))

(defn summarize-stages [observations]
  (let [summary (summarize observations)
        breakdowns (mapv :grid-breakdown observations)]
    (cond-> summary
      (some some? breakdowns)
      (assoc :grid-breakdown
             (into (array-map)
                   (for [[stage] stages]
                     [stage (let [rows (keep stage breakdowns)
                                  dist (fn [index divisor]
                                         (select-keys (bench-show/distribution (map #(/ (% index) divisor) rows)) [:p50 :p95]))]
                              {:calls (dist 0 1.0)
                               :inclusive-cpu-ms (dist 1 1e6)
                               :inclusive-alloc-kib (dist 2 1024.0)
                               :self-cpu-ms (dist 3 1e6)
                               :self-alloc-kib (dist 4 1024.0)})]))
             :grid-raw breakdowns))))

(doseq [stage stages :let [v (second stage)]]
  (when-not (bound? v)
    (throw (ex-info "Stage is unavailable" {:stage stage}))))

(when (seq *command-line-args*)
  (with-redefs-fn (into {#'bench/mid-frame! (fn [] (Thread/sleep 120))
                         #'bench/measured-tick! measure-tick
                         #'bench/summary summarize-stages}
                        (map-indexed (fn [index [_ v]] [v (wrap-stage index @v)]) stages))
    #(apply bench/-main *command-line-args*)))
