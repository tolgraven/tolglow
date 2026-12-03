(require '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-worker :as worker]
         '[tolglow.qa.audio-lfo :as qa])
(import '[java.lang.management ManagementFactory ThreadMXBean])

(def ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))

(defn cpu-ns []
  (.getCurrentThreadCpuTime threads))

(defn key-of [job]
  [(:id job) (:seq job)])

(defn trial [bpm bars]
  (let [advance shape/advance-bank
        finish shape/finish-job
        start worker/start!
        edges (atom {})
        spans (atom {})
        block-cpu (java.util.ArrayList.)
        publish-times (atom {})
        measured-advance
        (fn [& args]
          (let [c (cpu-ns)
                result (apply advance args)
                end-cpu (cpu-ns)]
            (.add block-cpu (- end-cpu c))
            result))
        measured-finish
        (fn [job]
          (let [at (System/nanoTime)
                c (cpu-ns)
                result (finish job)
                cpu (- (cpu-ns) c)
                end (System/nanoTime)]
            (swap! spans assoc (key-of job) {:start at :end end :cpu cpu})
            result))
        measured-worker
        (fn [publish!]
          (let [w (start (fn [result]
                           (doseq [[id ex] result]
                             (swap! publish-times assoc [id (:seq ex)] (:finished-ns ex)))
                           (publish! result)) nil)
                submit! (:submit! w)]
            (assoc w :submit!
                   (fn [jobs]
                     (when (seq jobs)
                       (let [stamp (System/nanoTime)]
                         (swap! edges into (map (fn [job] [(key-of job) stamp]) jobs))))
                     (submit! jobs)))))
        report (with-redefs [shape/advance-bank measured-advance
                             shape/finish-job measured-finish
                             worker/start! measured-worker]
                 (qa/capture-budget bpm bars))]
    (assert (= (set (keys @spans)) (set (keys @edges)) (set (keys @publish-times))))
    (assert (= (* 6 (dec bars)) (count @spans) (get-in report [:shape-delay-ms :count])))
    {:bpm bpm :bars bars :stock-budget report :bank-thread-cpu-ns (vec block-cpu)
     :batches
     (mapv (fn [[seq-id batch]]
             (let [ordered (sort-by (comp :start val) batch)
                   submit (get @edges (key (first ordered)))]
               (assert (= 6 (count ordered)))
               (assert (apply = (map #(get @edges (key %)) ordered)))
               {:seq seq-id
                :jobs (mapv (fn [[[id _ :as k] {:keys [start end cpu]}]]
                              {:id id :start-after-submit-ns (- start submit)
                               :finish-after-submit-ns (- end submit)
                               :published-after-submit-ns (- (get @publish-times k) submit)
                               :cpu-ns cpu}) ordered)}))
           (sort-by key (group-by (comp second key) @spans)))}))

(assert (.isCurrentThreadCpuTimeSupported threads))
(when-not (.isThreadCpuTimeEnabled threads)
  (.setThreadCpuTimeEnabled threads true))
(assert (pos? (cpu-ns)))
(doseq [[bpm bars phase] [[180.0 3 :warmup] [70.0 5 :measure] [180.0 5 :measure]]]
  (let [result (assoc (trial bpm bars) :phase phase)]
    (spit (first *command-line-args*) (str (pr-str result) "\n") :append true)
    (doseq [{:keys [seq jobs]} (:batches result)]
      (prn {:bpm bpm :phase phase :seq seq
            :dispatch-us (/ (:start-after-submit-ns (first jobs)) 1000.0)
            :batch-worker-cpu-us (/ (reduce + (map :cpu-ns jobs)) 1000.0)
            :published-us (/ (:published-after-submit-ns (last jobs)) 1000.0)}))))
(shutdown-agents)
