(require '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-worker :as worker]
         '[tolglow.qa.audio-lfo :as qa])
(import '[java.lang.management ThreadMXBean]
        '[java.util ArrayList])

(def ids [:bass :bass-fine :full :low-mid :mid :sub])

(defn observer [^ArrayList timestamps]
  (fn [timing id extraction handoff-ns]
    (.add timestamps [timing id (:seq extraction) (:status extraction)
                      handoff-ns (:finished-ns extraction)])))

(defn stage-rows [timestamps closing-max-ns]
  (vec
   (mapcat
    (fn [batch]
      (let [[[_ acquired acquired-cpu first-entry] _ _ _ handoff] (first batch)]
        (assert (= ids (mapv second batch)))
        (reduce (fn [rows [[trigger acquire acquire-cpu entry entry-cpu ready-cpu] id seq-id status at ready]]
                  (assert (= :signal trigger))
                  (assert (= [acquired acquired-cpu handoff] [acquire acquire-cpu at]))
                  (let [previous (peek rows)
                        previous-ready (+ handoff (:handoff-to-ready-ns previous (- first-entry handoff)))
                        dispatch (- acquire handoff)
                        finish-wall (+ (:finish-wall-ns previous 0) (- ready entry))
                        finish-cpu (+ (:finish-cpu-ns previous 0) (- ready-cpu entry-cpu))]
                    (assert (<= handoff acquire first-entry previous-ready entry ready))
                    (assert (<= 0 acquire-cpu entry-cpu ready-cpu))
                    (conj rows {:id id :seq seq-id :status status
                                :handoff-to-ready-ns (- ready handoff)
                                :handoff-to-acquire-ns dispatch
                                :submit-return-to-acquire-lower-bound-ns (max 0 (- dispatch closing-max-ns))
                                :acquire-to-first-entry-ns (- first-entry acquire)
                                :inter-job-wall-ns (- ready first-entry finish-wall)
                                :finish-wall-ns finish-wall :finish-cpu-ns finish-cpu
                                :finish-wall-minus-cpu-ns (- finish-wall finish-cpu)
                                :worker-cpu-through-ready-ns (- ready-cpu acquired-cpu)})))
                [] batch)))
    (partition-by #(nth % 2) timestamps))))

(defn trace-cell [bpm bars phase]
  (let [timestamps (ArrayList. (* 6 (dec bars)))
        report (binding [qa/*observe-shape-ready!* (observer timestamps)]
                 (qa/capture-budget bpm bars))
        closing-max-ns (long (Math/ceil (* 1e3 (get-in report [:closing-block-us :max]))))
        rows (stage-rows timestamps closing-max-ns)
        slowest (apply max-key :handoff-to-ready-ns rows)]
    (assert (= (count rows) (* 6 (dec bars)) (get-in report [:shape-delay-ms :count])))
    (assert (= (update-vals (group-by :id rows) #(mapv :status %)) (:results report)))
    (assert (= (/ (:handoff-to-ready-ns slowest) 1e6) (get-in report [:shape-delay-ms :max])))
    (prn {:bpm bpm :bars bars :phase phase :stock report :slowest slowest :rows rows})
    (flush)))

(defn check []
  (let [timestamps (ArrayList. 6)
        observe! (observer timestamps)
        handoff (volatile! nil)
        jobs (mapv #(hash-map :id % :seq 1) (rseq ids))]
    (with-redefs [shape/finish-job #(select-keys % [:seq])]
      (let [work (worker/start! (fn [result]
                                  (let [[id extraction] (first result)]
                                    (observe! (-> result meta ::worker/timing)
                                              id extraction @handoff))))]
        (vreset! handoff (System/nanoTime))
        ((:submit! work) jobs)
        (assert ((:stop! work) true 5000))))
    (let [rows (stage-rows timestamps 0)]
      (assert (= ids (mapv :id rows)))
      (doseq [{:keys [handoff-to-ready-ns handoff-to-acquire-ns acquire-to-first-entry-ns
                      inter-job-wall-ns finish-cpu-ns finish-wall-minus-cpu-ns]} rows]
        (assert (= handoff-to-ready-ns (+ handoff-to-acquire-ns acquire-to-first-entry-ns
                                         inter-job-wall-ns finish-cpu-ns finish-wall-minus-cpu-ns)))))
    (prn {:check :worker-stage-accounting :jobs (.size timestamps)})))

(let [^ThreadMXBean clock worker/threads]
  (assert (.isCurrentThreadCpuTimeSupported clock))
  (when-not (.isThreadCpuTimeEnabled clock) (.setThreadCpuTimeEnabled clock true))
  (case (first *command-line-args*)
    "check" (check)
    "trace" (doseq [[bpm bars phase] [[180.0 3 :warmup] [70.0 5 :measure] [180.0 5 :measure]]]
              (trace-cell bpm bars phase))))
(shutdown-agents)
