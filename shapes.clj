(require '[tolglow.qa.audio-lfo :as qa]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-worker :as worker]
         '[baseline.audio.shape :as old]
         '[baseline.audio.shape-worker :as old-worker])

(def baseline
  {#'shape/new-bank old/new-bank
   #'shape/advance-bank old/advance-bank
   #'worker/start! old-worker/start!})

(doseq [[bpm bars revisions] [[180.0 3 [:baseline :guard]]
                              [70.0 5 [:baseline :guard]]
                              [180.0 5 [:guard :baseline]]]
        revision revisions]
  (let [result (with-redefs-fn (if (= :baseline revision) baseline {})
                 #(qa/capture-budget bpm bars))
        counts (update-vals (:results result) count)]
    (assert (= (count counts) (:lfos result)))
    (assert (every? #(= (dec bars) %) (vals counts)))
    (prn (assoc result :revision revision :bars bars))
    (flush)))
(shutdown-agents)
