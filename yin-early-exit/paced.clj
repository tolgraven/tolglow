(require '[reference.audio.shape :as base]
         '[tolglow.audio.shape :as shape]
         '[tolglow.qa.audio-lfo :as qa])

(let [runs (doall (for [[bpm bars implementations phase] [[180.0 3 [:baseline :candidate] :warmup]
                                                            [70.0 5 [:baseline :candidate] :measure]
                                                            [180.0 5 [:candidate :baseline] :measure]]
                        implementation implementations]
                    (let [result (with-redefs-fn (if (= implementation :baseline) {#'shape/finish-job base/finish-job} {})
                                   #(qa/capture-budget bpm bars))]
                      (assert (= (* 6 (dec bars)) (get-in result [:shape-delay-ms :count])))
                      (assert (= 6 (count (:results result))))
                      (assert (every? #(= (dec bars) (count %)) (vals (:results result))))
                      (let [run (assoc result :bpm bpm :bars bars :phase phase :implementation implementation)]
                        (prn run)
                        (flush)
                        run))))]
  (doseq [[_ [a b]] (group-by (juxt :bpm :phase) runs)]
    (assert (= (:results a) (:results b))))
  (prn {:status :complete :matched-statuses true}))
(shutdown-agents)
