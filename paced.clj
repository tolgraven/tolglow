(require '[reference.audio.shape :as base]
         '[tolglow.audio.shape :as shape]
         '[tolglow.qa.audio-lfo :as qa])

(let [reverse? (= "paced-reversed" (first *command-line-args*))
      ordered (fn [order] (if reverse? (vec (reverse order)) order))
      runs (doall (for [[bpm bars implementations phase] [[180.0 3 [:baseline :candidate] :warmup]
                                                            [70.0 5 (ordered [:baseline :candidate]) :measure]
                                                            [180.0 5 (ordered [:candidate :baseline]) :measure]]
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
  (let [candidate (filter #(and (= :measure (:phase %)) (= :candidate (:implementation %))) runs)]
    (prn {:status :complete
          :arm-order (if reverse? :reversed :forward)
          :matched-statuses true
          :candidate-publication-limit-ms 5.8
          :candidate-within-publication-limit? (every? #(<= (get-in % [:shape-delay-ms :max]) 5.8) candidate)})))
(shutdown-agents)
