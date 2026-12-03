(defn pace-owner [deadline]
  (loop [remaining (- deadline (System/nanoTime))]
    (when (pos? remaining)
      (java.util.concurrent.locks.LockSupport/parkNanos remaining)
      (recur (- deadline (System/nanoTime))))))

(defn load-burst-runtime []
  (or (ns-resolve 'tolglow.bench-reload-takeover 'burst-runtime)
      (do
        (binding [*ns* (the-ns 'tolglow.bench-reload-takeover)]
          (load-string (slurp (io/file scratch "inline-master-burst-runtime.clj"))))
        (ns-resolve 'tolglow.bench-reload-takeover 'burst-runtime))))

(defn same-runtime-tick-ab! []
  (let [{:keys [rt clock heads]} ((load-burst-runtime) prepared?)
        {:keys [redefs frame] :as recorder} (#'bench/stage-recorder rt)
        standers (count (get-in @(:state rt) [:model :instances]))
        fixtures (count (get-in @(:state rt) [:model :rig :fixtures]))
        owner (Thread/currentThread)
        burst (fn [arm]
                (with-redefs [targets/remember (variants arm)]
                  (let [result (#'bench/burst! recorder clock heads)]
                    (dotimes [_ 30] (#'bench/measured-tick! recorder clock))
                    (assert (zero? (:launch-latency-frames result)) {:arm arm :result result})
                    (assert (= 64 (get-in result [:beat-frame :rendered])) {:arm arm :result result})
                    (select-keys result [:case :beat-frame :frame-compiles :launch-latency-frames]))))
        run-group (fn [arm label]
                    (let [load-before (#'bench/load-average)
                          samples (mapv (fn [_] (burst arm)) (range rounds))]
                      (prn {:arm arm :label label :prepared? prepared? :head-count (count heads)
                            :standing-instances standers :fixtures fixtures
                            :load-before load-before :load-after (#'bench/load-average)
                            :frame-compiles (mapv :frame-compiles samples)
                            :beat-stats (#'bench/summary (map :beat-frame samples)) :raw samples})
                      (flush)))]
    (try
      (assert (= [64 100 2112] [(count heads) standers fixtures]) {:heads (count heads) :standing standers :fixtures fixtures})
      (#'bench/count-frame-compiles! rt frame owner)
      (with-redefs-fn (assoc redefs #'bench/mid-frame! (fn [] (Thread/sleep 120))
                                    #'bench/spin-until! pace-owner)
        (fn []
          (dotimes [_ 60] (#'bench/measured-tick! recorder clock))
          (doseq [arm [:stock :candidate :stock :candidate]] (burst arm))
          (doseq [[arm label] [[:stock :a1] [:candidate :b1] [:candidate :b2] [:stock :a2]]]
            (run-group arm label))))
      (when prepared?
        (let [counts ((requiring-resolve 'tolglow.show.launch-prep/counts) (:launch-prep rt))]
          (prn {:prepared-counters counts})
          (assert (= (* 64 (+ 4 (* 4 rounds))) (:installed counts)) counts)))
      (finally (show/stop! rt)))))
