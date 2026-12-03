(defn capture-due-frames []
  (let [{:keys [rt clock heads]} (#'bench/burst-runtime true)
        {:keys [redefs] :as recorder} (#'bench/stage-recorder rt)
        captures (atom [])
        advance (redefs #'timing/advance)]
    (try
      (with-redefs-fn
        (assoc redefs #'bench/mid-frame! (fn [] (Thread/sleep 120))
               #'timing/advance
               (fn [model identity now leases apply-command]
                 (let [at (get-in model [:transport :beat])
                       pending (get-in model [:control :tolglow.cue-timing/queue :state :pending])
                       due? (and (= 64 (count pending))
                                 (every? #(<= (get-in % [:receipt :due-beat]) at) (vals pending)))
                       command-ids (when due? (keys pending))
                       lookup (:lookup spatial/*prepared-launches*)
                       snapshots (when due? (into {} (map #(vector % (lookup %))) command-ids))
                       committed aim/*committed-values*
                       result (advance model identity now leases apply-command)]
                   (when due?
                     (when-not (and (every? map? (vals snapshots))
                                    (= 64 (count (timing/fired-outcomes result))))
                       (throw (ex-info "Capture requires a completely prepared due frame" {})))
                     (swap! captures conj {:inputs [model identity now leases]
                                           :prepared snapshots
                                           :committed committed
                                           :expected result}))
                   result)))
        (fn []
          (dotimes [_ 3]
            (#'bench/burst! recorder clock heads)
            (dotimes [_ 30] (#'bench/measured-tick! recorder clock)))))
      @captures
      (finally (show/stop! rt)))))


