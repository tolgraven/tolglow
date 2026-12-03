(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.show.look-test]
         '[tolglow.studio :as studio])

(def evidence-dir (System/getenv "TOL850_OUTPUT_DIR"))

(let [make-model (ns-resolve 'tolglow.show.look-test 'capture-model)
      model (-> (make-model)
                (assoc-in [:settings :lighting-activity :enabled?] false)
                (update-in [:rig :fixtures] #(mapv (fn [fixture] (dissoc fixture :groups)) %)))
      runtime (show/create-runtime {:model model :workspace-options nil :recovery false
                                    :sink {:send! (fn [_ _])}})]
  (try
    (let [launch (show/submit! runtime :command {:op :cue/launch :cue-id :movers :command-id "disabled-motion"})]
      (show/tick! runtime 0)
      (assert (= :accepted (:status (deref launch 2000 nil)))))
    (show/tick! runtime 250)
    (let [state @(:state runtime)
          look (show/look runtime)
          result {:fixture-count (reduce + (map first (vals (get-in look ["groups" "rows"]))))
                  :movement-samples (get-in state [:lighting-history :activity :samples :movement])
                  :movement-index (get-in state [:lighting-history :activity :layout :movement-indices])
                  :activity-report (get-in state [:output :lighting-activity])
                  :group-motion (mapv #(nth % 8) (vals (get-in look ["groups" "rows"])))}]
      (assert (= 143 (:fixture-count result)))
      (assert (every? nil? ((juxt :movement-samples :movement-index :activity-report) result)))
      (assert (every? nil? (:group-motion result)))
      (spit (io/file evidence-dir "activity-disabled.edn") (str (pr-str result) "\n")))
    (finally (show/stop! runtime))))

(defn emit [data]
  (println (str "LOOK-QA " (json/write-str data)))
  (flush))

(let [make-model (ns-resolve 'tolglow.show.look-test 'capture-model)
      model (update-in (make-model) [:rig :fixtures]
                       #(mapv (fn [fixture]
                                (cond-> (dissoc fixture :groups)
                                  (= :pixel-139 (:id fixture)) (dissoc :position)))
                              %))
      runtime (show/create-runtime {:model model :workers 2 :recovery false :workspace-options nil
                                    :sink {:description {:type :preview} :send! (fn [_ _])}})
      web (studio/listen! runtime {:host "127.0.0.1" :port 0})]
  (try
    (let [replies (mapv #(show/submit! runtime :command {:op :cue/launch :cue-id % :command-id (name %)})
                        [:movers :wash :strip :pixels])]
      (show/tick! runtime 0)
      (assert (every? #(= :accepted (:status (deref % 2000 nil))) replies)))
    (let [reply (show/submit! runtime :modulation-start {:id :measured-take :seed 850 :every {:beats 1/4} :params [:look-level]})]
      (show/tick! runtime 1)
      (assert (= :accepted (:status (deref reply 2000 nil)))))
    (doseq [time (range 125 501 125)] (show/tick! runtime time))
    (emit {:port (:port web) :look (show/look runtime)})
    (let [input (java.io.BufferedReader. *in*)]
      (when (.readLine input)
        (let [edited (update (:rig model) :fixtures
                             #(mapv (fn [fixture]
                                      (cond-> fixture (= :par (:id fixture)) (assoc-in [:position 0] 100)))
                                    %))
              reply (show/submit! runtime :rig edited)]
          (show/tick! runtime 625)
          (assert (= :accepted (:status (deref reply 2000 nil))))
          (emit {:look (show/look runtime)}))
        (.readLine input)))
    (finally ((:stop! web)) (show/stop! runtime) (shutdown-agents))))
