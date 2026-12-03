(require '[clojure.data.json :as json]
         '[tolglow.show :as show]
         '[tolglow.show.look-test]
         '[tolglow.studio :as studio])

(defn emit [data]
  (println (str "LOOK-QA " (json/write-str data)))
  (flush))

(let [capture-take (deref (ns-resolve 'tolglow.show.look-test 'capture-take))
      workers [1 1 2]
      runs (mapv #(capture-take % false) workers)]
  (assert (apply = runs))
  (assert (< 1 (count (distinct (map :dmx (first runs))))))
  (spit (str (System/getenv "TOL850_OUTPUT_DIR") "/seeded-take-digests.json")
        (json/write-str (mapv (fn [worker frames]
                               {:workers worker
                                :frames (mapv #(assoc (select-keys % [:dmx :look]) :frame (get-in % [:value "frame"])) frames)})
                             workers runs))))

(let [make-model (deref (ns-resolve 'tolglow.show.look-test 'capture-model))
      runtime (show/create-runtime {:model (make-model) :workers 2 :recovery false :workspace-options nil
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
    (doseq [t (range 125 501 125)] (show/tick! runtime t))
    (emit {:port (:port web) :look (show/look runtime)})
    (doseq [line (line-seq (java.io.BufferedReader. *in*))]
      (show/tick! runtime (parse-long line))
      (emit {:look (show/look runtime)}))
    (finally ((:stop! web)) (show/stop! runtime) (shutdown-agents))))
