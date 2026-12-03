(load-file (str (.getParent (java.io.File. *file*)) "/profile.clj"))
(require '[clojure.java.io :as io])
(def scratch (.getParent (io/file *file*)))
(load-file (str scratch "/capture-baseline.clj"))
(def stock @#'model/launch-instance)
(def candidate
  (try
    (binding [*ns* (the-ns 'afterglow.control.model)]
      (load-file (System/getenv "TOLGLOW_918_LAUNCH_VARIANT")))
    @#'model/launch-instance
    (finally (alter-var-root #'model/launch-instance (constantly stock)))))

(def implementations {:stock stock :candidate candidate})

(defn sample [arm {:keys [inputs prepared committed expected]}]
  (with-redefs-fn {#'model/launch-instance (implementations arm)}
    (fn []
      (let [installed (volatile! 0)
            start-alloc (.getCurrentThreadAllocatedBytes threads)
            start-cpu (.getCurrentThreadCpuTime threads)
            result (binding [spatial/*prepared-launches* {:lookup prepared :outcome (fn [_ outcome]
                                                                                     (assert (= outcome :installed))
                                                                                     (vswap! installed inc))}
                             aim/*committed-values* committed]
                     (apply timing/advance (conj inputs @#'show/command)))
            cpu (- (.getCurrentThreadCpuTime threads) start-cpu)
            bytes (- (.getCurrentThreadAllocatedBytes threads) start-alloc)]
        (assert (= 64 @installed))
        (assert (= expected result))
        {:cpu-ns cpu :allocated-bytes bytes}))))

(let [snapshots (capture-due-frames)
      pair (fn [index]
             (let [beat (nth snapshots (mod index 3))
                   order (if (even? index) [:stock :candidate] [:candidate :stock])]
               (into {} (map #(vector % (sample % beat))) order)))]
  (assert (= 3 (count snapshots)))
  (dotimes [i 30] (pair i))
  (prn {:paired-admission (mapv pair (range 90)) :captured-beats (count snapshots)})
  (flush))

(let [order [[:stock false] [:candidate true] [:candidate false] [:stock true]]
      modes [:inline :prepared-ahead :prepared-thread]
      results (mapv (fn [[arm selector? mode]]
                      (let [captured (with-redefs-fn {#'model/launch-instance (implementations arm)}
                                       #(bench/capture 2 mode selector?))]
                        (assert (= 100 (:frames captured)))
                        (when (not= :inline mode)
                          (assert (= 128 (get-in captured [:prepared-launches :installed])) captured))
                        [[arm selector? mode] captured]))
                    (for [[arm selector?] order mode modes] [arm selector? mode]))
      baseline (:digests (second (first results)))]
  (doseq [[key result] results] (assert (= baseline (:digests result)) key))
  (prn {:capture-only true :ordered-frame-digests baseline
        :aggregate-sha (#'bench/frame-digest (map #(.getBytes ^String %) baseline))
        :comparisons (mapv (fn [[key result]] [key (dissoc result :digests)]) results)}))
(shutdown-agents)
