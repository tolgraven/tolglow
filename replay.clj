(require '[afterglow.control.quantization :as quantization]
         '[tolglow.aim-paths :as aim]
         '[tolglow.bench-reload-takeover :as bench]
         '[tolglow.cue-timing :as timing]
         '[tolglow.show :as show]
         '[tolglow.spatial :as spatial])

(def base-directory (.getParent (java.io.File. *file*)))
(load-file (str base-directory "/capture-baseline.clj"))

(def ^com.sun.management.ThreadMXBean threads
  (java.lang.management.ManagementFactory/getThreadMXBean))

(def stock @#'quantization/tick)
(load-file (str base-directory "/quantization-candidate.clj"))
(def candidate @#'quantization/tick)
(alter-var-root #'quantization/tick (constantly stock))

(def implementations {:stock stock :candidate candidate})
(def queue-path [:control :tolglow.cue-timing/queue :state])

(defn measure [run]
  (let [bytes (.getCurrentThreadAllocatedBytes threads)
        cpu (.getCurrentThreadCpuTime threads)
        result (run)
        elapsed (- (.getCurrentThreadCpuTime threads) cpu)
        allocated (- (.getCurrentThreadAllocatedBytes threads) bytes)]
    {:result result :cpu-ns elapsed :allocated-bytes allocated}))

(defn tick-sample [arm {:keys [inputs]}]
  (let [[model _ time-ms] inputs
        state (get-in model queue-path)
        clock (#'timing/clock model state time-ms)
        tick (implementations arm)
        expected (stock state clock)
        sample (measure #(tick state clock))]
    (assert (= 64 (count (:due expected))))
    (assert (= expected (:result sample)))
    (dissoc sample :result)))

(defn admission-sample [arm {:keys [inputs prepared committed expected]}]
  (with-redefs-fn {#'quantization/tick (implementations arm)}
    (fn []
      (let [installed (volatile! 0)
            sample (binding [spatial/*prepared-launches*
                             {:lookup prepared
                              :outcome (fn [_ outcome]
                                         (assert (= outcome :installed))
                                         (vswap! installed inc))}
                             aim/*committed-values* committed]
                     (measure #(apply timing/advance (conj inputs @#'show/command))))]
        (assert (= 64 @installed))
        (assert (= expected (:result sample)))
        (dissoc sample :result)))))

(defn pairs [f snapshots warmup iterations]
  (let [pair (fn [index]
               (let [snapshot (nth snapshots (mod index (count snapshots)))
                     order (if (even? index) [:stock :candidate] [:candidate :stock])]
                 (into {} (map (fn [arm] [arm (f arm snapshot)])) order)))]
    (dotimes [i warmup] (pair i))
    (mapv pair (range iterations))))

(defn capture-comparison []
  (let [order [[:stock false] [:candidate true] [:candidate false] [:stock true]]
        modes [:inline :prepared-ahead :prepared-thread]
        results (mapv (fn [[arm selector? mode]]
                        (let [capture (with-redefs-fn {#'quantization/tick (implementations arm)}
                                        #(bench/capture 2 mode selector?))]
                          (assert (= 100 (:frames capture)))
                          (when (not= :inline mode)
                            (assert (= 128 (get-in capture [:prepared-launches :installed])) capture))
                          [[arm selector? mode] capture]))
                      (for [[arm selector?] order mode modes] [arm selector? mode]))
        reference (:digests (second (first results)))]
    (doseq [[key capture] results] (assert (= reference (:digests capture)) key))
    {:ordered-frame-digests reference
     :aggregate-sha (#'bench/frame-digest (map #(.getBytes ^String %) reference))
     :comparisons (mapv (fn [[key result]] [key (dissoc result :digests)]) results)}))

(let [snapshots (capture-due-frames)]
  (assert (= 3 (count snapshots)))
  (prn {:capture-only true :due-beats (count snapshots)
        :java (System/getProperty "java.version")
        :processors (.availableProcessors (Runtime/getRuntime))
        :max-heap (.maxMemory (Runtime/getRuntime))})
  (flush)
  (prn {:tick (pairs tick-sample snapshots 500 120)})
  (flush)
  (prn {:admission (pairs admission-sample snapshots 90 120)})
  (flush))

(prn (capture-comparison))
(shutdown-agents)
