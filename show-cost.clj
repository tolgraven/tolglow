(require '[tolglow.agent-observation :as observation]
         '[tolglow.bench-show :as bench]
         '[tolglow.show :as show])
(import '[com.sun.management ThreadMXBean]
        '[java.lang.management ManagementFactory])

(def warmup 72)
(def samples 144)
(def clock-step-ms 25)
(def fixture-counts {:pixels 512 :movers 64})

(defn capture [model]
  (let [latest (volatile! nil)
        runtime (show/create-runtime {:model model :workers 2 :frame-rate 40 :workspace-options nil
                                      :recovery false :sink {:send! (fn [universes _] (vreset! latest universes))}})
        ^ThreadMXBean counters (ManagementFactory/getThreadMXBean)
        caller (.threadId (Thread/currentThread))]
    (try
      (dotimes [i warmup] (show/tick! runtime (* clock-step-ms i)))
      (let [readings
            (mapv (fn [i]
                    (let [before-wall (System/nanoTime)
                          before-cpu (.getCurrentThreadCpuTime counters)
                          before-bytes (.getThreadAllocatedBytes counters caller)]
                      (show/tick! runtime (* clock-step-ms (+ warmup i)))
                      [(/ (- (System/nanoTime) before-wall) 1000000.0)
                       (/ (- (.getCurrentThreadCpuTime counters) before-cpu) 1000000.0)
                       (- (.getThreadAllocatedBytes counters caller) before-bytes)]))
                  (range samples))
            state @(:state runtime)
            movement-values (get-in state [:lighting-history :activity :samples :movement :values])
            packet (into (sorted-map) (map (fn [[u bytes]] [u (vec bytes)])) @latest)]
        (assert (= (+ warmup samples) (get-in state [:model :frame-number])))
        (assert (nil? (get-in state [:status :error])))
        (assert (get-in state [:output :lighting-activity :scene]))
        {:wall-ms (bench/distribution (map first readings))
         :cpu-ms (bench/distribution (map second readings))
         :allocated-bytes (bench/distribution (map #(nth % 2) readings))
         :thread-slots-over-25ms (count (filter #(> (first %) 25) readings))
         :retained-motion-samples (when movement-values (alength ^doubles movement-values))
         :last-packet (observation/digest packet)
         :last-activity (observation/digest (get-in state [:output :lighting-activity]))})
      (finally (show/stop! runtime)))))

(let [model (-> (bench/corpus (:pixels fixture-counts) (:movers fixture-counts))
                :model
                (assoc-in [:settings :lighting-activity :enabled?] true)
                (update-in [:rig :fixtures] #(mapv (fn [fixture] (dissoc fixture :groups)) %)))]
  (prn {:jdk (System/getProperty "java.runtime.version") :fixtures fixture-counts
        :warmup warmup :frames samples :workers 2 :runs [(capture model) (capture model)]}))
(shutdown-agents)
