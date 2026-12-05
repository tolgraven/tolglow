(require '[clojure.pprint :as pprint]
         '[tolglow.agent-observation :as observation]
         '[tolglow.bench-scheduled-launch :as fixture]
         '[tolglow.bench-show :as bench]
         '[tolglow.data :as data])

(import '[java.lang.management ManagementFactory]
        '[com.sun.management ThreadMXBean])

(def ^ThreadMXBean counters (ManagementFactory/getThreadMXBean))

(defn read-sample! [run! expected]
  (let [alloc (.getCurrentThreadAllocatedBytes counters)
        cpu (.getCurrentThreadCpuTime counters)
        start (System/nanoTime)
        actual (run!)
        end (System/nanoTime)
        used (- (.getCurrentThreadCpuTime counters) cpu)
        allocated (- (.getCurrentThreadAllocatedBytes counters) alloc)]
    (assert (= expected actual) "Resolved result differs from the known cue registry")
    {:wall-ns (- end start) :cpu-ns used :bytes allocated}))

(defn lookup-case [model targets]
  (let [events (#'fixture/events-for targets 64)
        args (data/normalize-json {:events events})
        expected {:value (update args :events #(mapv (fn [event target] (assoc event :cue-id (:cue-id target)))
                                                       % targets))
                  :errors []}
        resolve! #(observation/resolve-tool model "schedule_events" args)]
    (fn [] (read-sample! resolve! expected))))

(let [[out mode] *command-line-args*
      single? (= mode "single")
      {:keys [model cues]} (#'fixture/register-cues (bench/corpus 2048 64))
      cases (mapv #(lookup-case model (subvec cues 0 %)) (if single? [1] [1 64]))
      sample! #(mapv (fn [f] (f)) cases)]
  (dotimes [_ (if single? 2500 120)] (sample!))
  (let [samples (repeatedly (if single? 1000 160) sample!)
        result {:rev (System/getProperty "tolglow.rehearsal.product")
                :n-single-and-batch (if single? 1000 160)
                :samples (vec samples)}]
    (spit out (pr-str result))))
