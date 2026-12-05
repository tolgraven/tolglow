(ns tolglow.bench-scheduled-launch.observation-reuse
  "Measure reuse of the compact observation forecast across real owner commits."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [tolglow.bench-scheduled-launch :as fixture]
            [tolglow.bench-show :as bench]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.show :as show]
            [tolglow.spatial.targets :as targets])
  (:import [com.sun.management ThreadMXBean]
           [java.lang.management ManagementFactory]
           [java.time Instant]))

(def ^:private opts {:profile :compact})

(def ^:private pairs-for-count 24)

(def ^:private warmup-pairs 35)

(defn- observation-host [unit-cost selector-count]
  (let [{:keys [model cues]} (#'fixture/register-cues (bench/corpus 2048 64))
        chosen (concat (subvec cues 0 5) (subvec cues 32 45))
        selected (take selector-count chosen)
        model (reduce (fn [m {:keys [cue-id id]}]
                        (bench/command m [cue-id :explicit-selector]
                                       {:op :cue/put
                                        :cue (-> (get-in m [:registry :cues cue-id])
                                                 (dissoc :version)
                                                 (assoc :selector {:fixture-ids [id]}))}))
                      model selected)
        runtime (show/create-runtime {:model model :workers 2 :spatial-sampling {:workers 1}
                                      :launch-unit-cost unit-cost :workspace-options nil})
        events (into (#'fixture/events-for (take 5 chosen) 200)
                     (#'fixture/events-for (drop 5 chosen) 201))]
    (try
      (let [ack (#'fixture/tool-at! runtime 0.0 events "observation-reuse")]
        (assert (nil? (:sink runtime)))
        (assert (= :accepted (:status ack)) ack)
        (assert (= (mapv :id events) (:event-ids ack)) ack)
        runtime)
      (catch Throwable error
        (show/stop! runtime)
        (throw error)))))

(defn- observe! [runtime]
  (show/agent-observation runtime opts))

(defn- count-read! [runtime]
  (let [forecast subscribers/launch-forecast
        lookup targets/resolve-ids
        active? (volatile! false)
        calls (volatile! {:forecast 0 :explicit-fixture-lookup 0})
        result (with-redefs [subscribers/launch-forecast
                             (fn [model unit-cost]
                               (assert (nil? @#'show/*owner-cycle-thread*))
                               (vswap! calls update :forecast inc)
                               (vreset! active? true)
                               (try (forecast model unit-cost)
                                    (finally (vreset! active? false))))
                             targets/resolve-ids
                             (fn
                               ([model selector]
                                (when @active?
                                  (assert (nil? @#'show/*owner-cycle-thread*))
                                  (assert (= 1 (count (:fixture-ids selector))))
                                  (vswap! calls update :explicit-fixture-lookup inc))
                                (lookup model selector))
                               ([model selector members]
                                (lookup model selector members)))]
                 (observe! runtime))]
    {:result result :calls @calls}))

(defn- time-read! [^ThreadMXBean threads runtime]
  (let [cpu (.getCurrentThreadCpuTime threads)
        start (System/nanoTime)
        result (observe! runtime)
        wall-ns (- (System/nanoTime) start)
        cpu-ns (- (.getCurrentThreadCpuTime threads) cpu)]
    {:result result :wall-ns wall-ns :cpu-ns cpu-ns}))

(defn- pending [model]
  (get-in model [:event-subscribers :runs]))

(defn- pair! [runtime clock expected read!]
  (let [before (:model @(:state runtime))
        hit (read! runtime)
        _ (show/tick! runtime (vswap! clock + 25.0))
        after (:model @(:state runtime))
        fresh (read! runtime)]
    (assert (= (inc (:frame-number before)) (:frame-number after)))
    (assert (= (pending before) (pending after)) "The owner edited the pending schedule")
    (assert (= expected (get-in (:result hit) ["budgets" "forecast"])))
    (assert (= expected (get-in (:result fresh) ["budgets" "forecast"])))
    {:same-state (dissoc hit :result) :after-commit (dissoc fresh :result)
     :identity {:schedule (identical? (pending before) (pending after))
                :registry (identical? (:registry before) (:registry after))
                :pages (identical? (:pages before) (:pages after))
                :fixtures (identical? (get-in before [:rig :fixtures]) (get-in after [:rig :fixtures]))}}))

(defn- timing-summary [rows group]
  (into {}
        (map (fn [[label field]]
               [label (bench/distribution (map #(/ (get-in % [group field]) 1e3) rows))]))
        {:wall :wall-ns :caller-cpu :cpu-ns}))

(defn- sample [unit-cost selector-count n]
  (let [runtime (observation-host unit-cost selector-count)
        clock (volatile! 0.0)
        ^ThreadMXBean threads (ManagementFactory/getThreadMXBean)
        read! (partial time-read! threads)]
    (try
      (.setThreadCpuTimeEnabled threads true)
      (let [forecast (get-in (observe! runtime) ["budgets" "forecast"])
            _ (assert (= [[200.0 5 0] [201.0 13 0]] (mapv #(subvec % 0 3) (get forecast "beats"))) forecast)
            ;; Instrumentation is scoped to these reads and never surrounds a tick.
            counts (mapv (fn [_] (pair! runtime clock forecast count-read!)) (range pairs-for-count))
            _ (dotimes [_ warmup-pairs] (pair! runtime clock forecast read!))
            load-before (#'fixture/load-average)
            rows (mapv (fn [_] (pair! runtime clock forecast read!)) (range n))
            load-after (#'fixture/load-average)]
        {:singleton-selectors selector-count
         :forecast forecast
         :pairs-for-count pairs-for-count
         :calls-on-same-state (apply merge-with + (map #(get-in % [:same-state :calls]) counts))
         :calls-after-commit (apply merge-with + (map #(get-in % [:after-commit :calls]) counts))
         :input-identities-after-tick (frequencies (map :identity counts))
         :timed-pairs n
         :wall-and-caller-cpu-unit :microseconds
         :timed-same-state (timing-summary rows :same-state)
         :timed-after-commit (timing-summary rows :after-commit)
         :timed-paired-wall-delta
         (bench/distribution (map #(/ (- (get-in % [:after-commit :wall-ns]) (get-in % [:same-state :wall-ns])) 1e3) rows))
         :system-load-average [load-before load-after]
         :raw-timing-ns (mapv #(select-keys % [:same-state :after-commit]) rows)})
      (finally (show/stop! runtime)))))

(defn -main [calibration-file revision output]
  (let [unit-cost (:unit-cost (edn/read-string (slurp calibration-file)))
        samples (mapv #(sample unit-cost % 100) [1 18])]
    (with-open [writer (io/writer output)]
      (pprint/pprint {:recorded-at (str (Instant/now)) :product-revision revision
                      :machine (#'fixture/machine) :scheduled-total 18 :warmup-pairs warmup-pairs
                      :fixture {:pixels 2048 :moving-heads 64 :sink nil}
                      :samples samples}
                     writer))))
