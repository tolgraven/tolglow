(ns tolglow.perf.core-usage
  "How many cores the show runtime uses, and where its CPU time goes.

  Plays every showcase timeline on a manual clock, as the composition survey
  does, with the application's background observer worker, once per effect
  worker count. Compiles stay on the owner so every run renders the same
  frames, and an untimed pass first fills the program caches, so compile cost
  is measured warm. Each run reports the frame time and the CPU time of every
  thread group from `ThreadMXBean`: the owner (the ticking thread), the effect
  workers (`afterglow-runtime-*`), the observer worker, JVM compiler and GC
  threads and the rest. Ticks run back to back, so CPU over wall time is the
  cores a saturated loop keeps busy, not what a paced 40 Hz show needs;
  `:runtime-cores` leaves out the JVM's own threads.

      lein with-profile +benchmark run -m tolglow.perf.core-usage [workers ...]

  Worker counts default to 1, 2 (the runtime's default) and the number of
  processors. Nothing leaves the process."
  (:require [clojure.pprint :as pprint]
            [clojure.string :as str]
            [tolglow.bench-show :as bench]
            [tolglow.show :as show]
            [tolglow.showcase :as showcase]
            [tolglow.showcase.timeline :as timeline])
  (:import [java.lang.management ManagementFactory ThreadMXBean]))

(def ^:private ^ThreadMXBean mx (ManagementFactory/getThreadMXBean))

(defn- quantile [xs q]
  (when (seq xs)
    (let [v (vec (sort xs))]
      (nth v (min (dec (count v)) (long (Math/floor (* q (count v)))))))))

(defn- thread-group [^String thread-name owner-name]
  (cond
    (= thread-name owner-name) "owner"
    :else (str/replace thread-name #"[-\s#]*\d+$" "")))

(defn- jvm-group? [group]
  (boolean (re-find #"CompilerThread|^GC |G1 |VM |Signal|Reference|Finalizer|Common-Cleaner|Notification|Attach" group)))

(defn- cpu-by-thread
  "CPU nanoseconds of every live thread, by thread ID, with its name."
  []
  (into {} (keep (fn [^long id]
                   (let [cpu (.getThreadCpuTime mx id)
                         info (.getThreadInfo mx id)]
                     (when (and info (not (neg? cpu))) [id [(.getThreadName info) cpu]]))))
        (.getAllThreadIds mx)))

(defn- cpu-delta
  "CPU milliseconds per thread group between two snapshots, and the number
  of threads that ended in between, whose CPU is lost. One that started
  counts from zero."
  [before after owner-name]
  [(reduce-kv (fn [m id [thread-name cpu]]
                (let [start (second (get before id [nil 0]))]
                  (update m (thread-group thread-name owner-name) (fnil + 0.0) (/ (- cpu start) 1.0e6))))
              {} after)
   (count (remove #(contains? after %) (keys before)))])

(defn- play [seed source workers]
  (let [frame-ms 25
        beats-per-ms (/ (:bpm source) 60000.0)
        bar-ms (/ (:beats-per-bar (:meter source)) beats-per-ms)
        bars (/ (timeline/position->beats (:length source) (:meter source))
                (:beats-per-bar (:meter source)))
        runtime (show/create-runtime {:model (showcase/model {:seed seed}) :workspace-options nil
                                      :workers workers :background-observers true
                                      :prepare-launches true
                                      :worker-timeout-ms 60000 :sink (bench/capture-sink)})
        owner-name (.getName (Thread/currentThread))]
    (try
      (let [before (cpu-by-thread)
            started (System/nanoTime)
            _ (#'showcase/start-player! runtime {:timeline source :origin 0.0} nil)
            frames (loop [t 0 frames []]
                     (if (> t (+ (* bars bar-ms) frame-ms))
                       frames
                       (do (show/tick! runtime t)
                           (recur (+ t frame-ms)
                                  (if-some [ms (get-in @(:state runtime) [:status :frame-ms])] (conj frames ms) frames)))))
            wall-ms (/ (- (System/nanoTime) started) 1.0e6)
            [cpu ended] (cpu-delta before (cpu-by-thread) owner-name)]
        {:timeline (:id source) :frames (count frames) :wall-ms wall-ms
         :frame-ms {:p50 (quantile frames 0.5) :p95 (quantile frames 0.95) :max (when (seq frames) (apply max frames))}
         :samples frames :cpu-ms cpu :threads-ended ended})
      (finally (show/stop! runtime)))))

(defn- summary [runs]
  (let [wall (reduce + (map :wall-ms runs))
        cpu (apply merge-with + (map :cpu-ms runs))
        total (reduce + (vals cpu))
        runtime-total (reduce + (keep (fn [[g ms]] (when-not (jvm-group? g) ms)) cpu))
        samples (mapcat :samples runs)
        cores #(/ (Math/round (* 100.0 (/ % wall))) 100.0)]
    {:wall-ms (Math/round (double wall))
     :busy-cores (cores total)
     :runtime-cores (cores runtime-total)
     :threads-ended (reduce + (map :threads-ended runs))
     :cpu-share (into (sorted-map)
                      (for [[group ms] cpu :when (< 0.005 (/ ms total))]
                        [group (/ (Math/round (* 1000.0 (/ ms total))) 10.0)]))
     :frame-ms-p50 (quantile samples 0.5)
     :frame-ms-p95 (quantile samples 0.95)}))

(defn -main [& worker-args]
  (let [cores (.availableProcessors (Runtime/getRuntime))
        counts (vec (distinct (if (seq worker-args) (map parse-long worker-args) [1 2 cores])))
        _ (when-not (every? #(and (int? %) (<= 1 % 32)) counts)
            (throw (ex-info "Worker counts must be integers from 1 to 32" {:workers worker-args})))
        seed showcase/default-seed]
    (try
      ;; One untimed pass warms the JIT and the program caches of this JVM.
      (doseq [source (vals showcase/timelines)] (play seed source 2))
      (binding [pprint/*print-right-margin* 160]
        (pprint/pprint
         {:benchmark :core-usage :seed seed :processors cores
          :source-revisions {:tolglow (bench/revision ".")
                             :afterglow (bench/revision ((requiring-resolve 'tolglow.build-manifest/fork-path)))}
          :runs (into (sorted-map)
                      (for [workers counts
                            :let [runs (mapv #(play seed % workers) (vals showcase/timelines))]]
                        [workers (assoc (summary runs) :timelines (mapv #(dissoc % :cpu-ms :samples) runs))]))}))
      (finally (shutdown-agents)))))
