(ns tolglow.perf.compile-warmup
  "How long a show's programs take to compile when it starts, and whether
  more compile threads would shorten it.

  Starts each showcase timeline on a fresh runtime whose :background-compile
  option is a function, so this namespace runs the compile tasks: on one
  thread, as `tolglow.show.programs/worker` does, or on a pool of N. Frames
  tick on a real 25 ms cadence from the start, so a program the worker has
  not finished compiles inline on the frame owner, as in a show. Each run
  reports the number of compile tasks, their total and longest duration, the
  time until the queue drained and the frame times of the first two seconds.

  Pool order is not the worker's: tasks marked ahead do not jump the queue.
  The pool only estimates what more compile threads could save.

      lein with-profile +benchmark run -m tolglow.perf.compile-warmup [play] [warm] [threads ...]

  By default each timeline starts at once, at beat 0, so its opening cues
  launch on the first frame. With `play`, it starts as `showcase/play!`
  does, on the next bar line at least two beats ahead, which leaves the
  worker that lead-in to compile the scheduled launches. Thread counts default to 1, 2 and the number of processors. Nothing leaves
  the process."
  (:require [clojure.pprint :as pprint]
            [tolglow.bench-show :as bench]
            [tolglow.show :as show]
            [tolglow.showcase :as showcase]
            [tolglow.warmup :as warmup])
  (:import [java.util.concurrent ExecutorService Executors ThreadFactory TimeUnit]
           [java.util.concurrent.atomic AtomicLong]))

(defn- quantile [xs q]
  (when (seq xs)
    (let [v (vec (sort xs))]
      (nth v (min (dec (count v)) (long (Math/floor (* q (count v)))))))))

(defn- pool ^ExecutorService [threads]
  (Executors/newFixedThreadPool
   threads (reify ThreadFactory
             (newThread [_ task] (doto (Thread. ^Runnable task "compile-warmup") (.setDaemon true))))))

(defn- run-once [seed source threads play?]
  (let [executor (pool threads)
        submitted (AtomicLong.) finished (AtomicLong.)
        durations (atom [])
        last-finish (AtomicLong. 0)
        started (System/nanoTime)
        submit (fn [task]
                 (.incrementAndGet submitted)
                 (.submit executor ^Runnable
                          (fn []
                            (let [t (System/nanoTime)]
                              (try (task)
                                   (finally
                                     (let [now (System/nanoTime)]
                                       (swap! durations conj (/ (- now t) 1.0e6))
                                       (.set last-finish now)
                                       (.incrementAndGet finished))))))))
        runtime (show/create-runtime {:model (showcase/model {:seed seed}) :workspace-options nil
                                      :background-compile submit :prepare-launches true
                                      :worker-timeout-ms 60000 :sink (bench/capture-sink)})]
    (try
      (#'showcase/start-player! runtime (cond-> {:timeline source} (not play?) (assoc :origin 0.0)) nil)
      (let [frames (loop [i 0 frames []]
                     (let [due (+ started (* i 25000000))]
                       (when (< (System/nanoTime) due) (Thread/sleep (max 0 (quot (- due (System/nanoTime)) 1000000))))
                       (show/tick! runtime (* 25.0 i))
                       (let [{:keys [status model]} @(:state runtime)
                             frames (if-some [ms (:frame-ms status)]
                                      (conj frames {:tick i :ms ms :running? (boolean (seq (:instances model)))})
                                      frames)]
                         ;; Two seconds of frames (five past a play! lead-in), then until the
                         ;; queue drains, at most ten seconds.
                         (if (or (and (>= i (if play? 200 80)) (= (.get submitted) (.get finished))) (>= i 400))
                           frames
                           (recur (inc i) frames)))))
            ds @durations]
        {:timeline (:id source) :threads threads
         :tasks (count ds)
         :task-ms {:total (Math/round (double (reduce + 0.0 ds))) :p50 (quantile ds 0.5) :max (when (seq ds) (apply max ds))}
         :unfinished (- (.get submitted) (.get finished))
         :drained-ms (when (and (pos? (.get last-finish)) (= (.get submitted) (.get finished)))
                       (Math/round (/ (- (.get last-finish) started) 1.0e6)))
         ;; Two seconds from the first tick with a running instance: frame 0
         ;; from a beat-0 start, the end of the lead-in from a play! start.
         :start-tick (:tick (first (filter :running? frames)))
         :first-2s-frame-ms (let [f (map :ms (take 80 (drop-while (complement :running?) frames)))]
                              {:p50 (quantile f 0.5) :p95 (quantile f 0.95) :max (when (seq f) (apply max f))})
         :lead-in-max-ms (let [f (map :ms (take-while (complement :running?) frames))] (when (seq f) (apply max f)))
         ;; The five longest frames of the run, as [tick ms]: tick 0 is the first.
         :longest-frames (->> frames (sort-by (comp - :ms)) (take 5) (mapv (juxt :tick :ms)))})
      (finally
        (show/stop! runtime)
        (.shutdownNow executor)
        (.awaitTermination executor 2 TimeUnit/SECONDS)))))

(defn -main [& args]
  (let [flags (set (take-while #{"play" "warm"} args))
        play? (contains? flags "play")
        warm? (contains? flags "warm")
        thread-args (drop-while #{"play" "warm"} args)
        cores (.availableProcessors (Runtime/getRuntime))
        counts (vec (distinct (if (seq thread-args) (map parse-long thread-args) [1 2 cores])))
        _ (when-not (every? #(and (int? %) (<= 1 % 32)) counts)
            (throw (ex-info "Thread counts must be integers from 1 to 32" {:threads thread-args})))
        seed showcase/default-seed]
    (try
      ;; The first pass also warms the JIT, so it is reported apart. Every
      ;; later run starts a fresh runtime with empty program caches.
      ;; With `warm`, the app's launch warm-up runs first, as Studio runs it.
      (let [warm-up (when warm? (warmup/run! {:seed (inc seed)}))
            first-pass (mapv #(run-once seed % 1 play?) (vals showcase/timelines))]
      (binding [pprint/*print-right-margin* 160]
        (pprint/pprint
         {:benchmark :compile-warmup :seed seed :processors cores :start (if play? :play :beat-0)
          :warm-up-ms (:ms warm-up) :first-pass first-pass
          :source-revisions {:tolglow (bench/revision ".")
                             :afterglow (bench/revision ((requiring-resolve 'tolglow.build-manifest/fork-path)))}
          :runs (vec (for [threads counts, source (vals showcase/timelines)]
                       (run-once seed source threads play?)))})))
      (finally (shutdown-agents)))))
