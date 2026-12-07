(ns tolglow.perf.launch-spikes
  "Where a showcase timeline's slow frames come from (#1353).

  Plays each showcase timeline on a fresh runtime set up the way `show/start!`
  sets it up (:background-compile, :background-observers and :prepare-launches
  all on), with frames on a real 25 ms cadence. The runtime first idles for
  `idle-ms` so the warm tier can compile ahead, as it does in a show that is
  loaded before GO. It then prints the slowest frames of each pass, with:

  - every compile the frame owner ran inline (a program not in the cache, the
    warm tier, the worker's results or the prepared set), with its duration;
  - every effect instance whose evaluation took over 4 ms on a worker, with
    its wall time and the worker thread's CPU time. A large gap between the
    two means the thread was off the CPU rather than working.

  Pass 0 includes JIT warm-up; read pass 1 and later for steady-state frames.

      lein with-profile +benchmark run -m tolglow.perf.launch-spikes [passes] [idle-ms]

  Defaults are 2 passes and 3000 ms of idle. The timings come from wrapping
  `tolglow.show.programs/compile!` and `afterglow.runtime/evaluate-instance`
  with `alter-var-root`, so run this in its own JVM. Nothing leaves the process."
  (:require [afterglow.runtime :as runtime]
            [tolglow.bench-show :as bench]
            [tolglow.show :as show]
            [tolglow.show.programs :as programs]
            [tolglow.showcase :as showcase]
            [tolglow.showcase.timeline :as timeline])
  (:import [java.lang.management ManagementFactory ThreadMXBean]
           [java.util.concurrent.locks LockSupport]))

(def ^:private frame-ms 25)

(def ^:private slow-instance-ms 4.0)

(def ^:private current-t (atom nil))

(def ^:private events (atom []))

(defn- record! [event]
  (swap! events conj (assoc event :t @current-t)))

(defn- instrument! []
  (let [^ThreadMXBean threads (ManagementFactory/getThreadMXBean)]
    (alter-var-root
     #'runtime/evaluate-instance
     (fn [evaluate]
       (fn [frame instance]
         (let [start (System/nanoTime)
               cpu (.getCurrentThreadCpuTime threads)
               result (evaluate frame instance)
               ms (/ (- (System/nanoTime) start) 1e6)]
           (when (> ms slow-instance-ms)
             (record! {:kind :slow-instance :id (:id instance) :ms ms
                       :cpu-ms (/ (- (.getCurrentThreadCpuTime threads) cpu) 1e6)
                       :thread (.getName (Thread/currentThread))}))
           result))))
    (alter-var-root
     #'programs/compile!
     (fn [compile]
       (fn [{:keys [cache warm retired ready prepared] :as context} program]
         (if (some #(find @% program) [cache warm retired ready prepared])
           (compile context program)
           (let [start (System/nanoTime)
                 step (compile context program)]
             (record! {:kind :inline-compile :id (:id program) :targets (count (:targets program))
                       :ms (/ (- (System/nanoTime) start) 1e6)})
             step)))))))

(defn- play
  "Frame times of one pass over `source`, from its first launch to its end."
  [seed source idle-ms]
  (let [beats-per-ms (/ (:bpm source) 60000.0)
        bar-ms (/ (:beats-per-bar (:meter source)) beats-per-ms)
        bars (/ (timeline/position->beats (:length source) (:meter source)) (:beats-per-bar (:meter source)))
        end-ms (+ (* bars bar-ms) frame-ms)
        runtime (show/create-runtime {:model (showcase/model {:seed seed}) :workspace-options nil
                                      :background-compile true :background-observers true :prepare-launches true
                                      :worker-timeout-ms 60000 :sink (bench/capture-sink)})
        tick! (fn [started t]
                (let [due (+ started (* (+ t idle-ms) 1000000))]
                  (when (< (System/nanoTime) due) (LockSupport/parkNanos (- due (System/nanoTime))))
                  (reset! current-t t)
                  (let [start (System/nanoTime)]
                    (show/tick! runtime t)
                    (/ (- (System/nanoTime) start) 1e6))))]
    (try
      (let [started (System/nanoTime)]
        (doseq [t (range (- idle-ms) 0 frame-ms)] (tick! started t))
        (#'showcase/start-player! runtime {:timeline source :origin 0.0} nil)
        (mapv (fn [t] {:t t :ms (tick! started t)
                       :instances (count (get-in @(:state runtime) [:model :instances]))})
              (range 0 end-ms frame-ms)))
      (finally (show/stop! runtime)))))

(defn- quantile [xs q]
  (let [v (vec (sort xs))]
    (nth v (min (dec (count v)) (long (Math/floor (* q (count v))))))))

(defn- report [pass id frames recorded]
  (let [ms (map :ms frames)
        slowest (take 8 (sort-by :ms > frames))
        by-t (group-by :t recorded)]
    (printf "pass %d %s: %d frames, p50 %.1f ms, p99 %.1f ms, max %.1f ms, over 25 ms %d%n"
            pass id (count frames) (quantile ms 0.5) (quantile ms 0.99) (apply max ms)
            (count (filter #(> % 25.0) ms)))
    (doseq [{:keys [t ms instances]} slowest]
      (printf "  t=%-6d %6.1f ms  %2d instances%n" (long t) ms instances)
      (doseq [{:keys [kind id] :as event} (by-t t)]
        (case kind
          :inline-compile (printf "      inline compile %s (%d targets) %.1f ms%n" id (:targets event) (:ms event))
          :slow-instance (printf "      slow instance %s %.1f ms wall, %.1f ms cpu on %s%n"
                                 id (:ms event) (:cpu-ms event) (:thread event)))))
    (let [elsewhere (remove (set (map :t slowest)) (map :t (filter #(= :inline-compile (:kind %)) recorded)))]
      (when (seq elsewhere)
        (printf "  inline compiles in other frames: %d (t=%s)%n" (count elsewhere) (vec (distinct elsewhere)))))
    (flush)))

(defn -main [& [passes idle-ms]]
  (let [passes (parse-long (or passes "2"))
        idle-ms (parse-long (or idle-ms "3000"))
        seed showcase/default-seed]
    (instrument!)
    (dotimes [pass passes]
      (doseq [[id source] showcase/timelines]
        (reset! events [])
        (let [frames (play seed source idle-ms)]
          (report pass id frames @events))))
    (shutdown-agents)))
