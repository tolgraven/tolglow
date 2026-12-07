(ns tolglow.warmup
  "Warm the JIT before the first real show frame.

  A fresh JVM runs its first cue launches in the interpreter and C1, so the
  first few seconds of a show have frames of 30-50 ms on a 4-core machine
  that drop to under 10 ms once warm (#1245). `run!` plays the showcase
  timelines on throwaway runtimes with simulated time and no output, so
  effect evaluation, composition, packing and program compilation reach
  compiled code before the operator launches anything.

  The throwaway runtimes are never started: no clock, devices, audio, MIDI or
  network. They tick on the calling thread. `start!` runs that on a daemon
  thread at minimum priority and returns a function that interrupts it."
  (:require [taoensso.timbre :as timbre]
            [tolglow.show :as show]))

;; The showcase loads on the warm-up thread, off the startup path.
(defn- showcase [sym] @(requiring-resolve (symbol "tolglow.showcase" (name sym))))

(def default-frames
  "Ticks per showcase timeline. About 4 s of show time each."
  160)

(defn- discard-sink []
  {:description {:type :warm-up :network false}
   :send! (fn [_ _])
   :close! (fn [])})

(defn- play-timeline! [seed source frames stop?]
  (let [runtime (show/create-runtime {:model ((showcase 'model) {:seed seed}) :workspace-options nil
                                      :prepare-launches true :sink (discard-sink)})]
    (try
      ((showcase 'play!) runtime {:timeline source :origin 0.0})
      (loop [i 0]
        (when (and (< i frames) (not (stop?)))
          (show/tick! runtime (* 25.0 i))
          (recur (inc i))))
      (finally (show/stop! runtime)))))

(defn run!
  "Play each showcase timeline for :frames ticks (default `default-frames`)
  on its own throwaway runtime, on this thread. Returns {:ms elapsed}.
  Stops early once :stop? (a no-argument function) returns true. Interrupts
  alone are not enough: code under a tick may swallow them."
  ([] (run! {}))
  ([{:keys [frames seed stop?] :or {frames default-frames stop? (constantly false)}}]
   (let [started (System/nanoTime)
         seed (or seed (showcase 'default-seed))]
     (doseq [source (vals (showcase 'timelines))
             :while (not (stop?))]
       (play-timeline! seed source frames stop?))
     {:ms (Math/round (/ (- (System/nanoTime) started) 1.0e6))})))

(defn start!
  "Run `run!` on a daemon thread at minimum priority, after :delay-ms (2000)
  so the rest of startup settles first. Returns a function that stops it
  after the current tick. It never interrupts the thread, which could leave
  a namespace half loaded."
  ([] (start! {}))
  ([{:keys [delay-ms] :or {delay-ms 2000} :as options}]
   (let [stopped (promise)
         stopped? #(realized? stopped)
         _ (doto (Thread. ^Runnable
                       (fn []
                         (try (when-not (deref stopped (long delay-ms) false)
                                (let [{:keys [ms]} (run! (assoc (dissoc options :delay-ms) :stop? stopped?))]
                                  (timbre/debug "JIT warm-up finished in" ms "ms")))
                              (catch Throwable error
                                ;; A failed warm-up only costs the first frames.
                                (when-not (stopped?) (timbre/warn error "JIT warm-up failed")))))
                       "tolglow-warm-up")
                  (.setDaemon true)
                  (.setPriority Thread/MIN_PRIORITY)
                  (.start))]
     (fn [] (deliver stopped true) nil))))
