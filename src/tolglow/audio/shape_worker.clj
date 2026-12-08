(ns tolglow.audio.shape-worker
  "The window-end analysis thread for audio-shaped LFOs (#676). The capture
  thread hands over immutable jobs from `shape/advance-bank` and returns to
  reading input; this daemon thread finishes them with `shape/finish-job`
  and publishes each result. Pending work is one job per LFO and the newest
  wins, so a slow analysis can delay a shape but never queue without bound.
  The jobs of one hand-off run on a small owned pool, because they all close
  on the same capture block and a serial worker made the last LFO wait for
  every earlier one (#912); each result still publishes on this thread.
  Nothing here opens a device or touches show state."
  (:require [tolglow.audio.shape :as shape])
  (:import [java.util.concurrent ExecutionException ExecutorCompletionService ExecutorService Executors Semaphore ThreadFactory ThreadPoolExecutor TimeUnit]))

(defn default-threads
  "Analysis threads for one hand-off: up to four, leaving two processors for
  the capture thread and the show owner."
  []
  (max 1 (min 4 (- (.availableProcessors (Runtime/getRuntime)) 2))))

(defonce ^:private pool-threads (atom 0))

(defn- pool [threads]
  (when (> threads 1)
    ;; Threads start with the worker, not on the first window's hand-off.
    (doto ^ThreadPoolExecutor
     (Executors/newFixedThreadPool
      (int threads)
      (reify ThreadFactory
        (newThread [_ runnable]
          ;; Numbered across workers, so overlapping capture runs stay apart in a dump.
          (doto (Thread. ^Runnable runnable (str "tolglow-audio-shapes-" (swap! pool-threads inc)))
            (.setDaemon true)))))
      .prestartAllCoreThreads)))

(defn- finish [job]
  (assoc (shape/finish-job job) :finished-ns (System/nanoTime)))

(defn start!
  "Start a worker. publish! receives {lfo-id extraction} for each finished job,
  on the worker thread. The result map preserves the job's metadata, and the
  extraction records :finished-ns. An exception from a job or from publish!
  is passed to on-error! (optional) and the worker keeps going. Options:
  :threads, the analysis threads for one hand-off (default `default-threads`).
  With one thread, jobs finish serially on the worker thread in LFO order;
  with more, each result publishes as soon as its own analysis is done, so
  publication order across LFOs follows completion."
  ([publish!] (start! publish! nil))
  ([publish! on-error!] (start! publish! on-error! nil))
  ([publish! on-error! {:keys [threads]}]
   (let [threads (long (or threads (default-threads)))
         pending (atom {})
         signal (Semaphore. 0)
         state (atom :running)
         ^ExecutorService executor (pool threads)
         report! (fn [error] (when on-error! (try (on-error! error) (catch Throwable _))))
         publish-one! (fn [id job extraction]
                        (try (publish! (with-meta {id extraction} (meta job)))
                             (catch Throwable error (report! error))))
         serial! (fn [ordered]
                   (doseq [[id job] ordered :while (not= :cancelled @state)]
                     (let [extraction (try (finish job) (catch Throwable error (report! error) nil))]
                       (when extraction (publish-one! id job extraction)))))
         parallel! (fn [ordered]
                     (let [completion (ExecutorCompletionService. executor)
                           ;; A job queued behind a cancel never starts.
                           submitted (reduce (fn [n [id job]]
                                               (try (.submit completion ^Callable (fn [] (when-not (= :cancelled @state) [id job (finish job)])))
                                                    (inc n)
                                                    (catch Throwable error
                                                      ;; The pool refused (or could not start a thread): finish it here.
                                                      (report! error)
                                                      (serial! [[id job]])
                                                      n)))
                                             0 ordered)]
                       (loop [left submitted]
                         (when (and (pos? left) (not= :cancelled @state))
                           (let [outcome (try (.get (.take completion))
                                              (catch InterruptedException _
                                                ;; Treat as a cancel of this hand-off; the loop sees the flag next.
                                                (.interrupt (Thread/currentThread)) ::interrupted)
                                              (catch ExecutionException error (report! (or (.getCause error) error)) nil)
                                              (catch Throwable error (report! error) nil))]
                             (when-not (= ::interrupted outcome)
                               (when-let [[id job extraction] outcome]
                                 (when-not (= :cancelled @state) (publish-one! id job extraction)))
                               (recur (dec left))))))))
         work (fn []
                (let [[jobs] (reset-vals! pending {})
                      ordered (sort-by key (fn [a b] (compare (str a) (str b))) jobs)]
                  (if (and executor (next ordered)) (parallel! ordered) (serial! ordered))))
         thread (doto (Thread. ^Runnable
                               (fn []
                                 (try
                                   (loop []
                                     (let [woken? (try (.tryAcquire signal 100 TimeUnit/MILLISECONDS)
                                                       (catch InterruptedException _ false))]
                                       (when woken? (.drainPermits signal) (work))
                                       (case @state
                                         :running (recur)
                                         ;; Drain: finish what was handed over, then stop.
                                         :draining (when (seq @pending) (work))
                                         nil)))
                                   (finally
                                     (when executor
                                       ;; Running analyses are pure CPU work and ignore interrupts: let them end.
                                       (.shutdownNow executor)
                                       (try (.awaitTermination executor 1 TimeUnit/SECONDS)
                                            (catch InterruptedException _ (.interrupt (Thread/currentThread))))))))
                               "tolglow-audio-shapes")
                  (.setDaemon true) (.start))]
     {:submit! (fn [jobs]
                 (when (and (seq jobs) (= :running @state))
                   ;; The newest job per LFO wins.
                   (swap! pending into (map (juxt :id identity)) jobs)
                   (.release signal)))
      :pending (fn [] (count @pending))
      :stop! (fn stop!
               ([] (stop! false 1000))
               ([drain? timeout-ms]
                (compare-and-set! state :running (if drain? :draining :cancelled))
                (when-not drain? (reset! pending {}))
                (.release signal)
                (when-not (identical? thread (Thread/currentThread))
                  (try (.join thread (long timeout-ms)) (catch InterruptedException _ (.interrupt (Thread/currentThread)))))
                (not (.isAlive thread))))})))
