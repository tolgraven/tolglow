(ns tolglow.audio.shape-worker
  "The window-end analysis thread for audio-shaped LFOs (#676). The capture
  thread hands over immutable jobs from `shape/advance-bank` and returns to
  reading input; this daemon thread finishes them with `shape/finish-job`
  and publishes each result. Pending work is one job per LFO and the newest
  wins, so a slow analysis can delay a shape but never queue without bound.
  The jobs of one hand-off run on a small owned pool, because they all close
  on the same capture block and a serial worker made the last LFO wait for
  every earlier one (#912); results still publish in LFO order, on this
  thread. Nothing here opens a device or touches show state."
  (:require [tolglow.audio.shape :as shape])
  (:import [java.util.concurrent ExecutionException ExecutorService Executors Future Semaphore ThreadFactory TimeUnit]))

(defn default-threads
  "Analysis threads for one hand-off: up to four, leaving two processors for
  the capture thread and the show owner."
  []
  (max 1 (min 4 (- (.availableProcessors (Runtime/getRuntime)) 2))))

(defn- pool [threads]
  (when (> threads 1)
    (let [counter (atom 0)]
      (Executors/newFixedThreadPool
       (int threads)
       (reify ThreadFactory
         (newThread [_ runnable]
           (doto (Thread. ^Runnable runnable (str "tolglow-audio-shapes-" (swap! counter inc)))
             (.setDaemon true))))))))

(defn- finish [job]
  (assoc (shape/finish-job job) :finished-ns (System/nanoTime)))

(defn start!
  "Start a worker. publish! receives {lfo-id extraction} for each finished job,
  on the worker thread, in LFO order within a hand-off. The result map
  preserves the job's metadata, and the extraction records :finished-ns, when
  its own analysis finished. An exception from a job or from publish! is
  passed to on-error! (optional) and the worker keeps going. Options:
  :threads, the analysis threads for one hand-off (default `default-threads`;
  1 finishes jobs serially on the worker thread)."
  ([publish!] (start! publish! nil))
  ([publish! on-error!] (start! publish! on-error! nil))
  ([publish! on-error! {:keys [threads] :or {threads (default-threads)}}]
   (let [pending (atom {})
         signal (Semaphore. 0)
         state (atom :running)
         ^ExecutorService executor (pool threads)
         work (fn []
                (let [[jobs] (reset-vals! pending {})
                      ordered (sort-by key (fn [a b] (compare (str a) (str b))) jobs)
                      ;; Every job of the hand-off starts at once; each result
                      ;; publishes as soon as it and the ones before it are done.
                      results (if (and executor (next ordered))
                                (mapv (fn [[id job]] [id job (.submit executor ^Callable (fn [] (finish job)))]) ordered)
                                (mapv (fn [[id job]] [id job nil]) ordered))]
                  (doseq [[id job ^Future future] results]
                    (if (= :cancelled @state)
                      (when future (.cancel future true))
                      (try
                        (let [extraction (if future
                                           (try (.get future)
                                                (catch ExecutionException error (throw (or (.getCause error) error))))
                                           (finish job))]
                          (publish! (with-meta {id extraction} (meta job))))
                        (catch Throwable error (when on-error! (on-error! error))))))))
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
                                   (finally (when executor (.shutdownNow executor)))))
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
