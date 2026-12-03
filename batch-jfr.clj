(require '[afterglow.runtime.executor :as executor]
         '[clojure.test :as test]
         '[tolglow.show :as show]
         '[tolglow.rig.retarget-test :as retarget])
(import '(java.lang.management ManagementFactory)
        '(java.time Duration Instant)
        '(java.nio.file CopyOption Files Paths)
        '(java.util.concurrent ConcurrentHashMap CountDownLatch ThreadPoolExecutor TimeUnit)
        '(jdk.jfr Recording Configuration)
        '(jdk.jfr.consumer RecordingFile))
(def ^:dynamic *batch* nil)
(def ^:dynamic *tick* nil)
(def ^:dynamic *trial* nil)
(def thread-cpu-bean (ManagementFactory/getThreadMXBean))
(defn cpu []
  (when (.isCurrentThreadCpuTimeSupported thread-cpu-bean)
    (let [n (.getCurrentThreadCpuTime thread-cpu-bean)]
      (when-not (neg? n) n))))
(defn ms [a b] (when (and a b) (/ (- b a) 1e6)))
(def original-create executor/create)
(def original-map executor/map-work)
(def original-tick show/tick!)
(def slow (atom []))
(defn stamp [] [(System/nanoTime) (cpu)])
(defn observe-pool [& args]
  (let [p (apply original-create args)
        old ^ThreadPoolExecutor (:executor p)
        tasks (ConcurrentHashMap.)
        pool (proxy [ThreadPoolExecutor]
                    [(.getCorePoolSize old) (.getMaximumPoolSize old) 0 TimeUnit/MILLISECONDS
                     (.getQueue old) (.getThreadFactory old) (.getRejectedExecutionHandler old)]
               (execute [task]
                 (when *batch*
                   (let [entry (atom {:submit (System/nanoTime)})]
                     (.put tasks task entry)
                     (swap! *batch* conj entry)))
                 (proxy-super execute task))
               (beforeExecute [thread task]
                 (when-let [entry (.get tasks task)]
                   (swap! entry assoc :start (stamp) :thread (.getName thread))))
               (afterExecute [task thrown]
                 (when-let [entry (.remove tasks task)]
                   (swap! entry assoc :end (stamp)))))]
    (.shutdown old)
    (assoc p :executor pool)))
(defn job-times [t0 {:keys [submit start end thread]}]
  {:thread thread :submit-ms (ms t0 submit) :queue-ms (ms submit (first start))
   :run-ms (ms (first start) (first end)) :run-cpu-ms (ms (second start) (second end))})

(defn wall-interval [start end]
  (let [before (System/nanoTime)
        now (Instant/now)
        after (System/nanoTime)
        midpoint (+ before (quot (- after before) 2))]
    {:begin (str (.plusNanos now (- start midpoint)))
     :end (str (.plusNanos now (- end midpoint)))
     :clock-uncertainty-ms (/ (- after before) 2e6)}))

(defn traced-map [pool f jobs]
  (let [t0 (stamp) entries (atom []) cause (volatile! nil)]
    (binding [*batch* entries]
      (try (original-map pool f jobs)
           (catch Exception e
             (vreset! cause (or (:type (ex-data e)) (.getName (class e))))
             (throw e))
           (finally
             (let [t1 (stamp) elapsed (ms (first t0) (first t1))]
               (when (or @cause (> elapsed 150))
                 (let [r (assoc (wall-interval (first t0) (first t1))
                                :trial *trial* :tick *tick* :wall-ms elapsed
                                :owner-cpu-ms (ms (second t0) (second t1))
                                :cause @cause :jobs (mapv #(job-times (first t0) @%) @entries))]
                   (swap! slow conj r) (prn :batch r) (flush)))))))))
(defn trace-tick [runtime t & args]
  (binding [*tick* t] (apply original-tick runtime t args)))
(def events ["jdk.GCPhasePause" "jdk.SafepointBegin" "jdk.ExecuteVMOperation"
             "jdk.ThreadPark" "jdk.JavaMonitorEnter" "jdk.ThreadCPULoad"])
(defn overlaps? [sample event]
  (and (not (.isAfter (.getStartTime event) (Instant/parse (:end sample))))
       (not (.isBefore (.getEndTime event) (Instant/parse (:begin sample))))))
(defn event-summary [sample counts event]
  (let [name (.getName (.getEventType event))
        from (Instant/parse (:begin sample))
        to (Instant/parse (:end sample))
        later #(if (.isAfter %1 %2) %1 %2)
        earlier #(if (.isBefore %1 %2) %1 %2)
        duration (Duration/between (later from (.getStartTime event))
                                   (earlier to (.getEndTime event)))
        length (/ (.toNanos duration) 1e6)]
    (-> counts
        (update-in [name :count] (fnil inc 0))
        (update-in [name :max-overlap-ms] (fnil max 0.0) length))))

(defn correlate [path]
  (let [samples (vec @slow)]
    (with-open [r (RecordingFile. path)]
      (loop [counts (vec (repeat (count samples) {}))]
        (if (.hasMoreEvents r)
          (let [e (.readEvent r) name (.getName (.getEventType e))]
            (recur (if (some #{name} events)
                     (reduce-kv (fn [acc i sample]
                                  (if (overlaps? sample e)
                                    (update acc i #(event-summary sample % e))
                                    acc))
                                counts samples)
                     counts)))
          (mapv (fn [sample counts]
                  (assoc (select-keys sample [:trial :tick :begin]) :overlap counts))
                samples counts))))))

(defn control! []
  (let [started? (atom false)
        gate (CountDownLatch. 1)]
    (with-open [pool (executor/create {:workers 1 :timeout-ms 500})]
      (try
        (executor/map-work pool (fn [_] (reset! started? true) (.await gate)) [:controlled])
        false
        (catch clojure.lang.ExceptionInfo failure
          (and @started? (= {:type ::executor/timeout :timeout-ms 500} (ex-data failure))))
        (finally (.countDown gate))))))

(defn run-trial [index mode]
  (let [counters (ref test/*initial-report-counters*)
        trial {:index (inc index) :mode mode}
        clean? (binding [*trial* trial test/*report-counters* counters]
                 (case mode
                   "natural" (do
                               (test/test-var #'retarget/a-retargeted-take-replays-through-the-show-owner-with-identical-output)
                               (= {:test 1 :pass 56 :fail 0 :error 0} @counters))
                   "control" (control!)))
        causes (into [] (keep :cause) (filter #(= trial (:trial %)) @slow))
        verdict (case mode
                  "natural" (if (and clean? (empty? causes)) :passed :unexpected-failure)
                  "control" (if (and clean? (= [::executor/timeout] causes))
                              :expected-timeout :unexpected-failure))]
    (prn :trial (assoc trial :result verdict :checks @counters :causes causes))
    (flush)
    verdict))

(defn record-trials [modes]
  (let [file (Paths/get (System/getProperty "java.io.tmpdir") (into-array String ["worker.jfr"]))]
    (with-open [recording (Recording. (Configuration/getConfiguration "profile"))]
      (.setMaxSize recording (* 16 1024 1024))
      (doseq [event events] (.enable recording event))
      (.start recording)
      (try
        (with-redefs [executor/create observe-pool
                      executor/map-work traced-map
                      show/tick! trace-tick]
          (mapv run-trial (range) modes))
        (finally
          (.stop recording)
          (.dump recording file)
          (prn :file-bytes (.length (.toFile file)) :slow-batches (count @slow)
               :jfr-overlaps (if (seq @slow) (correlate file) []))
          (when-let [output (not-empty (System/getenv "TOLGLOW_1016_JFR_FILE"))]
            (Files/copy file (Paths/get output (make-array String 0)) (make-array CopyOption 0))
            (prn :retained-jfr output))
          (flush))))))

(let [modes (vec *command-line-args*)]
  (when-not (and (seq modes) (every? #{"natural" "control"} modes))
    (throw (ex-info "Choose natural or control batch trials" {:modes modes})))
  (let [verdicts (try (record-trials modes) (finally (shutdown-agents)))]
    (System/exit (if (some #{:unexpected-failure} verdicts) 1 0))))
