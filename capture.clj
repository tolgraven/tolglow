(require '[clojure.edn :as edn]
         '[clojure.string :as str]
         '[tolglow.bench-show :as bench]
         '[tolglow.perf.weighted-live.gc-pauses :as pauses]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase])

(import '[com.sun.management ThreadMXBean]
        '[java.lang.management ManagementFactory]
        '[java.nio.file Files NoSuchFileException Path Paths]
        '[java.security MessageDigest]
        '[java.time Duration Instant]
        '[java.util ArrayList HexFormat]
        '[jdk.jfr Recording]
        '[jdk.jfr.consumer RecordedEvent RecordingFile])

(set! *warn-on-reflection* true)

(def warmup 200)
(def samples 400)
(def ^ThreadMXBean threads (ManagementFactory/getPlatformMXBean ThreadMXBean))
(def active (volatile! nil))
(def owner-id (.threadId (Thread/currentThread)))

(defn thread-cpu [id] (.getThreadCpuTime threads (long id)))
(defn owner-cpu [] (.getCurrentThreadCpuTime threads))

(defn hook [stage f]
  (fn [& args]
    (if-let [[^ArrayList owner ^ArrayList worker] @active]
      (let [lists (if (= owner-id (.threadId (Thread/currentThread))) owner worker)
            start (System/nanoTime)
            cpu (owner-cpu)
            result (apply f args)
            cpu-end (owner-cpu)
            end (System/nanoTime)]
        (.add ^ArrayList lists [stage start end (- cpu-end cpu)])
        result)
      (apply f args))))

(defn observe-factory [stage f]
  (fn [& args] (hook stage (apply f args))))

(def stages
  '[[tolglow.show/owner-cycle! :owner]
    [tolglow.show/advance-transport :transport]
    [tolglow.event-subscribers/advance :scheduled-events]
    [tolglow.event-subscribers/advance-ramps :ramps]
    [tolglow.show/render-frame :render-frame]
    [tolglow.show/prepare-compiler! :prepare-compiler]
    [tolglow.events/commit :commit-events]
    [tolglow.spatial/advance :spatial]
    [afterglow.runtime.engine/advance :engine]
    [afterglow.runtime.executor/map-work :worker-map]
    [afterglow.render.ir/evaluate-batch :evaluate-batch]
    [tolglow.compiler.batch/finish-fields :finish-fields]
    [afterglow.render.frame/validate-batches :validate-batches]
    [afterglow.render.frame/merge-packed-batches! :merge-packed]
    [afterglow.render.frame/merge-general-batch! :merge-general]
    [afterglow.render.frame/pack-dense-state :pack-dense]
    [afterglow.render.frame/pack-general-state :pack-general]
    [afterglow.render.layers/compose-fields :compose-fields]
    [tolglow.show/send-output! :send-output]
    [tolglow.showcase/on-frame! :showcase-player]])

(defn stage-hooks []
  (into {#'afterglow.render.compute/frame-renderer
         (observe-factory :resolve-frame @#'afterglow.render.compute/frame-renderer)}
        (map (fn [[sym stage]]
               (let [v (or (find-var sym) (throw (ex-info "Missing stage" {:symbol sym})))]
                 [v (hook stage @v)])))
        stages))

(def observed-events
  {"jdk.ThreadPark" 1
   "jdk.JavaMonitorEnter" 1
   "jdk.JavaMonitorWait" 1
   "jdk.ThreadSleep" 1
   "jdk.Compilation" 2
   "jdk.SafepointBegin" 1
   "jdk.ExecuteVMOperation" 1})

(defn frame-events [path]
  (with-open [file (RecordingFile. path)]
    (loop [result {:anchors [] :events []}]
      (if (.hasMoreEvents file)
        (let [event (.readEvent file)
              name (.. event getEventType getName)
              thread (.getThread event)
              id (when thread (.getJavaThreadId thread))]
          (recur
           (cond
             (= name "tolglow.WeightedLiveClockAnchor")
             (update result :anchors conj (.getStartTime event))

             (and (contains? observed-events name)
                  (or (#{"jdk.Compilation" "jdk.SafepointBegin" "jdk.ExecuteVMOperation"} name)
                      (= owner-id id)))
             (update result :events conj
                     {:type name :at (.getStartTime event) :duration-ns (.toNanos (.getDuration event))
                      :thread (when thread (cond (= owner-id id) :owner :else :jvm))
                      :path (when-let [stack (.getStackTrace event)]
                              (->> (.getFrames stack)
                                   (map (fn [^jdk.jfr.consumer.RecordedFrame frame]
                                          (str (.. frame getMethod getType getName) "/" (.. frame getMethod getName))))
                                   (take 14)
                                   vec))})
             :else result)))
        result))))

(defn record-jfr [capture!]
  (let [open @#'pauses/open-recording!
        finish @#'pauses/finish-recording!
        extra (volatile! nil)]
    (let [report
          (with-redefs-fn
            {#'pauses/open-recording!
             (fn [owned clock]
               (open owned clock)
               (doseq [[name threshold] observed-events]
                 (doto (.enable ^Recording (:recording @owned) ^String name)
                   (.withThreshold (Duration/ofMillis (long threshold)))
                   (.withStackTrace))))
             #'pauses/finish-recording!
             (fn [owned clock]
               (let [report (finish owned clock)]
                 (when (= :aligned (:status report))
                   (vreset! extra (frame-events (:path owned))))
                 report))}
            #(pauses/observe (fn [] (System/nanoTime)) capture!))
          origin (first (sort (:anchors @extra)))]
      (cond-> report
        origin (assoc :jfr-events
                      (mapv (fn [{:keys [^Instant at] :as event}]
                              (-> event (dissoc :at)
                                  (assoc :start-ns (.toNanos (Duration/between origin at)))))
                            (:events @extra)))))))

(defn read-proc [^String name]
  (let [path (Paths/get name (make-array String 0))]
    (when (Files/isReadable path)
      (try (Files/readString path)
           (catch NoSuchFileException _ nil)))))

(defn proc-numbers [path]
  (when-let [content (read-proc path)]
    (mapv parse-long (str/split (str/trim content) #"\s+"))))

(defn cgroup-cpu []
  (when-let [content (read-proc "/sys/fs/cgroup/cpu.stat")]
    (into {} (map (fn [line]
                      (let [[label value] (str/split line #"\s+")]
                        [(keyword label) (parse-long value)])))
            (str/split-lines content))))

(defn worker-ids []
  (into [] (filter (fn [id]
                     (when-let [info (.getThreadInfo threads (long id))]
                       (str/starts-with? (.getThreadName info) "afterglow-runtime-"))))
        (.getAllThreadIds threads)))

(defn worker-sched-path []
  (let [tasks (Paths/get "/proc/self/task" (make-array String 0))]
    (when (Files/isDirectory tasks (make-array java.nio.file.LinkOption 0))
      (with-open [paths (Files/list tasks)]
        (let [matches (into []
                            (filter (fn [^Path task]
                                      (some-> (read-proc (str (.resolve task "comm")))
                                              (str/starts-with? "afterglow-runti"))))
                            (iterator-seq (.iterator paths)))]
          (when (= 1 (count matches))
            (str (.resolve ^Path (first matches) "schedstat"))))))))

(defn model-receipt [model]
  (assoc (select-keys model [:frame-number :revision :time-ms :master])
         :transport (select-keys (:transport model) [:beat :bpm :playing?])
         :instances (mapv #(select-keys % [:cue-id :effect-id :effect-version :phase :order
                                             :priority :params :state :started-at-ms :release-at-ms])
                          (sort-by :order (vals (:instances model))))
         :events (mapv #(select-keys % [:status :reason]) (get-in model [:event-subscribers :recent]))))

(defn digest-rows [rows]
  (let [digest (MessageDigest/getInstance "SHA-256")
        hex (HexFormat/of)]
    {:model-projection-sha256
     (.formatHex hex (.digest digest (.getBytes (pr-str (mapv :model rows)) java.nio.charset.StandardCharsets/UTF_8)))
     :ordered-artdmx-sha256
     (do (doseq [row rows
                 ^bytes packet (:packets row)]
           (.update digest packet))
         (.formatHex hex (.digest digest)))
     :packet-count (transduce (map (comp count :packets)) + 0 rows)
     :packet-bytes (transduce (mapcat (fn [row] (map #(alength ^bytes %) (:packets row)))) + 0 rows)}))

(defn span-covered? [[_ outer-start outer-end] [_ start end]]
  (<= outer-start start end outer-end))

(defn capture-loop [runtime sink staged? expected-workers]
  (let [worker-ids (worker-ids)
        read-worker-cpu #(transduce (map thread-cpu) + 0 worker-ids)
        read-allocated #(.getThreadAllocatedBytes threads (long owner-id))
        owner-sched #(proc-numbers "/proc/thread-self/schedstat")
        worker-path (when (= expected-workers 1) (worker-sched-path))
        worker-sched #(when worker-path (proc-numbers worker-path))
        _ (when-not (= expected-workers (count worker-ids))
            (throw (ex-info "Unexpected warm effect worker count" {:expected expected-workers :actual (count worker-ids)})))
        cgroup-start (cgroup-cpu)
        gc-start (bench/gc-snapshot)
        rows
        (mapv (fn [i]
                (let [owner (ArrayList.)
                      worker (ArrayList.)
                      sched-before (owner-sched)
                      worker-sched-before (worker-sched)
                      throttle-before (:nr_throttled (cgroup-cpu))
                      allocated-before (read-allocated)
                      worker-before (read-worker-cpu)
                      owner-before (owner-cpu)
                      _ (when staged? (vreset! active [owner worker]))
                      start (System/nanoTime)
                      _ (show/tick! runtime (* 25.0 i))
                      end (System/nanoTime)
                      _ (when staged? (vreset! active nil))
                      owner-after (owner-cpu)
                      worker-after (read-worker-cpu)
                      allocated-after (read-allocated)
                      throttle-after (:nr_throttled (cgroup-cpu))
                      sched-after (owner-sched)
                      worker-sched-after (worker-sched)
                      state @(:state runtime)
                      model (model-receipt (:model state))]
                  (when (or (not= (inc i) (:frame-number model))
                            (some (get-in state [:status]) [:error :output-error :reactive-error]))
                    (throw (ex-info "Showcase did not commit the expected frame" {:tick i :status (:status state) :frame (:frame-number model)})))
                  {:i i :start-ns start :end-ns end :owner-cpu-ns (- owner-after owner-before)
                   :worker-cpu-ns (- worker-after worker-before)
                   :owner-allocation-bytes (- allocated-after allocated-before)
                   :owner-runqueue-ns (when (and sched-before sched-after) (- (second sched-after) (second sched-before)))
                   :worker-runqueue-ns (when (and worker-sched-before worker-sched-after)
                                         (- (second worker-sched-after) (second worker-sched-before)))
                   :cgroup-throttle-events (when (and throttle-before throttle-after) (- throttle-after throttle-before))
                   :owner-spans (vec owner) :worker-spans (vec worker)
                   :model model :packets @(:latest sink)}))
              (range warmup (+ warmup samples)))]
    (when staged?
      (doseq [{:keys [i start-ns end-ns owner-spans worker-spans]} rows
              :let [frame [:tick start-ns end-ns]
                    counts (frequencies (map first owner-spans))
                    work (some #(when (= :worker-map (first %)) %) owner-spans)]]
        (when-not (and (every? #(= 1 (get counts %)) [:owner :render-frame :engine :resolve-frame :showcase-player :send-output :packet-encode])
                       (every? (partial span-covered? frame) owner-spans)
                       (every? #(and work (span-covered? work %)) worker-spans))
          (throw (ex-info "Inconsistent per-frame stage receipts" {:i i :counts counts})))))
    {:rows rows :worker-count (count worker-ids)
     :cgroup-start cgroup-start :cgroup-end (cgroup-cpu)
     :gc-start gc-start :gc-end (bench/gc-snapshot)}))

(defn changes [rows]
  (loop [prev nil [row & more] rows out []]
    (if row
      (let [inventory (fn [row]
                        (-> row :model
                            (update :instances #(mapv (fn [instance]
                                                        (select-keys instance [:order :cue-id :phase])) %))
                            (select-keys [:instances :events])))
            current (inventory row)]
        (recur current more (conj out (cond-> (dissoc row :model :packets)
                                       (not= current prev)
                                       (assoc :changes (into {} (remove (fn [[key value]] (= value (get prev key)))) current))))))
      out)))

(defn capture [mode]
  (let [staged? (contains? #{"stages" "serial-stages"} mode)
        serial? (contains? #{"serial" "serial-stages"} mode)
        faults (atom [])
        original (bench/capture-sink)
        sink (cond-> original staged? (update :send! #(hook :packet-encode %)))
        model (showcase/model)
        runtime (show/create-runtime {:model model
                                      :workspace-options nil :workers 1 :worker-timeout-ms 10000
                                      :effect-log! #(swap! faults conj %)
                                      :serial-effects? serial? :sink sink})]
    (try
      (let [player (showcase/play! runtime)
            run (fn []
                  (dotimes [i warmup]
                    (when staged? (vreset! active [(ArrayList.) (ArrayList.)]))
                    (show/tick! runtime (* 25.0 i))
                    (when staged? (vreset! active nil)))
                  (let [measure #(capture-loop runtime sink staged? (if serial? 0 1))]
                    (if staged? (record-jfr measure) (measure))))
            report (if staged? (with-redefs-fn (stage-hooks) run) (run))
            status (showcase/status player)
            failed (filter #(= :effect/failed (:type %)) @faults)]
        (when (or (seq failed) (seq (:missed status)) (seq (:outcomes status)) (seq (:rejected status)))
          (throw (ex-info "Timeline or effects failed" {:failed (count failed) :status status})))
        (-> report
            (assoc :mode (keyword mode)
                   :recorded-at (str (Instant/now))
                   :options {:warmup warmup :samples samples :logical-interval-ms 25 :fixtures (count (get-in model [:rig :fixtures]))}
                   :environment {:java (System/getProperty "java.runtime.version")
                                 :os (System/getProperty "os.name") :arch (System/getProperty "os.arch")
                                 :processors (.availableProcessors (Runtime/getRuntime))
                                 :heap-bytes (.maxMemory (Runtime/getRuntime))
                                 :load-average (.getSystemLoadAverage (ManagementFactory/getOperatingSystemMXBean))}
                   :parity (digest-rows (:rows report))
                   :timeline (select-keys status [:timeline :beat :bar :accepted :pending]))
            (update :rows changes)))
      (finally
        (vreset! active nil)
        (show/stop! runtime)))))

(defn capture-main [[mode output]]
  (when-not (and (contains? #{"control" "stages" "serial" "serial-stages"} mode) output)
    (throw (ex-info "Usage: capture.clj control|stages|serial|serial-stages OUTPUT.edn" {})))
  (when (Boolean/getBoolean "clojure.compiler.direct-linking")
    (throw (ex-info "The capture needs direct linking disabled" {})))
  (when-not (and (.isThreadCpuTimeEnabled threads) (.isThreadAllocatedMemoryEnabled threads))
    (throw (ex-info "Thread CPU and allocation counters must be enabled" {})))
  (spit output (str (pr-str (capture mode)) "\n"))
  (shutdown-agents))

(when-not (Boolean/getBoolean "showcase.capture.library-only")
  (capture-main *command-line-args*))
