(ns tolglow.bench-scheduled-launch
  "Capture-only calibration for the incremental owner cost of a committed
  exact-target agent cue launch. See bench_scheduled_launch/README.md."
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [tolglow.bench-show :as bench]
            [tolglow.show :as show])
  (:import [com.sun.management ThreadMXBean]
           [java.lang.management ManagementFactory]
           [java.nio.file Files]
           [java.time Instant]))

(def ^:private ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))

(def ^:private tempo 120.0)

(def ^:private workers 2)

(def ^:private owner-source {:conversation-id "launch-cost-bench" :run-id "capture-only"})

(def ^:private calibration-counts [4 24])

(def ^:private validation-counts [5 13])

(defn- check! [condition message details]
  (when-not condition
    (throw (ex-info message details))))

(defn- register-cues [{:keys [model fixtures]}]
  (let [targets (into [] (filter #(str/starts-with? (:id %) "mover-")) fixtures)
        cues (mapv #(assoc % :cue-id (str "bench-launch-" (:id %))) targets)]
    {:model (reduce (fn [m {:keys [id cue-id]}]
                      (-> m
                          (bench/command [cue-id :definition]
                                         {:op :registry/publish :kind :effects
                                          :definition {:id cue-id :version 1 :targets [id]
                                                       :params {:level {:type :number :default 0.95 :bounds [0.0 1.0]}}
                                                       :outputs {:dimmer {:op :param :key :level}}}})
                          (bench/command [cue-id :cue]
                                         {:op :cue/put :cue {:id cue-id :effect-id cue-id :priority 20}})))
                    (update model :transport assoc :bpm tempo :playing? true)
                    cues)
     :cues cues}))

(defn- host [model]
  (let [capture (volatile! nil)
        runtime (show/create-runtime {:model model :workers workers :workspace-options nil
                                      :spatial-sampling {:workers 1}
                                      :sink {:description {:type :memory-dmx :network false}
                                             :send! #(vreset! capture {:universes %1 :frame-number %2})}})
        compiles (volatile! 0)]
    (swap! (:compiler-context runtime) update :compiler
           (fn [compiler]
             (fn [program]
               (vswap! compiles inc)
               (compiler program))))
    {:runtime runtime :capture capture :compiles compiles}))

(defn- ms-at [beat] (* beat (/ 60000.0 tempo)))

(defn- tool-at! [runtime time-ms events command-id]
  ;; Dispatch normally. Drive the manual owner after ingress and before the
  ;; blocking agent caller asks for its receipt, as in the scheduler tests.
  (let [submit! show/submit!]
    (with-redefs [show/submit! (fn [rt type payload & [authority]]
                                (let [receipt (submit! rt type payload authority)]
                                  (show/tick! rt time-ms)
                                  receipt))]
      (show/dispatch-tool! runtime "schedule_events" {:events events}
                           (assoc owner-source :command-id command-id)))))

(defn- events-for [targets due-beat]
  (mapv (fn [{:keys [cue-id]}]
          {:id (str cue-id "-beat-" due-beat) :op "cue/launch" :cue-id cue-id
           :at {:beat due-beat} :launch {:mode "one-shot" :duration {:beats 0.5}}})
        targets))

(defn- measure! [{:keys [runtime compiles]} time-ms]
  (let [prior @compiles
        start-cpu (.getCurrentThreadCpuTime threads)
        start-wall (System/nanoTime)]
    (show/tick! runtime time-ms)
    (let [wall-ns (- (System/nanoTime) start-wall)
          cpu-ns (- (.getCurrentThreadCpuTime threads) start-cpu)]
      {:wall-ns wall-ns :cpu-ns cpu-ns :compiles (- @compiles prior)})))

(defn- instance-targets [instances]
  (into {}
        (keep (fn [[_ {:keys [cue-id targets definition system]}]]
                (when (and (string? cue-id) (str/starts-with? cue-id "bench-launch-"))
                  [cue-id {:targets (vec (or targets (:targets definition))) :rendered? (some? (:last-frame-number system))}])))
        instances))

(defn- dimmer-byte [capture {:keys [universe address channels]}]
  (when-let [buffer (get-in capture [:universes universe])]
    (bit-and 255 (aget ^bytes buffer (- (+ address (:dimmer channels)) 2)))))

(defn- verify-due! [{:keys [runtime capture]} beat targets event-ids]
  (let [{:keys [model status]} @(:state runtime)
        expected (into {} (map (fn [{:keys [id cue-id]}] [cue-id {:targets [id] :rendered? true}])) targets)
        active (instance-targets (:instances model))
        fired (into #{} (comp (filter #(and (== beat (:at-beat %)) (= :fired (:status %)))) (map :event-id))
                    (:recent (show/schedule runtime)))]
    (check! (and (== beat (get-in model [:transport :beat]))
                 (= expected active) (= (set event-ids) fired)
                 (= (:frame-number model) (:frame-number @capture))
                 (seq (:universes @capture))
                 (not-any? status [:error :output-error]))
            "Expected cue instances and captured frame on their committed due beat"
            {:beat beat :actual-beat (get-in model [:transport :beat])
             :expected expected :active active :fired fired :expected-events event-ids :status status})))

(defn- trial! [{:keys [baseline launches cues]} beat launch-counts baseline-first?]
  (let [lines (mapv (fn [offset offset-index n]
                      (let [due (+ beat offset)
                            targets (subvec cues offset-index (+ offset-index n))]
                        {:due-beat due :targets targets :events (events-for targets due)}))
                    [1 2] [0 32] launch-counts)
        events (vec (mapcat :events lines))
        posted-at (ms-at beat)]
    (show/tick! (:runtime baseline) posted-at)
    (if (seq events)
      (let [receipt (tool-at! (:runtime launches) posted-at events (str "post-" beat))]
        (check! (and (= :accepted (:status receipt))
                     (= (mapv :id events) (:event-ids receipt))
                     (= (mapv #(double (get-in % [:at :beat])) events) (:due-beats receipt)))
                "Agent schedule post did not commit the requested beat lines" {:ack receipt}))
      (show/tick! (:runtime launches) posted-at))
    (mapv (fn [{:keys [due-beat targets events]}]
            (let [due-ms (ms-at due-beat)
                  before-ms (- due-ms 25.0)]
              (show/tick! (:runtime baseline) before-ms)
              (show/tick! (:runtime launches) before-ms)
              (let [[control launched] (if baseline-first?
                                         [(measure! baseline due-ms) (measure! launches due-ms)]
                                         (let [launched (measure! launches due-ms)] [(measure! baseline due-ms) launched]))]
                (verify-due! baseline due-beat [] [])
                (verify-due! launches due-beat targets (mapv :id events))
                (doseq [target targets]
                  (let [reference (dimmer-byte @(:capture baseline) target)
                        actual (dimmer-byte @(:capture launches) target)]
                    (check! (and (some? reference) (some? actual) (> actual reference))
                            "A launched cue did not brighten its exact captured target"
                            {:beat due-beat :fixture (:id target) :baseline reference :launch actual})))
                {:due-beat due-beat :launch-count (count targets) :baseline-first? baseline-first?
                 :baseline control :launches launched})))
          lines)))

(defn- trials! [fixture first-beat n counts]
  (into [] (mapcat #(trial! fixture (+ first-beat (* 4 %)) counts (even? %))) (range n)))

(defn- difference [sample field]
  (- (get-in sample [:launches field]) (get-in sample [:baseline field])))

(defn- micros [nanos] (/ nanos 1e3))

(defn- wall-us [sample] (micros (difference sample :wall-ns)))

(defn- count-cost [samples]
  (:p50 (bench/distribution (map #(/ (wall-us %) (:launch-count %)) samples))))

(defn- summarize [samples unit-cost]
  (let [dist (fn [f] (bench/distribution (map f samples)))
        launch-count (:launch-count (first samples))
        prediction (* launch-count unit-cost)
        median (:p50 (dist wall-us))]
    {:n (count samples)
     :example-due-beat (:due-beat (first samples))
     :baseline-tick-us (dist #(micros (get-in % [:baseline :wall-ns])))
     :launch-tick-us (dist #(micros (get-in % [:launches :wall-ns])))
     :paired-wall-delta-us (dist wall-us)
     :paired-owner-cpu-delta-us (dist #(micros (difference % :cpu-ns)))
     :baseline-programs-compiled (dist #(get-in % [:baseline :compiles]))
     :launch-programs-compiled (dist #(get-in % [:launches :compiles]))
     :estimate-us prediction :estimate-minus-median-us (- prediction median)}))

(defn- summarize-lines [samples unit-cost]
  (into (sorted-map)
        (map (fn [[n rows]] [n (summarize rows unit-cost)]))
        (group-by :launch-count samples)))

(defn- local-text [path]
  (let [file (io/file path)]
    (when (.canRead file) (str/trim (Files/readString (.toPath file))))))

(defn- load-average []
  (.getSystemLoadAverage (ManagementFactory/getOperatingSystemMXBean)))

(defn- machine []
  {:os (System/getProperty "os.name") :os-version (System/getProperty "os.version")
   :arch (System/getProperty "os.arch")
   :cpu-model (some->> (local-text "/proc/cpuinfo") (re-find #"(?m)^model name\s*:\s*(.+)$") second)
   :cgroup-cpu-max (local-text "/sys/fs/cgroup/cpu.max")
   :jvm (System/getProperty "java.vm.name") :java (System/getProperty "java.runtime.version")
   :jvm-args (vec (.getInputArguments (ManagementFactory/getRuntimeMXBean)))
   :jvm-processors (.availableProcessors (Runtime/getRuntime))
   :jvm-max-heap-bytes (.maxMemory (Runtime/getRuntime))})

(defn- raw-sample [{:keys [due-beat launch-count baseline-first? baseline launches]}]
  [due-beat launch-count baseline-first?
   (:wall-ns baseline) (:wall-ns launches) (:cpu-ns baseline) (:cpu-ns launches)
   (:compiles baseline) (:compiles launches)])

(defn profile
  "Warm both runtimes, quantify no-launch pairing noise, then calibrate and
  run a separate two-beat validation. n counts whole two-line rounds."
  [warmup n]
  (check! (and (pos-int? warmup) (pos-int? n)) "Use positive round counts" {:warmup warmup :samples n})
  (check! (.isCurrentThreadCpuTimeSupported threads) "Owner CPU timing is unavailable on this JVM" {})
  (.setThreadCpuTimeEnabled threads true)
  (let [{:keys [model cues]} (register-cues (bench/corpus 2048 64))
        baseline (host model)]
    (try
      (let [launches (host model)
            fixture {:baseline baseline :launches launches :cues cues}]
        (try
          ;; Touch all target programs before any sample. Additional warm
          ;; rounds exercise both JVM paths without consuming measured data.
          (trial! fixture 0 [32 32] true)
          (trials! fixture 4 warmup calibration-counts)
          (let [warm-beat (* 4 (inc warmup))
                load-before (load-average)
                gc-before (bench/gc-snapshot)
                placebo (trials! fixture warm-beat n [0 0])
                calibration (trials! fixture (+ warm-beat (* 4 n)) n calibration-counts)
                ;; Give each trained launch count equal weight. Holdout data
                ;; has not been collected when this coefficient is computed.
                costs-by-count (into (sorted-map)
                                     (map (fn [[count rows]] [count (count-cost rows)]))
                                     (group-by :launch-count calibration))
                unit-cost (/ (reduce + (vals costs-by-count)) (count costs-by-count))
                validation (trials! fixture (+ warm-beat (* 8 n)) n validation-counts)
                load-after (load-average)
                gc-after (bench/gc-snapshot)]
            (check! (pos? unit-cost) "Calibration did not distinguish a positive cost" {:costs costs-by-count})
            (check! (every? #(zero? (+ (get-in % [:baseline :compiles]) (get-in % [:launches :compiles])))
                            (concat placebo calibration validation))
                    "Measured cached-launch ticks unexpectedly compiled a program" {})
            {:recorded-at (str (Instant/now))
             :unit-cost {:value unit-cost :unit :microseconds
                         :provenance {:method :mean-of-count-level-median-paired-wall-deltas-per-launch
                                      :calibration-cost-by-count-us costs-by-count
                                      :covers [:due-schedule-delivery :first-frame-evaluation :render-and-memory-capture]
                                      :excludes [:schedule-posting :steady-state-effects :program-compilation :gpu
                                                 :room-rendering :physical-output :model-inference]
                                      :tolglow-base (System/getProperty "tolglow.benchmark.base")
                                      :afterglow-revision (System/getProperty "tolglow.benchmark.afterglow")
                                      :workload {:pixels 2048 :moving-heads 64 :base-effects 4 :effect-workers workers
                                                 :spatial-workers 1 :tempo-bpm tempo :logical-frame-period-ms 25
                                                 :backend :cpu :programs :cache-warmed :sink :in-memory-dmx}
                                      :machine (machine) :system-load-average [load-before load-after]
                                      :warmup-rounds warmup :sample-rounds n}}
             :gc {:before gc-before :after gc-after}
             :placebo (summarize-lines placebo unit-cost)
             :calibration (summarize-lines calibration unit-cost)
             :validation (summarize-lines validation unit-cost)
             :raw-columns [:due-beat :launch-count :baseline-first? :baseline-wall-ns :launch-wall-ns
                           :baseline-owner-cpu-ns :launch-owner-cpu-ns :baseline-compiles :launch-compiles]
             :raw {:placebo (mapv raw-sample placebo)
                   :calibration (mapv raw-sample calibration)
                   :validation (mapv raw-sample validation)}})
          (finally (show/stop! (:runtime launches)))))
      (finally (show/stop! (:runtime baseline))))))

(defn -main
  "Write an EDN receipt to stdout or an optional output file."
  [& [warmup rounds output]]
  (let [receipt (profile (if warmup (parse-long warmup) 80) (if rounds (parse-long rounds) 100))]
    (if output
      (with-open [writer (io/writer output)] (pprint/pprint receipt writer))
      (pprint/pprint receipt))))
