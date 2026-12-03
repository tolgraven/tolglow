(ns tolglow.perf.beat-gate-cost
  "Meter the beat-gate proof and replay the sources sent by the paced show."
  (:require [afterglow.output.scheduler :as scheduler]
            [afterglow.output.timeline :as timeline]
            [afterglow.render.ir :as ir]
            [afterglow.sync.session :as session]
            [tolglow.bench-show :as bench]
            [tolglow.perf.beat-gate-replay :as replay]
            [tolglow.perf.weighted-live :as weighted]
            [tolglow.show :as show])
  (:import [com.sun.management OperatingSystemMXBean ThreadMXBean]
           [java.lang.management ManagementFactory]
           [java.security MessageDigest]
           [java.util Arrays HexFormat]
           [java.util.concurrent ExecutorService TimeUnit]))

(def ^:private group-var @#'replay/group-var)

(def ^:private lanes [:ordinary :cached :cached :ordinary])

(def ^:private ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))

(def ^:private ^OperatingSystemMXBean os (ManagementFactory/getOperatingSystemMXBean))

(defn- observe [rows f]
  (let [allocated (.getCurrentThreadAllocatedBytes threads)
        cpu (.getCurrentThreadCpuTime threads)
        start (System/nanoTime)
        result (f)
        end (System/nanoTime)
        elapsed-cpu (- (.getCurrentThreadCpuTime threads) cpu)
        bytes (- (.getCurrentThreadAllocatedBytes threads) allocated)]
    (vswap! rows conj {:wall-ms (/ (- end start) 1e6) :cpu-ms (/ elapsed-cpu 1e6) :allocated-bytes bytes})
    result))

(defn- groups-for [arm]
  (let [ordinary @group-var]
    (if (= :cached arm) (#'replay/candidate-groups ordinary nil) ordinary)))

(defn- metered-groups [arm calls]
  (let [groups (groups-for arm)]
    (fn [outputs prepare bind-pure]
      (mapv (fn [{:keys [evaluate] :as group}]
              (assoc group :evaluate (fn [env] (observe calls #(evaluate env)))))
            (groups outputs prepare bind-pure)))))

(defn- meter-arm [arm rig forecast?]
  (let [groups (volatile! []) builds (volatile! []) owner (volatile! [])
        run-batch ir/evaluate-batch run-tick show/tick!]
    (with-redefs-fn {group-var (metered-groups arm groups)
                     #'session/clock-at (#'replay/clock-with-seek session/clock-at)
                     #'ir/evaluate-batch (fn [plan env positions uvs]
                                           (observe builds #(run-batch plan env positions uvs)))
                     #'show/tick! (fn [runtime time-ms]
                                    (observe owner #(run-tick runtime time-ms nil)))}
      (fn []
        (let [{:keys [runtime] :as host} (#'replay/host rig forecast? true)]
          (try
            {:arm arm :frames (mapv (fn [i] (#'replay/tick! host i)) (range 66))
             :groups @groups :numeric-builds @builds :ticks @owner}
            (finally (show/stop! runtime))))))))

(defn- distribution [values]
  (when (seq values) (bench/distribution values)))

(defn- summarize-stage [rows]
  {:samples (count rows)
   :wall-ms (distribution (map :wall-ms rows))
   :cpu-ms (distribution (map :cpu-ms rows))
   :allocated-bytes (distribution (map :allocated-bytes rows))
   :total-cpu-ms (reduce + (map :cpu-ms rows))
   :total-allocated-bytes (reduce + (map :allocated-bytes rows))})

(defn- summarize-metered [{:keys [arm groups numeric-builds ticks]}]
  {:arm arm
   :field-group (summarize-stage groups)
   :numeric-build (summarize-stage numeric-builds)
   :owner-tick (summarize-stage ticks)
   :raw {:field-group groups :numeric-build numeric-builds :owner-tick ticks}})

(defn- assert-fixed-parity! [ordinary candidate]
  (doseq [[index a b] (map vector (range) (:frames ordinary) (:frames candidate))]
    (bench/check! a b)
    (when-not (= (:receipts a) (:receipts b))
      (throw (ex-info "Command receipts differ" {:tick index :ordinary (:receipts a) :candidate (:receipts b)})))))

(defn- packet-sha256 [packets]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (doseq [^bytes packet packets] (.update digest packet))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn- metered-lane [rig forecast?]
  (doseq [arm [:ordinary :cached]] (meter-arm arm rig forecast?))
  (let [runs (mapv #(meter-arm % rig forecast?) lanes)
        ordinary (first runs) frames (:frames ordinary) packets (mapcat :packets frames)]
    (doseq [run (rest runs)] (assert-fixed-parity! ordinary run))
    (when-not (every? (fn [[a b]] (< (count (:numeric-builds b)) (count (:numeric-builds a))))
                      [[(nth runs 0) (nth runs 1)] [(nth runs 3) (nth runs 2)]])
      (throw (ex-info "The benchmark did not exercise reuse" {:forecast? forecast?})))
    {:lane (if forecast? :authored-forecast :direct)
     :frames-per-arm (count frames) :matched-artdmx-packets-per-arm (count packets)
     :matched-command-receipts-per-arm (count (mapcat :receipts frames))
     :packet-sha256 (packet-sha256 packets)
     :arms (mapv summarize-metered runs)}))

(defn- run-options [model clock]
  {:model model :frame-rate 40 :workers 1 :worker-timeout-ms 10000 :workspace-options nil
   :recovery false :batch? true :adaptive-keyframes {:enabled? false} :physical-now-ms clock})

(defn- scene [rig forecast?]
  (bench/command (#'replay/show-model rig forecast?) :paced-launch {:op :cue/launch :cue-id :beat-gated}))

(defn- paced-sink [wire clock]
  (let [encode (bench/capture-sink)]
    (assoc encode :send! (fn [universes id]
                          ((:send! encode) universes id)
                          (swap! wire conj {:id id :at-ms (clock) :packets @(:latest encode)})))))

(defn- watch! [source key rows]
  (add-watch source key (fn [_ _ before after]
                          (let [row (get after key)]
                            (when (and row (not (identical? (get before key) row)))
                              (swap! rows conj row))))))

(defn- wait-until [clock target]
  (let [remaining (- target (clock))]
    (when (pos? remaining)
      (.sleep TimeUnit/NANOSECONDS (long (Math/ceil (* remaining 1e6))))
      (recur clock target))))

(defn- resources [clock]
  {:at-ms (clock) :process-cpu-ms (/ (.getProcessCpuTime os) 1e6)
   :all-thread-allocated-bytes (.getTotalThreadAllocatedBytes threads)})

(defn- windows [clock grid first-slot last-slot]
  (resources clock)
  (wait-until clock (timeline/deadline grid first-slot))
  (let [before (resources clock)]
    (wait-until clock (timeline/deadline grid (inc last-slot)))
    (let [after (resources clock)]
      {:measured-wall-ms (- (:at-ms after) (:at-ms before))
       :process-cpu-ms (- (:process-cpu-ms after) (:process-cpu-ms before))
       :all-thread-allocated-bytes (- (:all-thread-allocated-bytes after) (:all-thread-allocated-bytes before))})))

(defn- assert-healthy! [runtime]
  (let [{:keys [model status]} @(:state runtime)
        faulted (into [] (keep (fn [[id i]] (when (:fault i) id))) (:instances model))
        publication (select-keys (scheduler/status (:publisher runtime)) [:error :render-error :failed-publications])]
    (when (or (seq faulted) (:error status) (:output-error status) (seq publication))
      (throw (ex-info "Show reported a fault" {:faulted faulted :status status :publication publication})))))

(defn- capture-paced [arm model warmup slots]
  (let [origin (System/nanoTime) clock #(/ (- (System/nanoTime) origin) 1e6)
        first-slot (inc warmup) last-slot (+ warmup slots) render-lock (Object.)
        wire (atom []) renders (atom []) outputs (atom []) start scheduler/start!
        render-slot show/render-slot!
        watch-start (fn [owner period render!]
                      (watch! (:timeline owner) :last renders)
                      (watch! (:status owner) :output-timing outputs)
                      (start owner period
                             (fn [ticket]
                               (locking render-lock
                                 (when (<= (:slot ticket) last-slot) (render! ticket))))))]
    (with-redefs-fn {group-var (groups-for arm) #'scheduler/start! watch-start
                     #'show/render-slot! (fn [runtime ticket]
                                           (render-slot runtime ticket)
                                           (assert-healthy! runtime))}
      (fn []
        (let [runtime (show/start! (run-options model clock) (constantly (paced-sink wire clock)))
              owner (:publisher runtime) grid @(:timeline owner)]
          (try
            (let [window (windows clock grid first-slot last-slot)]
              (wait-until clock (timeline/deadline grid (+ 3 last-slot)))
              ;; Fence the producer once the measurement is over. Closing the
              ;; scheduler interrupts its threads, including any worker wait.
              (locking render-lock (scheduler/close! owner))
              (when-not (.awaitTermination ^ExecutorService @(:scheduler owner) 30 TimeUnit/SECONDS)
                (throw (ex-info "Paced producer did not stop" {:arm arm})))
              (assert-healthy! runtime)
              {:arm arm :renders @renders :outputs @outputs :wire @wire :resources window
               :first-slot first-slot :last-slot last-slot})
            (finally (show/stop! runtime))))))))

(defn- replay-packets [model times]
  (let [clock (volatile! 0.0) sink (bench/capture-sink)
        runtime (show/create-runtime (assoc (run-options model #(deref clock)) :sink sink))]
    (try
      (into {} (map (fn [[source-time show-time]]
                      (vreset! clock show-time)
                      (vreset! (:latest sink) [])
                      (show/tick! runtime show-time)
                      (assert-healthy! runtime)
                      [source-time @(:latest sink)])) times)
      (finally (show/stop! runtime)))))

(defn- packet-equal? [a b]
  (and (seq a) (= (count a) (count b))
       (every? true? (map #(Arrays/equals ^bytes %1 ^bytes %2) a b))))

(defn- verify-paced [model idle {:keys [arm renders outputs wire first-slot last-slot resources]}]
  (let [matched (weighted/measured-outputs outputs wire)
        accepted (filterv :sink-at-ms matched)
        time-pairs (into [] (comp (filter :show-time-ms) (map (juxt :deadline-ms :show-time-ms))) renders)
        by-source (replay-packets model time-pairs)
        measured? #(<= first-slot (:slot %) last-slot)
        measured (filterv measured? accepted)
        complete (filterv #(and (measured? %) (:ready-at-ms %)) renders)
        packet-count (reduce + (map #(count (get-in % [:transport :packets])) measured))]
    (when-not (= (count wire) (count accepted))
      (throw (ex-info "A paced sink callback has no publisher receipt"
                      {:arm arm :callbacks (count wire) :receipts (count accepted)})))
    (when-not (and (seq measured) (some #(pos? (:frame-id %)) measured))
      (throw (ex-info "No active sources were delivered in the measured window" {:arm arm})))
    (doseq [{:keys [frame-id source-time-ms transport slot source]} accepted]
      (let [expected (if (zero? frame-id) idle (get by-source source-time-ms))]
        (when-not (packet-equal? expected (:packets transport))
          (throw (ex-info "Paced ArtDMX differs from ordinary replay at its source time"
                          {:arm arm :frame-id frame-id :slot slot :source source :source-time-ms source-time-ms
                           :expected-sha (packet-sha256 expected) :actual-sha (packet-sha256 (:packets transport))})))))
    {:arm arm :nominal-slots (inc (- last-slot first-slot)) :render-attempts (count (filter measured? renders))
     :completed-renders (count complete) :completed-render-ms (distribution (map :cost-ms complete))
     :on-time-renders (count (filter #(<= (:ready-at-ms %) (:deadline-ms %)) complete))
     :transport-receipts (count measured) :total-transport-receipts-checked (count accepted)
     :artdmx-packets-checked packet-count :total-artdmx-packets-checked (reduce + (map #(count (get-in % [:transport :packets])) accepted))
     :source-counts (frequencies (map :source measured))
     :packet-sha256 (packet-sha256 (mapcat #(get-in % [:transport :packets]) measured))
     :resources resources
     :outputs (mapv #(update % :transport dissoc :packets) matched)
     :renders renders}))

(defn- paced-lane [rig forecast? warmup slots]
  (let [model (scene rig forecast?)
        idle (get (replay-packets (#'replay/show-model rig forecast?) [[0.0 0.0]]) 0.0)
        captured (mapv #(capture-paced % model warmup slots) lanes)]
    {:lane (if forecast? :authored-forecast :direct) :warmup-slots warmup :slots slots
     :arms (mapv #(verify-paced model idle %) captured)}))

(defn -main [mode path & [pixel-arg warmup-arg slots-arg]]
  (try
    (when-not (and (.isCurrentThreadCpuTimeSupported threads) (.isThreadCpuTimeEnabled threads)
                   (.isThreadAllocatedMemorySupported threads) (.isThreadAllocatedMemoryEnabled threads))
      (throw (ex-info "This benchmark requires JVM thread CPU and allocation counters" {})))
    (let [pixels (parse-long (or pixel-arg "2048"))
          warmup (parse-long (or warmup-arg "160")) slots (parse-long (or slots-arg "240"))
          _ (when-not (every? pos-int? [pixels warmup slots])
              (throw (ex-info "Pixel, warmup and slot counts must be positive integers" {})))
          rig (#'replay/fixtures pixels)
          result (case mode
                   "fixed" {:lanes (mapv #(metered-lane rig %) [false true])}
                   "paced-direct" (paced-lane rig false warmup slots)
                   "paced-forecast" (paced-lane rig true warmup slots))
          report (assoc result :pixels pixels :mode mode :source {:tolglow (bench/revision ".")
                                                                 :afterglow (bench/revision (System/getenv "AFTERGLOW_ROOT"))}
                        :machine {:cpu (bench/cpu-model) :arch (System/getProperty "os.arch") :os (System/getProperty "os.name")
                                  :java (System/getProperty "java.version") :processors (.availableProcessors (Runtime/getRuntime))
                                  :max-heap-bytes (.maxMemory (Runtime/getRuntime)) :load-average (.getSystemLoadAverage os)})]
      (spit path (str (pr-str report) "\n"))
      (prn (if (:lanes report)
             (update report :lanes #(mapv (fn [lane] (update lane :arms (fn [arms] (mapv (fn [x] (dissoc x :raw)) arms)))) %))
             (update report :arms #(mapv (fn [x] (dissoc x :outputs :renders)) %)))))
    (finally (shutdown-agents))))
