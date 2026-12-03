(require '[tolglow.bench-show :as bench]
         '[tolglow.perf.weighted-live.scene :as scene]
         '[tolglow.perf.weighted-venue :as venue]
         '[tolglow.show :as show]
         '[tolglow.spatial :as spatial])
(import '[com.sun.management ThreadMXBean]
        '[java.lang.management ManagementFactory]
        '[java.security MessageDigest]
        '[java.util HexFormat])

(def ^ThreadMXBean thread-metrics (ManagementFactory/getThreadMXBean))

(defn measure! [counters run!]
  (let [{:keys [allocated cpu]} counters
        bytes (allocated), used (cpu), start (System/nanoTime)
        value (run!)
        elapsed (- (System/nanoTime) start)
        thread-cpu (- (cpu) used)
        allocation (- (allocated) bytes)]
    [value {:elapsed-ms (/ elapsed 1e6) :cpu-ms (/ thread-cpu 1e6) :bytes allocation}]))

(defn sample-field [stage advance]
  (fn [& args]
    (let [used (.getCurrentThreadCpuTime thread-metrics), start (System/nanoTime)
          result (apply advance args)
          elapsed (- (System/nanoTime) start)
          cpu (- (.getCurrentThreadCpuTime thread-metrics) used)]
      (when @stage (throw (ex-info "Multiple spatial advances in a fixed tick" {})))
      (vreset! stage {:spatial-elapsed-ms (/ elapsed 1e6) :spatial-cpu-ms (/ cpu 1e6)})
      result)))

(defn tick! [runtime sink clock ids i repatch-index]
  (let [positions (map :position (venue/volumes 4 scene/selection (/ i 20.0)))
        receipts (mapv (fn [id p]
                         (show/submit! runtime {:op :param/set :param :position :instance-id id
                                                :command-id (str "move-" i "-" id) :value p}))
                       ids positions)
        edit (when (= i repatch-index)
               (show/submit! runtime :rig
                 (update-in (get-in @(:state runtime) [:model :rig]) [:fixtures 0 :position 2] + 0.125)))
        result (bench/projected-host-step! runtime sink clock [] i)]
    (when-not (and (every? #(= :accepted (:status @%)) (cond-> receipts edit (conj edit)))
                   (= 18 (count (:packets result)))
                   (empty? (filter :fault (vals (get-in result [:model :instances])))))
      (throw (ex-info "Fixed-clock tick did not complete with all 18 universes" {:frame i})))
    result))

(defn timing [warmup samples]
  (let [{:keys [model volume-ids]} (scene/build 2048)
        sink (bench/capture-sink), clock (volatile! 0.0), stage (volatile! nil)
        runtime (show/create-runtime {:model model :workers 2 :workspace-options nil :recovery false
                                     :worker-timeout-ms 10000 :sink sink :independent-output? false
                                     :spatial-sampling {:workers 1} :physical-now-ms #(deref clock)})
        repatch (+ warmup (quot samples 2))
        digest (MessageDigest/getInstance "SHA-256")]
    (try
      (dotimes [i warmup] (tick! runtime sink clock volume-ids i repatch))
      (let [{:keys [allocated cpu] :as counters} (bench/worker-counters)
            gc-before (bench/gc-snapshot)]
        (when-not (and allocated cpu (.isCurrentThreadCpuTimeSupported thread-metrics))
          (throw (ex-info "Missing working CPU and allocated-byte counters" {})))
        (let [rows
              (with-redefs [spatial/advance (sample-field stage spatial/advance)]
                (mapv (fn [i]
                        (vreset! stage nil)
                        (let [[result metrics] (measure! counters #(tick! runtime sink clock volume-ids i repatch))]
                          (when-not @stage (throw (ex-info "Spatial advance was absent" {:frame i})))
                          (doseq [^bytes packet (:packets result)] (.update digest packet))
                          (assoc (merge metrics @stage) :frame i :tick-ms (get-in result [:stages-ms :tick]))))
                      (range warmup (+ warmup samples))))]
          {:environment {:os (System/getProperty "os.name") :java (System/getProperty "java.runtime.version")
                         :cpu (bench/cpu-model)
                         :jvm (vec (.getInputArguments (ManagementFactory/getRuntimeMXBean)))}
           :workload {:pixels 2048 :movers 64 :washes 8 :fields 4 :tick-ms 25.0 :warmup warmup :samples samples
                      :effect-workers 2 :field-workers 1 :counted-threads (:thread-count counters)
                      :packets (* samples 18) :packet-sha256 (.formatHex (HexFormat/of) (.digest digest))}
           :gc-before gc-before :gc-after (bench/gc-snapshot)
           :summary (into {} (for [metric (remove #{:frame} (keys (first rows)))]
                               [metric (bench/distribution (map metric rows))]))
           :observations rows}))
      (finally (show/stop! runtime)))))

(let [[output warmup samples] *command-line-args*]
  (try
    (let [capture (timing (parse-long warmup) (parse-long samples))]
      (spit output (pr-str capture))
      (prn (dissoc capture :observations)))
    (finally (shutdown-agents))))
