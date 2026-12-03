(require '[afterglow.render.frame :as frame]
         '[tolglow.bench-show :as bench]
         '[tolglow.perf.weighted-live.scene :as scene]
         '[tolglow.perf.weighted-venue :as venue]
         '[tolglow.show :as show])
(import '[com.sun.management ThreadMXBean]
        '[java.lang.management ManagementFactory]
        '[java.nio ByteBuffer]
        '[java.security MessageDigest]
        '[java.util HexFormat])

(def ^ThreadMXBean metrics (ManagementFactory/getThreadMXBean))

(defn sha [] (MessageDigest/getInstance "SHA-256"))

(defn hex [^MessageDigest digest] (.formatHex (HexFormat/of) (.digest digest)))

(defn write-data! [^MessageDigest digest data]
  (.update digest (.getBytes ^String (pr-str data) java.nio.charset.StandardCharsets/UTF_8)))

(defn compact-signature [compact]
  (let [digest (sha)]
    (write-data! digest (dissoc compact :fields))
    (let [bytes (reduce
                 (fn [total [attribute {:keys [values valid] :as field}]]
                   (let [^doubles values values, ^booleans valid valid
                         bytes (ByteBuffer/allocate (+ (* Long/BYTES (alength values)) (alength valid)))]
                     (write-data! digest [attribute (dissoc field :values :valid)])
                     (dotimes [i (alength values)] (.putLong bytes (Double/doubleToRawLongBits (aget values i))))
                     (dotimes [i (alength valid)] (.put bytes (byte (if (aget valid i) 1 0))))
                     (.update digest (.array bytes))
                     (+ total (.capacity bytes))))
                 0 (sort-by key (:fields compact)))]
      {:sha256 (hex digest) :bytes bytes})))

(defn packet-signature [packets]
  (let [digest (sha)]
    (doseq [^bytes packet packets] (.update digest packet))
    {:count (count packets) :sha256 (hex digest)}))

(defn frame-signature [{:keys [compact universes]}]
  {:universes (sort (keys universes))
   :dmx (packet-signature (map val (sort-by key universes)))
   :compact (compact-signature compact)})

(defn distributions [results]
  (into {} (map-indexed (fn [i k] [k (bench/distribution (map #(nth % i) results))]) [:wall-ms :cpu-ms :bytes])))

(defn collect-fixture-frames [pixels n]
  (let [{:keys [model volume-ids]} (scene/build pixels)
        sink (bench/capture-sink), clock (volatile! 0.0)
        runtime (show/create-runtime {:model model :workers 2 :workspace-options nil :recovery false
                                     :worker-timeout-ms 10000 :sink sink :independent-output? false
                                     :spatial-sampling {:workers 1} :physical-now-ms #(deref clock)})
        resolve! frame/resolve-contributions
        input (volatile! nil)
        events (volatile! [])]
    (show/attach-observer! runtime :parity
      (fn [] {:tracing? (constantly false)
              :events! (fn [_ e _ _] (vreset! events (filterv #(= "spatial" (namespace (:type %))) e)))
              :frame! (fn [_]) :close! (fn [])}))
    (try
      (with-redefs [frame/resolve-contributions
                    (fn [patch blocks options]
                      (when @input (throw (ex-info "Expected exactly one renderer invocation" {})))
                      (vreset! input [patch blocks options])
                      (resolve! patch blocks options))]
        (mapv (fn [i]
                (vreset! input nil)
                (let [positions (map :position (venue/volumes 4 scene/selection (/ i 20.0)))
                      receipts (mapv (fn [id p]
                                       (show/submit! runtime {:op :param/set :param :position :instance-id id
                                                              :command-id (str "move-" i "-" id) :value p}))
                                     volume-ids positions)
                      repatch (when (= i (quot n 2))
                                (show/submit! runtime :rig
                                  (update-in (get-in @(:state runtime) [:model :rig]) [:fixtures 0 :position 2] + 0.125)))
                      result (bench/projected-host-step! runtime sink clock [] i)]
                  (when-not (and @input
                                 (every? #(= :accepted (:status @%)) (cond-> receipts repatch (conj repatch)))
                                 (empty? (filter :fault (vals (get-in result [:model :instances])))))
                    (throw (ex-info "Fixed-clock show did not accept the frame" {:frame i})))
                  (let [events-hash (sha) patch (nth @input 0)]
                    (write-data! events-hash @events)
                    {:args @input :patch-size (count (:fixtures patch))
                     :host (assoc (frame-signature (:output @(:state runtime)))
                                  :packets (packet-signature (:packets result))
                                  :ordered-spatial-events {:count (count @events) :sha256 (hex events-hash)})})))
              (range n)))
      (finally (show/stop! runtime)))))

(defn measure [run!]
  (let [id (.getId (Thread/currentThread))
        bytes (.getThreadAllocatedBytes metrics id)
        cpu (.getCurrentThreadCpuTime metrics)
        wall (System/nanoTime)
        answer (run!)
        elapsed (- (System/nanoTime) wall)
        used (- (.getCurrentThreadCpuTime metrics) cpu)
        allocated (- (.getThreadAllocatedBytes metrics id) bytes)]
    (when-not (:compact answer) (throw (ex-info "Missing renderer output" {})))
    [(/ elapsed 1e6) (/ used 1e6) allocated]))

(let [[output pixels warmup runs] *command-line-args*
      pixels (parse-long pixels), warmup (parse-long warmup), runs (parse-long runs)]
  (try
    (when-not (and (.isThreadAllocatedMemoryEnabled metrics) (.isThreadCpuTimeEnabled metrics))
      (throw (ex-info "Fixture replay needs thread CPU and allocation counters" {})))
    (let [captures (collect-fixture-frames pixels 16)
          jobs (mapv (fn [{:keys [args]}] #(apply frame/resolve-contributions args)) captures)
          parity (mapv (fn [capture render!] (assoc (:host capture) :isolated (frame-signature (render!)))) captures jobs)]
      (doseq [render! (take warmup (cycle jobs))] (render!))
      (let [gc-before (bench/gc-snapshot)
            observations (mapv measure (take runs (cycle jobs)))
            summary {:render (when (seq observations) (distributions observations))
                     :environment {:java (System/getProperty "java.version") :host-cpu (bench/cpu-model)
                                   :clojure (clojure-version) :platform (System/getProperty "os.name")
                                   :jvm-arguments (vec (.getInputArguments (ManagementFactory/getRuntimeMXBean)))}
                     :gc-before gc-before :gc-after (bench/gc-snapshot)
                     :pixels pixels :frames (count captures) :warmup warmup :samples runs}]
        (spit output (pr-str (assoc summary :parity parity :observations observations)))
        (prn summary)))
    (finally (shutdown-agents))))
