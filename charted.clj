(require '[afterglow.control.model :as control]
         '[afterglow.render.ir :as ir]
         '[afterglow.render.ir-reference :as reference]
         '[tolglow.bench-show :as bench]
         '[tolglow.compiler.batch :as batch]
         '[tolglow.show :as show])
(import '[com.sun.management ThreadMXBean]
        '[java.lang.management ManagementFactory]
        '[java.security MessageDigest]
        '[java.util Arrays HexFormat])

(def columns 100)
(def rows 100)
(def pixels (* columns rows))
(def host-frames 48)
(def warmup 180)
(def samples 240)

(defn constant [value] {:op :const :value value})

(defn expr [op & args] {:op op :args (vec args)})

(defn scale [factor term] (expr :multiply (constant factor) term))

(defn xz [axis] {:op :position :axis axis})

(defn uv [axis] {:op :surface-uv :axis axis})

(defn phase []
  (expr :add (scale 0.63 {:op :beat})
        (scale 0.25 (expr :cos (scale 1.7 {:op :beat})))))

(defn pulse []
  (expr :add (constant 0.61)
        (scale 0.17 (expr :cos (scale 0.0007 {:op :time :clock :absolute})))))

(defn interference []
  (let [angle (expr :add (scale 0.73 (xz :x)) (scale 0.53 (xz :z))
                    (scale 3.2 (uv :u)) (scale 1.7 (uv :v)) (phase))]
    (expr :add (constant 0.5) (scale 0.5 (expr :sin angle)))))

(defn shape []
  (expr :multiply (interference) (interference)
        (expr :subtract (constant 3.0) (scale 2.0 (interference)))))

(def outputs
  {:color (expr :vec3 (scale 0.84 (shape)) (expr :multiply (pulse) (shape)) (scale 0.25 (pulse)))
   :white (expr :add (constant 0.02) (scale 0.62 (shape)))
   :dimmer (pulse)})

(def definition {:id :charted-share :version 1 :params {} :outputs outputs})

(defn fixture [index]
  (let [row (quot index columns)
        column (mod index columns)
        u (/ column (double (dec columns)))
        v (/ row (double (dec rows)))
        x (- (* 4.0 u) 2.0)
        z (* 3.0 v)
        y (* 0.25 (Math/sin (* Math/PI u)) (Math/sin (* Math/PI v)))
        offset (* 5 index)]
    (cond-> {:id (str "charted-" index)
             :universe (inc (quot offset 512)) :address (inc (mod offset 512))
             :position [x y z] :channels {:red 1 :green 2 :blue 3 :white 4 :dimmer 5}}
      (< row (quot rows 2)) (assoc :surface-uv [(Math/pow u 1.42) (Math/pow v 1.12)]))))

(def fixtures (mapv fixture (range pixels)))

(def positions (double-array (mapcat :position fixtures)))

(def chart-coordinates
  (double-array (mapcat (fn [{:keys [surface-uv position]}]
                         (or surface-uv (take 2 position))) fixtures)))

(defn frame-env [frame]
  (let [ms (* 25.0 (inc frame))
        beat (/ ms 500.0)]
    {:time-ms ms :elapsed-ms ms :beat beat :elapsed-beats beat :params {}
     :meter {:beats-per-bar 4 :bars-per-phrase 4}}))

(defn raw-equal? [^doubles a ^doubles b]
  (and (= (alength a) (alength b))
       (loop [index 0]
         (or (= index (alength a))
             (and (= (Double/doubleToRawLongBits (aget a index))
                     (Double/doubleToRawLongBits (aget b index)))
                  (recur (inc index)))))))

(defn assert-raw! [shared old count]
  (let [color (first (filter #(= :color (:attribute %)) (:outputs shared)))]
    (assert (= [0 1] (:per-head color)))
    (assert (pos? (clojure.core/count (:hoisted shared))))
    (dotimes [frame host-frames]
      (let [env (frame-env frame)
            a (ir/evaluate-batch shared env positions chart-coordinates)
            b (reference/evaluate-batch old env positions chart-coordinates)]
        (assert (= count (:count a) (:count b)))
        (assert (= (set (keys outputs)) (set (keys (:outputs a))) (set (keys (:outputs b)))))
        (doseq [field (keys outputs)
                :let [x (get-in a [:outputs field]) y (get-in b [:outputs field])]]
          (assert (= (select-keys x [:type :components]) (select-keys y [:type :components])))
          (when-not (raw-equal? (:values x) (:values y))
            (throw (ex-info "Float64 field differs from the reference" {:frame frame :field field})))))))
  (prn {:arm :raw-parity :pixels count :frames host-frames
        :raw-components (* host-frames count 5)
        :registers (:registers shared) :constant-ops (clojure.core/count (:constant-fields shared))
        :hoisted-ops (clojure.core/count (:hoisted shared)) :per-head-ops (clojure.core/count (:per-head shared))
        :color-per-head-components [0 1]}))

(defn host-model []
  (let [fixture-model (control/new-show {:show-id "charted-share-872" :rig {:fixtures fixtures}})]
    (-> fixture-model
        (bench/command :publish {:op :registry/publish :kind :effects :definition definition})
        (bench/command :cue {:op :cue/put :cue {:id :charted-share :effect-id :charted-share}})
        (bench/command :launch {:op :cue/launch :cue-id :charted-share}))))

(defn capture-host [model compile evaluate]
  ;; These bindings apply only to this serial control or candidate run. Both
  ;; still enter Tolglow through its normal compiler, owner and packet sink.
  (let [samples-by-plan (atom {})
        clock (volatile! 0.0)
        sink (bench/capture-sink)
        patch {#'ir/compile-batch compile
               #'ir/evaluate-batch
               (fn [plan env ^doubles xyz ^doubles charts]
                 (let [sample-count (quot (alength xyz) 3)]
                   (assert charts)
                   (assert (= sample-count (quot (alength charts) 2)))
                   (swap! samples-by-plan update sample-count (fnil inc 0))
                   (evaluate plan env xyz charts)))}]
    (with-redefs-fn patch
      (fn []
        (let [runtime (show/create-runtime {:model model :sink sink :workspace-options nil
                                            :physical-now-ms #(deref clock) :workers 2
                                            :worker-timeout-ms 20000})]
          (try
            (let [indices [0 49 4999 5000 9123 9999]
                  received (mapv #(dissoc (bench/projected-host-step! runtime sink clock indices %) :stages-ms)
                                 (range host-frames))]
              (assert (= {pixels host-frames} @samples-by-plan) (pr-str @samples-by-plan))
              received)
            (finally (show/stop! runtime))))))))

(defn packet-hash [packets]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (doseq [frame packets, ^bytes packet frame] (.update digest packet))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn assert-host! []
  (let [step (batch/compile-effect definition fixtures)
        info (meta step)
        model (host-model)
        old (capture-host model reference/compile-batch reference/evaluate-batch)
        shared (capture-host model ir/compile-batch ir/evaluate-batch)]
    (assert (= :batch (:backend info)))
    (assert (= [nil] (:coordinate-samples info)) "All coordinate tuples must stay distinct")
    (doseq [frame (range host-frames)
            :let [{actual :packets :as a} (nth shared frame)
                  {expected :packets :as b} (nth old frame)]]
      (when-not (and (= (count actual) (count expected))
                     (every? true? (map (fn [^bytes x ^bytes y] (Arrays/equals x y)) actual expected))
                     (= (dissoc a :packets) (dissoc b :packets)))
        (throw (ex-info "Production capture differs from the unshared reference" {:frame frame}))))
    (let [packets (mapv :packets shared)
          digests (mapv #(packet-hash [%]) packets)]
      (assert (> (count (set digests)) 1) "Animated fields must change the capture")
      (prn {:arm :production-capture :frames host-frames :universes (count (first packets))
            :packets (reduce + (map count packets)) :pixels pixels :changed-frames (count (set digests))
            :sha256 (packet-hash packets) :coordinate-samples (:coordinate-samples info)
            :model-intents-preview-and-packet-equality true}))))

(defn percentile [ordered probability]
  (nth ordered (dec (long (Math/ceil (* probability (count ordered)))))))

(defn stats [samples]
  (let [ordered (vec (sort samples))]
    {:p50 (percentile ordered 0.5) :p95 (percentile ordered 0.95) :p99 (percentile ordered 0.99)}))

(def result-holder (volatile! nil))

(defn arm [name plan evaluate ^ThreadMXBean bean envs]
  (let [nanos (long-array samples)
        allocations (long-array samples)]
    (dotimes [i samples]
      (let [env (nth envs i)
            before-allocation (.getCurrentThreadAllocatedBytes bean)
            before-time (System/nanoTime)
            output (evaluate plan env positions chart-coordinates)
            elapsed (- (System/nanoTime) before-time)
            allocated (- (.getCurrentThreadAllocatedBytes bean) before-allocation)]
        (aset nanos i (long elapsed))
        (aset allocations i (long allocated))
        (vreset! result-holder output)))
    {:implementation name :nanos (vec nanos) :allocated-bytes (vec allocations)
     :milliseconds (stats (map #(/ % 1e6) nanos)) :bytes-per-frame (stats allocations)}))

(defn benchmark! [shared old output]
  (let [^ThreadMXBean bean (ManagementFactory/getThreadMXBean)
        envs (mapv frame-env (range samples))
        run (fn [version]
              (case version
                :reference (arm version old reference/evaluate-batch bean envs)
                :shared (arm version shared ir/evaluate-batch bean envs)))]
    (assert (.isThreadAllocatedMemorySupported bean))
    (.setThreadAllocatedMemoryEnabled bean true)
    (dotimes [frame warmup]
      (let [env (frame-env frame)]
        (vreset! result-holder (reference/evaluate-batch old env positions chart-coordinates))
        (vreset! result-holder (ir/evaluate-batch shared env positions chart-coordinates))))
    (let [pairs (mapv (fn [order] (mapv run order))
                      [[:reference :shared] [:shared :reference] [:reference :shared]])]
      (doseq [pair pairs, result pair]
        (prn (dissoc result :nanos :allocated-bytes)))
      (spit output (pr-str {:java (System/getProperty "java.runtime.version")
                           :pixels pixels :warmup warmup :frames-per-arm samples :pairs pairs})))))

(let [shared (ir/compile-batch outputs)
      old (reference/compile-batch outputs)]
  (try
    (prn {:java (System/getProperty "java.runtime.version") :processors (.availableProcessors (Runtime/getRuntime))})
    (assert-raw! shared old pixels)
    (assert-host!)
    (when-not (= "true" (System/getenv "TOL872_PARITY_ONLY"))
      (benchmark! shared old (first *command-line-args*)))
    (finally (shutdown-agents))))
