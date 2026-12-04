(ns spatial-detail-capture
  "Capture-only, single-field spatial sampling experiment for tolgraven/tolglow#822."
  (:require [afterglow.render.ir :as ir]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [tolglow.bench-show :as bench]
            [tolglow.compiler :as compiler]
            [tolglow.perf.led-lod :as lod]
            [tolglow.perf.mixed-rig :as mixed]
            [tolglow.show :as show])
  (:import [java.lang.management ManagementFactory]
           [java.security MessageDigest]
           [java.util Arrays HexFormat IdentityHashMap]
           [java.util.concurrent.atomic LongAdder]))

(set! *warn-on-reflection* true)

(def ^:private options {:dimmers 48 :pars 48 :movers 16 :layers 16 :warmup 200 :samples 200})
(def ^:private ^:const pixels 10000)
(def ^:private ^:const columns 100)
(def ^:private ^:const stride 4)
(def ^:private x-factor 0.05)
(def ^:private z-factor 0.069)
(def ^:private bound (* 0.5 x-factor x-factor (/ (* stride stride) 8.0)))
(def ^:private math-ops #{:add :bar :const :multiply :param :position :sin :vec3})

(defn- require! [ok message data]
  (when-not ok (throw (ex-info message data))))

(defn- mixed-variant []
  (let [original-fixtures mixed/fixtures
        original-definitions mixed/definitions]
    (with-redefs [mixed/fixtures
                  (fn [opts]
                    (update (original-fixtures opts) :movers
                            (fn [heads]
                              (mapv #(assoc-in % [:channels :strobe]
                                               {:offset 12 :functions [{:start 0 :end 9 :type :no-function}
                                                                       {:start 10 :end 255 :type :strobe}]})
                                    heads))))
                  mixed/definitions
                  (fn [opts groups]
                    (let [definitions (original-definitions opts groups)
                          phase-path [0 0 :outputs :color :args 0 :args 1 :args 1 :args 0 :args]
                          before (get-in definitions phase-path)]
                      (require! (= [{:op :multiply :args [{:op :position :axis :x} x-factor]} {:op :bar}] before)
                                "Mixed-rig sine changed" {:phase before})
                      (-> definitions
                          (update-in phase-path conj {:op :multiply :args [{:op :position :axis :z} z-factor]})
                          ;; A hard half-beat gate on a profiled strobe channel.
                          (conj [{:id :capture-strobe :version 1 :targets (mapv :id (:movers groups))
                                  :outputs {:strobe {:op :multiply
                                                     :args [0.8 {:op :floor
                                                                 :args [{:op :multiply
                                                                         :args [2.0 {:op :fract :args [{:op :beat}]}]}]}]}}}
                                 4]))))]
      (mixed/corpus options pixels))))

(defn- positions-count [positions]
  (if (vector? positions) (count positions) (quot (alength ^doubles positions) 3)))

(defn- tree-ops [expression]
  (into #{} (keep :op) (tree-seq map? :args expression)))

(defn- candidate-expression? [expressions expected]
  ;; Exact expression recognition is intentional. No eligibility is inferred
  ;; from a field's name, sampled midpoints, or the number of position reads.
  (and (= #{:color :white} (set (keys expressions)))
       (= (select-keys expected [:color :white]) expressions)
       (every? math-ops (tree-ops (:color expressions)))))

(defn- sample-plan [^doubles positions]
  (let [n (positions-count positions)
        sample-columns (vec (distinct (concat (range 0 columns stride) [(dec columns)])))
        rows (quot n columns)
        samples-per-row (count sample-columns)
        sampled (double-array (* 3 rows samples-per-row))
        left-samples (int-array columns)
        fractions (double-array columns)]
    (require! (= pixels n (* columns rows)) "Wash does not cover the expected matrix" {:targets n})
    (dotimes [i n]
      (let [p (* 3 i)]
        (require! (and (== (mod i columns) (aget positions p))
                       (== 0.0 (aget positions (inc p)))
                       (== (quot i columns) (aget positions (+ 2 p))))
                  "Expected straight, unit-spaced ordered rows" {:index i})))
    (dotimes [row rows]
      (dotimes [sample samples-per-row]
        (System/arraycopy positions
                          (* 3 (+ (* row columns) (long (nth sample-columns sample))))
                          sampled
                          (* 3 (+ (* row samples-per-row) sample)) 3)))
    (dotimes [column columns]
      (let [left (min (quot column stride) (- samples-per-row 2))
            first-column (long (nth sample-columns left))
            last-column (long (nth sample-columns (inc left)))]
        (aset left-samples column (int left))
        (aset fractions column (/ (double (- column first-column)) (- last-column first-column)))))
    {:positions sampled :samples-per-row samples-per-row :targets n
     :left-samples left-samples :fractions fractions}))

(defn- expand [{:keys [^ints left-samples ^doubles fractions samples-per-row targets]} coarse]
  (let [^doubles source (get-in coarse [:outputs :color :values])
        out (double-array (* 3 (long targets)))
        whites (double-array targets)
        width (long samples-per-row)
        green (aget source 1)
        blue (aget source 2)
        ^doubles coarse-whites (get-in coarse [:outputs :white :values])]
    (Arrays/fill whites (aget coarse-whites 0))
    (dotimes [row (quot (long targets) columns)]
      (dotimes [column columns]
        (let [left (aget left-samples column)
              t (aget fractions column)
              a (aget source (* 3 (+ (* row width) left)))
              b (aget source (* 3 (+ (* row width) (inc left))))
              i (* 3 (+ (* row columns) column))]
          (aset out i (double (cond (== t 0.0) a
                                    (== t 1.0) b
                                    :else (+ a (* t (- b a))))))
          (aset out (inc i) green)
          (aset out (+ i 2) blue))))
    (-> coarse
        (assoc :count targets)
        (assoc-in [:outputs :color :values] out)
        (assoc-in [:outputs :white :values] whites))))

(defn- support [data candidate?]
  (let [compile ir/compile-batch
        evaluate ir/evaluate-batch
        expected (into {} (map (juxt :attribute :expression))
                       (:outputs (compiler/compile-plan (first (:definitions data)))))
        plans (IdentityHashMap.)
        counters (zipmap [:wash-calls :wash-full-targets :wash-evaluated :other-spatial-calls :other-spatial-evaluated :wash-ns]
                         (repeatedly #(LongAdder.)))]
    {:compile (fn [outputs]
                (cond-> (compile outputs)
                  (candidate-expression? outputs expected) (assoc ::wash true)))
     :evaluate
     (fn wrapped
       ([plan env positions] (wrapped plan env positions nil))
       ([plan env positions uvs]
        (cond
          (::wash plan)
          (let [start (System/nanoTime)
                n (positions-count positions)
                sampler (when candidate?
                          (do
                            (require! (and (not (vector? positions)) (nil? uvs))
                                      "Candidate requires an uncharted packed matrix" {})
                            (locking plans
                              (or (.get plans positions)
                                  (let [sampler (sample-plan positions)]
                                    (.put plans positions sampler)
                                    sampler)))))
                points (if sampler (:positions sampler) positions)
                coarse (evaluate plan env points uvs)
                result (if sampler (expand sampler coarse) coarse)]
            (.add ^LongAdder (:wash-ns counters) (- (System/nanoTime) start))
            (.increment ^LongAdder (:wash-calls counters))
            (.add ^LongAdder (:wash-full-targets counters) n)
            (.add ^LongAdder (:wash-evaluated counters) (positions-count points))
            result)

          :else
          (let [result (evaluate plan env positions uvs)]
            (when (some :spatial? (:outputs plan))
              (.increment ^LongAdder (:other-spatial-calls counters))
              (.add ^LongAdder (:other-spatial-evaluated counters) (positions-count positions)))
            result))))
     :reset! (fn [] (doseq [^LongAdder counter (vals counters)] (.reset counter)))
     :counts (fn [] (update-vals counters #(.sum ^LongAdder %)))}))

(defn- capture-run [data candidate? workers]
  (binding [*out* *err*]
    (println "ArtDMX capture" (if candidate? :interpolated :reference) "workers" workers))
  (let [{:keys [compile evaluate reset! counts]} (support data candidate?)
        clock (volatile! 0.0)
        sink (bench/capture-sink)
        faults (atom [])
        {:keys [warmup samples]} options]
    (with-redefs [ir/compile-batch compile ir/evaluate-batch evaluate]
      (let [{:keys [runtime]} (#'mixed/runtime-for (:model data) clock sink
                                                  {:workers workers :worker-timeout-ms 10000
                                                   :effect-log! #(swap! faults conj %)})
            tick #(bench/projected-host-step! runtime sink clock (:preview-indices data) %)]
        (try
          (dotimes [i warmup] (tick i))
          (reset!)
          (let [{:keys [allocated cpu]} (bench/worker-counters)
                frames (mapv (fn [i]
                               (let [alloc-before (allocated)
                                     cpu-before (cpu)
                                     captured (tick i)
                                     cpu-ms (/ (- (cpu) cpu-before) 1e6)
                                     bytes (- (allocated) alloc-before)]
                                 {:packets (:packets captured)
                                  :tick-ms (get-in captured [:stages-ms :tick])
                                  :owner-worker-cpu-ms cpu-ms :allocated-bytes bytes}))
                             (range warmup (+ warmup samples)))
                counts (counts)]
            (require! (not-any? #(= :effect/failed (:type %)) @faults) "An effect failed" {:first (first @faults)})
            (require! (= samples (:wash-calls counts)) "Wash was not evaluated once per measured frame"
                      {:counts counts :frames samples})
            {:frames frames
             :evaluation (assoc counts :wash-mean-ms (/ (:wash-ns counts) 1e6 samples))
             :distributions (into {} (map (fn [k] [k (bench/distribution (map k frames))])
                                          [:tick-ms :owner-worker-cpu-ms :allocated-bytes]))})
          (finally (show/stop! runtime)))))))

(defn- byte-at ^long [^bytes packet ^long i]
  (bit-and 255 (aget packet i)))

(defn- packed-pixel-oklab! [^bytes packet ^long red-index ^doubles lab]
  ;; The fixture's RGB emitters use unit primaries and its white adds evenly
  ;; to RGB, as in afterglow.render.photometry/emitter-spectrum.
  (let [white (byte-at packet (+ red-index 3))]
    (#'lod/oklab (/ (min 255 (+ white (byte-at packet red-index))) 255.0)
                 (/ (min 255 (+ white (byte-at packet (inc red-index)))) 255.0)
                 (/ (min 255 (+ white (byte-at packet (+ red-index 2)))) 255.0)
                 lab)))

(defn- oklab-distance ^double [^doubles first-color ^doubles second-color]
  (let [dl (- (aget first-color 0) (aget second-color 0))
        da (- (aget first-color 1) (aget second-color 1))
        db (- (aget first-color 2) (aget second-color 2))]
    (Math/sqrt (+ (* dl dl) (* da da) (* db db)))))

(defn- compare-capture [data reference candidate]
  (let [a (:frames reference) b (:frames candidate)
        universe->packet (into {} (map-indexed (fn [i universe] [universe i]) (range 1 (inc (:universes data)))))
        red-fields (into {} (for [{:keys [id universe address]} (take pixels (:rig data))]
                              [[(universe->packet universe) (+ 17 address)] (parse-long (subs id 6))]))
        discrete-fields (set (for [{:keys [id universe address]} (:rig data) :when (.startsWith ^String id "mover-")
                                   :let [absolute (+ (* (dec universe) 512) (dec address) 11)]]
                               [(quot absolute 512) (+ 18 (mod absolute 512))]))
        mover-pairs (* 2 (count discrete-fields))
        previous-error (int-array pixels)
        previous-reference (int-array pixels)
        reference-lab (double-array 3)
        candidate-lab (double-array 3)
        max-delta-e (double-array 1)
        counts (long-array 12)
        strobe-levels (volatile! #{})]
    (require! (= (count a) (count b)) "Frame count differs" {})
    (doseq [[frame expected actual] (map vector (range) a b)]
      (let [reference (:packets expected) candidate (:packets actual)]
        (require! (= (:universes data) (count reference) (count candidate)) "Universe count differs" {:frame frame})
        (doseq [[universe ^bytes p ^bytes q] (map vector (range) reference candidate)]
          (require! (= (alength p) (alength q)) "Packet length differs" {:frame frame :universe universe})
          (dotimes [i (alength p)]
            (let [before (byte-at p i)
                  after (byte-at q i)
                  difference (- after before)
                  absolute (Math/abs difference)
                  field [universe i]
                  pixel (get red-fields field)]
              (aset counts 0 (inc (aget counts 0)))
              (when (contains? discrete-fields field)
                (vswap! strobe-levels conj before)
                (aset counts 1 (inc (aget counts 1))))
              (if (some? pixel)
                (let [j (long pixel)]
                  (aset counts 2 (inc (aget counts 2)))
                  (when (even? j)
                    (require! (zero? difference) "Opaque foreground red changed"
                              {:frame frame :pixel j :before before :after after})
                    (aset counts 3 (inc (aget counts 3)))
                    (when (>= (mod j columns) 2)
                      (aset counts 10 (max (aget counts 10)
                                          (Math/abs (- before (aget previous-reference (- j 2))))))))
                  (when-not (zero? difference)
                    (aset counts 4 (inc (aget counts 4)))
                    (packed-pixel-oklab! p i reference-lab)
                    (packed-pixel-oklab! q i candidate-lab)
                    (aset max-delta-e 0 (max (aget max-delta-e 0) (oklab-distance reference-lab candidate-lab))))
                  (aset counts 5 (max (aget counts 5) absolute))
                  (aset counts 6 (+ (aget counts 6) absolute))
                  (when (pos? (long frame))
                    (let [error-step (Math/abs (- difference (aget previous-error j)))
                          reference-step (Math/abs (- before (aget previous-reference j)))]
                      (aset counts 7 (max (aget counts 7) error-step))
                      (aset counts 8 (+ (aget counts 8) error-step))
                      (aset counts 9 (+ (aget counts 9) reference-step))
                      (when (odd? j) (aset counts 11 (+ (aget counts 11) reference-step)))))
                  (aset previous-reference j (int before))
                  (aset previous-error j (int difference)))
                (when-not (zero? difference)
                  (throw (ex-info "A channel outside the lower wash's red changed"
                                  {:frame frame :field field :before before :after after})))))))))
    (require! (= #{0 204} @strobe-levels) "Strobe gate was not exercised" {:observed @strobe-levels})
    (require! (<= (aget counts 5) 1) "Final red exceeds one DMX code" {:actual (aget counts 5)})
    (require! (> (aget counts 10) 20) "The foreground did not exercise a hard edge" {})
    {:packet-bytes-compared (aget counts 0)
     :profiled-strobe-codes-compared (aget counts 1) :strobe-values @strobe-levels
     :unchanged-pan-tilt-words (* mover-pairs (count a))
     :red-codes-compared (aget counts 2) :opaque-foreground-red-compared (aget counts 3)
     :max-reference-foreground-red-jump (aget counts 10)
     :changed-red-codes (aget counts 4) :max-red-code-error (aget counts 5)
     :mean-absolute-red-code-error (/ (double (aget counts 6)) (aget counts 2))
     :max-red-temporal-error-step-codes (aget counts 7) :changed-other-bytes 0
     :red-quantized-shimmer-ratio (/ (double (aget counts 8)) (aget counts 9))
     :exposed-red-quantized-shimmer-ratio (/ (double (aget counts 8)) (aget counts 11))
     :max-oklab-delta-e (aget max-delta-e 0)
     :max-normalized-red-drive-error (/ (aget counts 5) 255.0)}))

(defn- packet-sha256 [capture]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (doseq [frame (:frames capture) ^bytes packet (:packets frame)]
      (.update digest packet))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn run [file]
  (let [data (mixed-variant)
        full (capture-run data false 1)
        candidate (capture-run data true 1)
        other (capture-run data true 2)
        comparison (compare-capture data full candidate)
        parallel (compare-capture data full other)
        stable? (every? true? (for [[a b] (map vector (:frames candidate) (:frames other))
                                    [^bytes p ^bytes q] (map vector (:packets a) (:packets b))]
                                (Arrays/equals p q)))
        report {:tolglow (bench/revision ".") :afterglow (bench/revision (System/getenv "AFTERGLOW_ROOT"))
                :java (System/getProperty "java.version") :load-average (.getSystemLoadAverage (ManagementFactory/getOperatingSystemMXBean))
                :geometry {:columns columns :rows (quot pixels columns) :stride stride :unquantized-red-error-bound bound}
                :fixtures (:counts data) :universes (:universes data) :cues (count (:definitions data)) :options options
                :packet-sha256 {:serial-reference (packet-sha256 full) :serial-candidate (packet-sha256 candidate)
                                :parallel-candidate (packet-sha256 other)}
                :serial-reference (dissoc full :frames) :serial-candidate (dissoc candidate :frames)
                :parallel-candidate (dissoc other :frames) :serial-comparison comparison :parallel-comparison parallel
                :candidate-byte-identical-between-worker-counts stable?}]
    (require! (and stable? (pos? (:changed-red-codes comparison))) "Expected real, deterministic interpolation" {:comparison comparison})
    (with-open [writer (io/writer file)]
      (pprint/pprint report writer))
    (pprint/pprint report)))

(try
  (run (first *command-line-args*))
  (finally (shutdown-agents)))
