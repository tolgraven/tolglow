(ns tolglow.perf.pixel-modifiers
  "Measure what one colour modifier adds to a complete show tick on a large
  pixel rig (#908). Every case runs the same positional wash over 2,048 RGB
  pixels and one white-only head. The higher-priority modifiers target the
  entire rig. Each interleaved tick captures all patched universes in memory
  and checks that the modifier changes RGB while preserving white.

  `-general` lanes repeat each modifier case on Afterglow's general native
  layer path (runtime option `:typed-layers? false`) and require byte-equal
  packets every frame. When the paired Afterglow has the typed path
  (`:typed-path?` in the report), every typed lane frame must report typed
  composition in the frame's metadata; a revision without it measures the
  general path in both lanes. The translucent case launches the keyhole at
  instance opacity 0.6; the HDR case measures the guard against an HDR wash.

    AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run -m tolglow.perf.pixel-modifiers [warmup samples [pixels]]"
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [tolglow.bench-show :as bench]
            [tolglow.effects :as fx]
            [tolglow.show :as show])
  (:import [java.lang.management ManagementFactory]
           [java.util Arrays]))

(def ^:private tau (* 2.0 Math/PI))

(defn- op [operator & args] {:op operator :args (mapv fx/expression args)})

(def ^:private beat {:op :beat :clock :absolute})

(def ^:private x (fx/position :x))

(def ^:private y (fx/position :y))

(def ^:private z (fx/position :z))

(def ^:private p fx/param)

(defn- number [default low high] {:type :number :default default :bounds [low high]})

(defn- sine [cycles] (fx/add 0.5 (fx/multiply 0.5 (op :sin (fx/multiply tau cycles)))))

(defn- fract [value] (op :fract value))

(defn- floor [value] (op :floor value))

(def ^:private pixels-per-universe 170)

(def ^:private min-pixels 128)

(def ^:private max-pixels (* pixels-per-universe 32767))

(def ^:private dmx-offset 18)

(def ^:private dmx-size 512)

(def ^:private white-level 0.4)

(def ^:private white-byte 102)

(defn pixels
  "RGB pixels in a 64-column grid, 11 m wide and 5 m tall, three channels each."
  [n]
  (when-not (and (pos-int? n) (<= min-pixels n max-pixels))
    (throw (ex-info "Pixel count must fit at least two rows and leave an Art-Net universe for the white fixture"
                    {:pixels n :min-pixels min-pixels :max-pixels max-pixels})))
  (let [last-row (double (quot (dec n) 64))]
    (mapv (fn [i]
            (let [column (mod i 64) row (quot i 64)]
              {:id (str "pixel-" i) :universe (inc (quot i pixels-per-universe))
               :address (inc (* 3 (mod i pixels-per-universe)))
               :position [(- (* 11.0 (/ column 63.0)) 5.5) (* 5.0 (/ row last-row)) 0.0]
               :channels {:red 1 :green 2 :blue 3}}))
          (range n))))

(defn capture-sink
  "Capture owned ArtDMX packets at the show transport boundary. Reset :latest
  before a tick and check the recorded frame number afterwards."
  []
  (let [latest (volatile! nil)]
    {:latest latest
     :description {:type :artdmx-capture :network false}
     :send! (fn [universes frame-number]
              (vreset! latest {:frame-number frame-number
                               :sends (inc (:sends @latest 0))
                               :packets (into {} (map (fn [[u bytes]] [u (artnet/artdmx-packet u 1 bytes)])) universes)}))
     :close! (fn [])}))

(defn- unsigned-byte [^bytes packet index]
  (bit-and (aget packet index) 0xff))

(defn captured-packets!
  "Require one current send with a complete ArtDMX payload for every patched universe."
  [sink frame-number expected-universes]
  (let [{:keys [sends packets] captured-frame :frame-number} @(:latest sink)
        actual-universes (set (keys packets))]
    (when-not (and (= 1 sends) (= frame-number captured-frame) (= expected-universes actual-universes))
      (throw (ex-info "Expected one complete ArtDMX capture for the current tick"
                      {:frame-number frame-number :captured-frame captured-frame :sends sends
                       :expected-universes expected-universes :actual-universes actual-universes})))
    (doseq [[u ^bytes packet] packets]
      (when-not (and (= (+ dmx-offset dmx-size) (alength packet))
                     (= (dec u) (+ (unsigned-byte packet 14) (* 256 (unsigned-byte packet 15))))
                     (= dmx-size (+ (* 256 (unsigned-byte packet 16)) (unsigned-byte packet 17))))
        (throw (ex-info "Invalid ArtDMX packet for a patched universe" {:frame-number frame-number :universe u}))))
    packets))

(defn dmx-byte
  "Read a one-based DMX slot from a validated packet capture."
  [packets universe address]
  (unsigned-byte (get packets universe) (+ dmx-offset (dec address))))

(defn packets-equal? [a b]
  (and (seq a) (= (set (keys a)) (set (keys b)))
       (every? (fn [[u packet]] (Arrays/equals ^bytes packet ^bytes (get b u))) a)))

(defn rgb-changed?
  "Compare the occupied RGB payload slots, excluding the packet headers and spare channels."
  [rgb-slots a b]
  (boolean
   (some (fn [[u slots]]
           (let [end (+ dmx-offset slots)]
             (not (Arrays/equals ^bytes (get a u) dmx-offset end ^bytes (get b u) dmx-offset end))))
         rgb-slots)))

(def ^:private wash-color
  "A moving positional wash with varied hue and saturation, so the HSV
  filters meet greys, primaries and mixes."
  (fx/rgb (sine (fx/add (fx/multiply x 0.11) (fx/divide beat 8.0)))
          (sine (fx/subtract (fx/multiply y 0.17) (fx/divide beat 6.0)))
          (fx/add 0.2 (fx/multiply 0.6 (sine (fx/add (fx/multiply x -0.07) (fx/multiply y 0.05) (fx/divide beat 16.0)))))))

(defn- bloom-band
  "The legacy bloom measure, as in `tolglow.showcase.looks/bloom-keyhole`."
  []
  (let [dx (fx/subtract x (p :center-x))
        dy (fx/subtract y (p :center-y))
        distance (fx/divide (op :sqrt (fx/add (fx/multiply dx dx) (fx/multiply dy dy))) (p :reach))
        fraction (fx/mix (p :min) (p :max) (sine (fx/subtract (fx/divide beat (p :beats)) 0.25)))
        outside (fx/subtract (op :abs (fx/subtract distance fraction)) (fx/multiply 0.5 (p :width)))]
    (fx/clamp (fx/subtract 1.0 (fx/divide outside (fx/add (fx/multiply (p :halo) (p :width)) 1.0e-4))))))

(def ^:private bloom-params
  {:beats (number 8.0 0.25 64.0) :min (number 0.0 0.0 1.5) :max (number 1.0 0.0 1.5)
   :width (number 0.3 0.0 1.0) :halo (number 0.5 0.0 2.0) :center-x (number 0.0 -20.0 20.0)
   :center-y (number 0.3 -20.0 20.0) :reach (number 4.8 0.5 40.0)})

(def ^:private previous-color {:op :previous :attribute :color :default [0.0 0.0 0.0]})

(defn- filter-layer [operator]
  {:transforms [{:attribute :color :value {:op operator :args [previous-color {:op :incoming :attribute :color}]}}]})

(defn- hash3
  "Dave Hoskins' hash without sine, as in Tolglow #920's darkening sparkle."
  [a b c]
  (let [h (fract (fx/add (fx/multiply a 0.1031) (fx/multiply b 0.11369) (fx/multiply c 0.13787)))]
    (fract (fx/multiply 7.13 h (fx/add h 33.33)))))

(defn- sparkle-level
  "A seeded sparkle: each pixel has `:chance` of a spark per sixteenth, fading
  over `:fade` beats. The same expression as #920's `sparkle-shade`."
  []
  (let [time (fx/multiply beat 4.0)
        slot (floor time)
        within (fract time)
        head-hash (fx/add (fx/multiply x 12.9898) (fx/multiply y 78.233) (fx/multiply z 37.719))
        spark (fn [age]
                (let [cell (fx/subtract slot age)
                      cell (fx/subtract cell (fx/multiply 4096.0 (floor (fx/divide cell 4096.0))))
                      drawn (hash3 head-hash (fx/add cell 0.5) (fx/add (p :seed) 0.25))
                      lit (floor (fx/clamp (fx/add 1.0 (fx/subtract (p :chance) drawn)) 0.0 1.0))
                      beats (fx/divide (fx/add within age) 4.0)]
                  (fx/multiply lit (fx/clamp (fx/subtract 1.0 (fx/divide beats (p :fade)))))))]
    (apply op :max (map (comp spark double) (range 6)))))

(defn- grade [level]
  (fx/rgb (fx/multiply (p :dim) level) (fx/multiply (p :desaturate) level) (fract (fx/multiply (p :hue-shift) level))))

(def ^:private shade-params
  {:dim (number 0.6 0.0 1.0) :desaturate (number 0.3 0.0 1.0) :hue-shift (number 0.1 -0.5 0.5)})

(defn- definitions [targets]
  (let [mask (fx/mix (fx/subtract 1.0 (p :keyhole-opacity)) 1.0 (bloom-band))]
    {:wash {:id :wash :version 1 :targets targets :priority 10 :params {}
            :outputs {:color (fx/clamp wash-color) :white white-level}}
     ;; As tolglow.showcase.looks/bloom-keyhole.
     :keyhole {:id :keyhole :version 1 :targets targets :priority 50
               :params (assoc bloom-params :keyhole-opacity (number 0.85 0.0 1.0))
               :layer {:transforms [{:attribute :color
                                     :value {:op :multiply :args [previous-color {:op :incoming :attribute :color}]}}]}
               :outputs {:color (fx/clamp (fx/rgb mask mask mask))}}
     ;; As the composition hue transform, without writing colour of its own.
     :rotate-hue {:id :rotate-hue :version 1 :targets targets :priority 50 :params {}
                  :layer {:transforms [{:attribute :color :value {:op :rotate-hue :args [previous-color 1/6]}}]}}
     ;; #920's shading bloom.
     :shade {:id :shade :version 1 :targets targets :priority 50 :params (merge bloom-params shade-params)
             :layer (filter-layer :color-grade) :outputs {:color (grade (bloom-band))}}
     ;; #920's colour guard with a restricted palette.
     :guard {:id :guard :version 1 :targets targets :priority 50
             :params {:min-saturation (number 0.55 0.0 1.0) :hue-center (number 0.08 0.0 1.0)
                      :hue-restriction (number 0.6 0.0 1.0)}
             :layer (filter-layer :color-guard)
             :outputs {:color (fx/rgb (p :min-saturation) (p :hue-restriction) (p :hue-center))}}
     ;; #920's darkening sparkle, above the guard.
     :sparkle {:id :sparkle :version 1 :targets targets :priority 60
               :params (merge {:chance (number 0.15 0.0 1.0) :fade (number 0.75 0.1 1.5) :seed (number 656.0 0.0 9999.0)}
                              shade-params {:dim (number 0.85 0.0 1.0)})
               :layer (filter-layer :color-grade) :outputs {:color (grade (sparkle-level))}}}))

(def cases
  "Each case's cues, launched in order, their launch options and whether the
  show renders with HDR. :wash-hdr is the baseline for the HDR case."
  {:wash {:cues [:wash]}
   :multiply {:cues [:wash :keyhole]}
   :rotate-hue {:cues [:wash :rotate-hue]}
   :color-grade {:cues [:wash :shade]}
   :color-guard {:cues [:wash :guard]}
   :guard-sparkle {:cues [:wash :guard :sparkle]}
   ;; Instance opacity becomes member opacity: the keyhole mixes over the wash.
   :multiply-translucent {:cues [:wash :keyhole] :launch {:keyhole {:system {:opacity 0.6}}}}
   :wash-hdr {:cues [:wash] :hdr? true}
   :color-guard-hdr {:cues [:wash :guard] :hdr? true}})

(def ^:private baselines {:color-guard-hdr :wash-hdr})

(defn- launch-cue [launches model id]
  (let [{:keys [model ack]} (control/apply-command model (cond-> {:op :cue/launch :cue-id id :command-id (name id)
                                                                  :source :benchmark :time-ms 0
                                                                  :show-id (:show-id model) :epoch (:epoch model)}
                                                           (launches id) (assoc :launch (launches id))))]
    (when-not (= :accepted (:status ack))
      (throw (ex-info "Benchmark cue launch failed" {:cue-id id :ack ack})))
    model))

(defn- make-show [fixtures effects {:keys [cues launch hdr?] :or {launch {}}}]
  (reduce (partial launch-cue launch)
          (reduce (fn [model {:keys [id priority] :as effect}]
                    (-> model
                        (assoc-in [:registry :effects id] (dissoc effect :priority))
                        (assoc-in [:registry :cues id] {:id id :effect-id id :priority priority :version 1})))
                  (cond-> (control/new-show {:show-id "pixel-modifiers" :rig {:fixtures fixtures}
                                             :transport {:beat 0 :bpm 120 :playing? true}})
                    hdr? (assoc-in [:settings :hdr] {:enabled? true}))
                  (vals effects))
          cues))

(def ^:private typed-key :afterglow.render.typed-layers/typed)

(def ^:private fallback-key :afterglow.render.typed-layers/fallback)

(defn- typed-path?
  "Whether the paired Afterglow composes colour layers from typed columns."
  []
  (boolean
   (when (or (find-ns 'afterglow.render.typed-layers)
             (io/resource "afterglow/render/typed_layers.clj")
             (io/resource "afterglow/render/typed_layers__init.class"))
     (or (requiring-resolve 'afterglow.render.typed-layers/compose-group)
         (throw (ex-info "Afterglow's typed layer namespace is missing compose-group" {}))))))

;; As tolglow.bench-movers/allocation-reader, which needs the benchmark profile.
(defn- allocation-reader
  "Aggregate allocated bytes of this thread and the show's effect workers."
  []
  (let [bean (ManagementFactory/getThreadMXBean)
        ids (filterv (fn [id] (let [info (.getThreadInfo bean id)]
                               (and info (or (= id (.getId (Thread/currentThread)))
                                             (str/starts-with? (.getThreadName info) "afterglow-runtime-")))))
                     (.getAllThreadIds bean))]
    (when (and (instance? com.sun.management.ThreadMXBean bean)
               (.isThreadAllocatedMemoryEnabled ^com.sun.management.ThreadMXBean bean))
      #(reduce + (map (fn [id] (max 0 (.getThreadAllocatedBytes ^com.sun.management.ThreadMXBean bean id))) ids)))))

(defn- measure-frame [runtime {:keys [cues]} expected-universes i allocated]
  (let [sink (:sink runtime)
        _ (vreset! (:latest sink) nil)
        bytes-before (when allocated (allocated))
        start (System/nanoTime)
        _ (show/tick! runtime (* 25.0 (inc i)))
        elapsed (/ (- (System/nanoTime) start) 1e6)
        bytes (when allocated (- (allocated) bytes-before))
        {:keys [model output status]} @(:state runtime)
        instances (vals (:instances model))]
    (when (or (:error status) (:output-error status) (not= (inc i) (:frame-number model))
              (not= (frequencies cues) (frequencies (map :cue-id instances)))
              (some :fault instances))
      (throw (ex-info "Pixel modifier benchmark frame failed"
                      {:frame i :cues cues :status status :faults (keep :fault instances)})))
    {:ms elapsed :bytes bytes :packets (captured-packets! sink (inc i) expected-universes)
     ;; How Afterglow composed the frame's native layers, from its metadata.
     :composition (let [m (meta output)]
                    (cond (typed-key m) :typed (fallback-key m) (fallback-key m) :else :general))}))

(defn- modifier-case? [lane] (> (count (:cues (cases lane))) 1))

(defn- general-lane [id] (keyword (str (name id) "-general")))

(defn- lanes [general?]
  (into (vec (keys cases))
        (when general? (map general-lane (filter modifier-case? (keys cases))))))

(defn- case-of [lane] (keyword (str/replace (name lane) #"-general$" "")))

(defn- baseline [lane] (baselines (case-of lane) :wash))

(defn- sample [runtimes lane-order typed? {:keys [rgb-slots white-universe universes]} i allocated]
  (let [order (take (count lane-order) (drop (mod i (count lane-order)) (cycle lane-order)))
        frames (into {} (map (fn [lane] [lane (measure-frame (runtimes lane) (cases (case-of lane)) universes i allocated)])) order)]
    (doseq [lane lane-order
            :let [case-id (case-of lane)
                  general? (not= lane case-id)
                  {:keys [packets composition]} (frames lane)
                  context {:frame i :lane lane :composition composition}]]
      (when-not (= white-byte (dmx-byte packets white-universe 1))
        (throw (ex-info "The white-only fixture lost its wash level" context)))
      (when (modifier-case? case-id)
        (when-not (rgb-changed? rgb-slots packets (get-in frames [(baseline lane) :packets]))
          (throw (ex-info "A modifier left the wash RGB unchanged" context)))
        (when (= :guard-sparkle case-id)
          (let [guard (if general? (general-lane :color-guard) :color-guard)]
            (when-not (rgb-changed? rgb-slots packets (get-in frames [guard :packets]))
              (throw (ex-info "The sparkle left the guarded RGB unchanged" context)))))
        (when (and general? (not (packets-equal? packets (get-in frames [case-id :packets]))))
          (throw (ex-info "The typed and general native layer paths produced different DMX" context)))
        (let [expected (if (and typed? (not general?)) :typed :general)]
          (when-not (= expected composition)
            (throw (ex-info "A modifier lane rendered through the wrong composition path" (assoc context :expected expected)))))))
    (update-vals frames #(dissoc % :packets))))

(defn- summarize [rows]
  (cond-> {:ms (bench/distribution (map :ms rows))
           :over-25-ms (count (filter #(> (:ms %) 25.0) rows))
           :composition (frequencies (map :composition rows))}
    (:bytes (first rows)) (assoc :bytes (bench/distribution (map :bytes rows)))))

(defn profile
  "Interleave every case for `warmup` then `samples` frames. With `general?`
  each modifier case also runs on the general native layer path."
  ([warmup samples] (profile warmup samples 2048 true))
  ([warmup samples n general?]
   (when-not (and (pos-int? warmup) (pos-int? samples))
     (throw (ex-info "Warmup and sample counts must be positive integers" {:warmup warmup :samples samples})))
   (let [rgb (pixels n)
         white-universe (inc (:universe (peek rgb)))
         fixtures (conj rgb {:id "white" :universe white-universe :address 1
                             :position [0.0 1.0 0.0] :channels {:white 1}})
         coverage {:rgb-slots (update-vals (frequencies (map :universe rgb)) #(* 3 %))
                   :white-universe white-universe :universes (into #{} (map :universe) fixtures)}
         effects (definitions (mapv :id fixtures))
         lane-order (lanes general?)
         typed? (typed-path?)
         runtimes (volatile! {})]
     (try
       (doseq [lane lane-order]
         (let [spec (cases (case-of lane))
               cues (:cues spec)
               runtime (show/create-runtime (cond-> {:model (make-show fixtures effects spec) :workers 2 :batch? true
                                                     :sink (capture-sink)}
                                              (not= lane (case-of lane)) (assoc :typed-layers? false)))]
           (vswap! runtimes assoc lane runtime)
           (run! (:compile runtime) (map #(dissoc (effects %) :priority) cues))))
       (dotimes [i warmup] (sample @runtimes lane-order typed? coverage i nil))
       (let [allocated (allocation-reader)
             rows (mapv #(sample @runtimes lane-order typed? coverage (+ warmup %) allocated) (range samples))
             results (into {} (map (fn [lane] [lane (summarize (map lane rows))])) lane-order)]
         {:typed-path? typed?
          :capture {:universes (:universes coverage) :white-universe white-universe
                    :white-dmx white-byte :verified-ticks-per-lane (+ warmup samples)}
          :results results
          :added-median-ms (into {} (map (fn [lane] [lane (- (get-in results [lane :ms :p50])
                                                             (get-in results [(baseline lane) :ms :p50]))]))
                                 (filter (comp modifier-case? case-of) lane-order))})
       (finally (run! show/stop! (vals @runtimes)))))))

(defn- load-average []
  (let [bean (ManagementFactory/getOperatingSystemMXBean)]
    (.getSystemLoadAverage bean)))

(defn -main [& args]
  (let [[warmup samples n] (case (count args)
                            0 [100 300 2048]
                            2 (conj (mapv parse-long args) 2048)
                            3 (mapv parse-long args)
                            (throw (ex-info "Use optional warmup and sample counts, then an optional pixel count" {:args args})))]
    (try
      (let [load-before (load-average)
            result (profile warmup samples n true)]
        (prn (merge {:tolglow (bench/revision ".")
                     :afterglow (bench/revision (or (System/getenv "AFTERGLOW_ROOT") "../afterglow"))
                     :java (System/getProperty "java.version") :vm (System/getProperty "java.vm.name")
                     :cpu (bench/cpu-model) :os (str (System/getProperty "os.name") " " (System/getProperty "os.version"))
                     :processors (.availableProcessors (Runtime/getRuntime)) :max-heap (.maxMemory (Runtime/getRuntime))
                     :load-average {:before load-before :after (load-average)}
                     :pixels n :workers 2 :warmup warmup :samples samples}
                    result)))
      (finally (shutdown-agents)))))
