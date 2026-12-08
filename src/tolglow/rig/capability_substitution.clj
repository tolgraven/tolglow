(ns tolglow.rig.capability-substitution
  "Build and audition portable effect/cue candidates for matched fixture heads."
  (:require [afterglow.render.frame :as render]
            [afterglow.render.optics :as optics]
            [afterglow.render.photometry :as photometry]
            [clojure.set :as set]
            [clojure.walk :as walk]
            [tolglow.automation.prediction :as prediction]
            [tolglow.autopilot :as autopilot]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.capability :as capability]
            [tolglow.effects :as fx]
            [tolglow.fixtures.shutter :as shutter]
            [tolglow.lighting-budget :as budget]
            [tolglow.registry :as registry]
            [tolglow.rig.capability-rules :as rules]
            [tolglow.rig.pixel-layout :as pixel-layout]
            [tolglow.rig.reflections :as reflections]
            [tolglow.rig.surfaces :as surfaces]
            [tolglow.spatial.targets :as selection]))

(def table
  "Ordered candidate IDs by attribute. New transforms are added as data here
  and implemented against the same validation, admission and audition path."
  rules/table)

(defn- result-base [attribute target-id]
  {:schema (:schema table) :attribute attribute :target-id target-id
   :candidates [] :default nil})

(defn- candidate-results [base tried]
  (let [offered (filterv (complement :reason) tried)]
    (assoc base :candidates offered :default (:id (first offered))
           :rejected (filterv :reason tried))))

(defn- candidate-error [base error]
  (let [{:keys [code errors path]} (ex-data error)]
    (merge base {:message (ex-message error)}
           (if (= :invalid-capability-rules code)
             {:reason code :path path}
             {:reason :invalid-effect :errors errors}))))

(defn- measured-range [fixture]
  (when (and (map? (:channels fixture)) (capability/capable? fixture :zoom)
             (empty? (photometry/errors (select-keys fixture [:zoom-range-deg]))))
    (:zoom-range-deg fixture)))

(defn- unit-level [level]
  (min 1.0 (max 0.0 level)))

(defn- zoom-replacement [target requested-deg]
  (let [[start end] (map double (:zoom-range-deg target))
        low (min start end)
        high (max start end)
        deg (max low (min high requested-deg))
        zoom (if (== start end) 0.0 (unit-level (/ (- deg start) (- end start))))]
    {:value {:op :const :value zoom}
     :report {:requested-deg requested-deg :target-deg deg
              :saturated? (not (== deg requested-deg))}}))

(defn- footprint-replacement [target source-deg [source-throw target-throw :as throws]]
  (let [source-slope (Math/tan (Math/toRadians (/ source-deg 2.0)))
        scale (double (max source-throw target-throw))
        rise (* (/ source-throw scale) source-slope)
        run (/ target-throw scale)
        target-deg (Math/toDegrees (* 2.0 (Math/atan2 rise run)))]
    (update (zoom-replacement target target-deg) :report assoc
            :source-deg source-deg :normalized-throws throws)))

(defn- valid-throws? [throws]
  (and (vector? throws) (= 2 (count throws))
       (every? #(and (registry/finite-number? %) (pos? (double %))) throws)))

(defn- addressed? [target-id {:keys [targets]}]
  (or (nil? targets) (some #{target-id} targets)))

(defn- constant-output? [{:keys [evaluate inputs frame-only? evaluate-opacity premultiplied?]}]
  ;; A mixed write is not a constant look to replace at full strength (#1520).
  (and evaluate (empty? inputs) (not frame-only?) (nil? evaluate-opacity) (not premultiplied?)))

(defn- footprint-problem [effect outputs target-id throws]
  (let [aim (last (filter #(and (= :aim (:attribute %)) (addressed? target-id %)) outputs))]
    (cond
      (not (valid-throws? throws)) :invalid-footprint-geometry
      (some #(= :aim (:attribute %)) (get-in effect [:layer :transforms]))
      :footprint-layered-aim
      (not (constant-output? aim)) :footprint-needs-constant-aim)))

(defn- fixed-writes [outputs target-id]
  (into []
        (keep-indexed (fn [index {:keys [attribute evaluate blend] :as output}]
                        (when (and (= :zoom attribute) (addressed? target-id output))
                          (let [level (when (and (= :replace blend) (constant-output? output))
                                        (evaluate {}))]
                            {:index index
                             :level (when (and (registry/finite-number? level) (<= 0 level 1))
                                      (double level))}))))
        outputs))

(defn- rewrite [candidate effect target writes throws]
  (let [replacements (into {}
                           (map (fn [{:keys [index requested-deg]}]
                                  [index (case candidate
                                           :preserve-degrees (zoom-replacement target requested-deg)
                                           :preserve-footprint (footprint-replacement target requested-deg throws)
                                           :fixed-beam {:report {:requested-deg requested-deg
                                                                 :target-deg (:beam-angle target)
                                                                 :dropped? true}})]))
                           writes)
        outputs (into []
                      (keep-indexed (fn [index output]
                                      (when (addressed? (:id target) output)
                                        (if-let [{:keys [value]} (get replacements index)]
                                          (when (some? value) (assoc output :value value))
                                          output))))
                      (registry/output-entries (:outputs effect)))]
    {:id candidate :effect (assoc effect :outputs outputs :targets [(:id target)])
     :report (mapv (fn [{:keys [index]}] (assoc (:report (get replacements index)) :output-index index))
                   writes)}))

(defn- predict-frame
  ([model patch budget-context cue effect]
   (predict-frame model patch budget-context cue effect nil))
  ([model patch budget-context cue effect options]
   (let [isolated (cond-> (assoc model :instances {} :assignments [])
                    cue (assoc-in [:registry :effects (:id effect)] effect)
                    cue (assoc-in [:registry :versions [:effects (:id effect) (:version effect)]] effect)
                    cue (assoc-in [:registry :cues (:id cue)] cue))
         launches (if cue [(select-keys cue [:id :effect-id])] [])
         frame (prediction/frame isolated patch launches (:time-ms model 0.0)
                                 (:standby-block budget-context) options)]
     (cond
       (::prediction/failed? frame) {:reason :prediction-failed}
       budget-context (budget/apply-frame budget-context frame)
       :else frame))))

(defn- fixture-look [frame target]
  (let [row (get-in frame [:values (:id target)])
        look (select-keys row [:color :emitted-color :intensity :aim :aim-reachable? :zoom :channels])
        angle (if (measured-range target) (:beam-angle (optics/fixture-beam target row))
                  (:beam-angle target))]
    (cond-> look (some? angle) (assoc :beam-angle-deg angle))))

(defn- predict [model patch budget-context target cue effect]
  (let [frame (predict-frame model patch budget-context cue effect)]
    (if (:reason frame) frame {:predicted-look (fixture-look frame target)})))

(defn- zoom-mismatch [proposal look]
  (let [{:keys [dropped? target-deg]} (peek (:report proposal))
        predicted-deg (:beam-angle-deg look)]
    (when (and (not dropped?)
               (or (not (contains? look :zoom)) (not (number? predicted-deg))
                   (> (abs (- predicted-deg target-deg)) 1.0e-9)))
      {:reason :zoom-prediction-mismatch :target-deg target-deg :predicted-deg predicted-deg})))

(defn- audition [model patch budget-context target cue {:keys [id effect] :as proposal}]
  (let [errors (compiler/definition-errors :effects effect {:publication? true})]
    (if (seq errors)
      {:reason :invalid-candidate :errors errors}
      (try
        (let [{:keys [reason predicted-look] :as result} (predict model patch budget-context target cue effect)
              {:keys [aim aim-reachable?]} predicted-look
              report (:report proposal)
              outcome (cond
                        reason result
                        (and (= :preserve-footprint id) (not (true? aim-reachable?)))
                        {:reason :footprint-aim-unreachable}
                        :else (or (when (#{:preserve-degrees :preserve-footprint} id)
                                    (zoom-mismatch proposal predicted-look))
                                  (merge proposal result {:cue cue})))]
          (cond-> outcome
            (and (#{:preserve-degrees :preserve-footprint :fixed-beam} id) aim (false? aim-reachable?))
            (assoc :report (update report (dec (count report)) assoc :aim-report
                                   {:fixture-id (:id target) :aim-point aim :aim-reachable? false}))))
        (catch clojure.lang.ExceptionInfo error
          (if-let [ack (:ack (ex-data error))]
            {:reason :launch-rejected :ack ack}
            {:reason :prediction-failed :message (ex-message error)}))))))

(defn- output-bound? [effect]
  (let [bindings (:blocks effect)]
    (and (map? bindings)
         (some #(and (vector? %) (= :outputs (first %))) (keys bindings)))))

(defn- layer-uses? [attributes effect]
  (some #(and (map? %) (contains? attributes (:attribute %)))
        (tree-seq coll? seq (get-in effect [:layer :transforms]))))

(defn- cue-definition-problem [effect cue]
  (let [errors (compiler/definition-errors :cues cue {:publication? true})]
    (cond
      (seq errors) {:reason :invalid-cue :errors errors}
      (or (not= (:id effect) (:effect-id cue))
          (and (:effect-version cue) (not= (:version effect) (:effect-version cue))))
      {:reason :cue-effect-mismatch})))

(defn- scope-problem [target-id effect cue]
  (or (cue-definition-problem effect cue)
      (when-not (addressed? target-id effect) {:reason :target-outside-effect})))

(defn zoom-candidates
  "Audition static normalized zoom writes on one already matched target head.
  Supply the target model (e.g. (:model (show/export-show runtime))) and
  {:source-head source-fixture :target-id head-id :effect definition :cue cue}.
  Optionally supply :normalized-throws [source target] for known aim points.
  The footprint alternative preserves cone width in those room units when
  the translated output has a constant, reachable aim. Effect targets must use
  target IDs. Effects with direct output block bindings, reactive inputs or
  layer transforms that read or write zoom are outside this slice. Each
  returned effect and cue is scoped to the matched head for standalone
  audition, retaining the supplied IDs and
  revisions. Only admitted candidates with a hypothetical look are offered.
  An unreachable aim in the sampled frame adds :aim-report to the last zoom
  report row, with the matched fixture ID, requested point and reachability.
  Read it with (-> candidate :report peek :aim-report).
  Lookup, publication and physical output remain the caller's responsibility."
  [model {:keys [source-head target-id effect cue normalized-throws]}]
  (let [patch (render/compile-patch (get-in model [:rig :fixtures]))
        target (get-in patch [:by-id target-id])
        base (result-base :zoom target-id)
        fail #(assoc base :reason %)
        source-range (measured-range source-head)
        scope-error (scope-problem target-id effect cue)]
    (cond
      (nil? target) (fail :unknown-target)
      (nil? source-range) (fail :source-zoom-range-unavailable)
      scope-error (merge base scope-error)
      ;; A binding can replace the authored zoom or address another row after a drop.
      (output-bound? effect) (fail :output-block-bindings)
      (:reactive effect) (fail :reactive-effect)
      (layer-uses? #{:zoom} effect) (fail :layer-uses-zoom)
      :else
      (try
        (let [{:keys [outputs]} (compiler/compile-plan effect)
              writes (fixed-writes outputs target-id)
              target-zoom? (capability/capable? target :zoom)]
          (cond
            (empty? writes) (fail :no-zoom-write)
            (some #(nil? (:level %)) writes) (fail :unsupported-zoom-write)
            (and target-zoom? (not (measured-range target))) (fail :target-zoom-range-unavailable)
            :else
            (let [writes (mapv #(assoc % :requested-deg (:beam-angle (optics/fixture-beam source-head {:zoom (:level %)}))) writes)
                  cue (assoc cue :selector {:fixture-ids [target-id]})
                  budget-context (budget/planning-context model patch)
                  candidates (into []
                                   (comp (filter #(case %
                                                    :preserve-degrees target-zoom?
                                                    :preserve-footprint (and target-zoom? (some? normalized-throws))
                                                    :fixed-beam (not target-zoom?)))
                                         (map (fn [id]
                                                (let [problem (when (= :preserve-footprint id)
                                                                (footprint-problem effect outputs target-id normalized-throws))]
                                                  (if problem
                                                    {:id id :reason problem}
                                                    (assoc (audition model patch budget-context target cue
                                                                     (rewrite id effect target writes normalized-throws))
                                                           :id id))))))
                                   (rules/candidate-order model :zoom source-head target))]
              (candidate-results base candidates))))
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error))))))

(def ^:private rgb [:red :green :blue])

(def ^:private color-fields (into #{:color :white} rgb))

(def ^:private white-to-rgb-ratio
  ;; Match the photopic response of one unit of white with equal drive on each
  ;; RGB emitter under the same per-emitter optical power reference.
  (/ (first (:white photometry/emitter-spectrum))
     (transduce (map #(first (get photometry/emitter-spectrum %))) + rgb)))

(defn- normalized-level? [level]
  (and (registry/finite-number? level) (<= 0.0 level 1.0)))

(defn- static-replacement [{:keys [attribute blend evaluate] :as output}]
  (when (and (= :replace blend) (constant-output? output))
    (let [value (evaluate {})]
      (when (if (= :color attribute)
              (and (vector? value) (= 3 (count value)) (every? normalized-level? value))
              (normalized-level? value))
        value))))

(defn- add-emitter [attribute field amount]
  {:attribute attribute :value {:op :saturating-add :args [field amount]}})

(defn- white-additions [amount]
  (into [(add-emitter :color {:op :field :attribute :color :default [0.0 0.0 0.0]} amount)]
        (map (fn [attribute]
               (assoc (add-emitter attribute {:op :field :attribute attribute} amount) :when-present? true)))
        rgb))

(defn- rgb-proposal [id effect target-id outputs levels]
  (let [base-rgb (or (:color levels) (mapv #(get levels % 0.0) rgb))
        addition (* white-to-rgb-ratio (:white levels))
        requested (mapv #(+ addition %) base-rgb)
        target-rgb (mapv unit-level requested)
        outputs (filterv #(not= :white (:attribute %)) outputs)
        authored-layer (get-in effect [:layer :transforms] [])
        transforms (cond
                     (pos? addition) (into authored-layer (white-additions addition))
                     (and (empty? outputs) (empty? authored-layer))
                     [{:attribute :color :when-present? true :value {:op :field :attribute :color}}]
                     :else authored-layer)]
    {:id id
     :effect (cond-> (assoc effect :targets [target-id] :outputs outputs)
               (seq transforms) (assoc-in [:layer :transforms] transforms))
     :report [{:white-level (:white levels) :rgb-drive-per-white white-to-rgb-ratio
               :base-rgb base-rgb :requested-rgb requested :target-rgb target-rgb
               :clipped-channels (into [] (keep (fn [[attribute level]] (when (> level 1.0) attribute)))
                                       (map vector rgb requested))}]}))

(defn- white-proposals [model source target effect outputs]
  (cond
    (or (not (map? (:channels source))) (not (capability/capable? source :white)))
    {:reason :source-white-unavailable}
    (capability/capable? target :white) {:reason :target-has-white}
    (output-bound? effect) {:reason :output-block-bindings}
    (= :previous (get-in effect [:layer :targets])) {:reason :inherited-layer-targets}
    (layer-uses? color-fields effect) {:reason :layer-uses-color}
    (some color-fields (get-in effect [:envelope :attributes])) {:reason :color-envelope}
    :else
    (let [compiled (compiler/compile-plan effect)
          affected (filterv #(and (addressed? (:id target) %) (color-fields (:attribute %))) (:outputs compiled))
          levels (into {} (map (juxt :attribute static-replacement)) affected)]
      (cond
        (not (contains? levels :white)) {:reason :no-white-write}
        (:shader compiled) {:reason :shader-effect}
        (or (not= (count affected) (count levels)) (some nil? (vals levels)))
        {:reason :unsupported-color-write}
        (and (contains? levels :color) (some levels rgb)) {:reason :mixed-color-writes}
        :else {:proposals (mapv #(rgb-proposal % effect (:id target) outputs levels)
                                (rules/candidate-order model :white source target))}))))

(defn- color-proposals [effect target-id outputs]
  (if (some #(= :color (:attribute %)) outputs)
    {:proposals [{:id :unchanged-color :effect (assoc effect :targets [target-id]) :report []}]}
    {:reason :no-color-write}))

(defn- emitter-candidates [model {:keys [attribute source-head target-id effect cue]}]
  (let [base (result-base attribute target-id)
        patch (render/compile-patch (get-in model [:rig :fixtures]))
        target (get-in patch [:by-id target-id])
        scope-error (scope-problem target-id effect cue)]
    (cond
      (nil? target) (assoc base :reason :unknown-target)
      scope-error (merge base scope-error)
      (not (capability/capable? target :color)) (assoc base :reason :target-rgb-unavailable)
      (:reactive effect) (assoc base :reason :reactive-effect)
      :else
      (try
        (let [outputs (filterv (partial addressed? target-id) (registry/output-entries (:outputs effect)))
              {:keys [reason proposals]} (if (= :white attribute)
                                           (white-proposals model source-head target effect outputs)
                                           (color-proposals effect target-id outputs))]
          (if reason
            (assoc base :reason reason)
            (let [cue (assoc cue :selector {:fixture-ids [target-id]})
                  budget-context (budget/planning-context model patch)]
              (candidate-results base
                                 (mapv (fn [proposal]
                                         (assoc (audition model patch budget-context target cue proposal)
                                                :id (:id proposal)))
                                       proposals)))))
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error))))))

(defn linear-aim-sweep
  "Author world-space motion along X at fixed Y and Z. The motion starts at
  cue launch and holds its endpoint after the given elapsed beats."
  [start-x end-x y z beats]
  (when-not (and (registry/finite-number? beats) (pos? beats))
    (throw (ex-info "Sweep duration must be positive, finite beats" {:beats beats})))
  (fx/aim (fx/xyz (fx/mix start-x end-x (fx/clamp (fx/divide {:op :beat :clock :elapsed} beats))) y z)))

(defn- linear-sweep [value]
  (let [[x y z] (:args value)
        [start end phase] (:args x)
        [ratio] (:args phase)
        [_ duration] (:args ratio)
        [a b y z beats :as values] (mapv :value [start end y z duration])]
    (when (and (every? registry/finite-number? values) (not= a b) (pos? beats)
               (= value (:value (apply linear-aim-sweep values))))
      {:x x :start [a y z] :end [b y z]})))

(defn- full-pan? [fixture]
  ;; A full signed circle avoids undetected gaps between sampled yaw wraps.
  (let [calibration (get-in fixture [:calibration :pan])]
    (cond
      (nil? calibration) true
      (map? calibration) (let [{lo :min-deg hi :max-deg} calibration]
                           (and (every? registry/finite-number? [lo hi]) (<= lo -180 180 hi)))
      (vector? calibration) (let [[center width] calibration]
                              (and (every? registry/finite-number? [center width])
                                   (not (zero? width))
                                   (<= 0 (- center (abs width)) (+ center (abs width)) 255))))))

(defn- reachability-problem [source {:keys [start end]}]
  (let [[rx yaw rz :as rotation] (:rotation-deg source [0 0 0])
        [origin-x] (:position source)
        [a y z] start
        [b] end]
    (if-not (and (surfaces/xyz? rotation) (surfaces/xyz? (:position source))
                 (zero? rx) (zero? rz) (zero? (mod yaw 180)) (full-pan? source))
      {:reason :unsupported-sweep-calibration}
      ;; For this mount and path, elevation is monotonic on either side of
      ;; the closest point. Testing its extremum also catches a pass at the lens.
      (let [points (cond-> [start end] (< (min a b) origin-x (max a b)) (conj [origin-x y z]))]
        (when-let [point (first (remove #(render/aim-reachable? source %) points))]
          {:reason :source-aim-unreachable :aim-point point})))))

(defn- wash-spots [model targets receiver-id {:keys [start end]}]
  (let [rig (:rig model)
        width (get-in rig [:room :width])
        receivers (surfaces/receivers rig)
        receiver (some #(when (= receiver-id (:id %)) %) receivers)]
    (when (and (registry/finite-number? width) (pos? width) receiver
               (every? (fn [{:keys [beam-angle channels]}]
                         (and (registry/finite-number? beam-angle) (< 0 beam-angle 180)
                              (not (contains? channels :zoom))))
                       targets)
               (every? (partial surfaces/on-surface? receiver) [start end]))
      (let [spots (mapv #(reflections/footprint % {} receivers) targets)]
        (when (every? (fn [{:keys [center major-radius-m minor-radius-m surface-id]}]
                        (and (= receiver-id surface-id) center (pos? major-radius-m)
                             (every? #(< (abs %) 1.0e-6)
                                     [(- major-radius-m minor-radius-m)
                                      (- (nth center 1) (nth start 1))
                                      (- (nth center 2) (nth start 2))])))
                      spots)
          (mapv (fn [{:keys [center major-radius-m]}]
                  {:center-x (/ (first center) width) :radius (/ major-radius-m width) :width width})
                spots))))))

(defn- travel-dimmer [dimmer path-x {:keys [center-x radius width]}]
  (let [offset (fx/divide (fx/subtract (fx/divide path-x width) center-x) radius)]
    (fx/multiply dimmer (fx/clamp (fx/subtract 1 (fx/multiply offset offset))))))

(defn- colour-plan [effect targets path-x gradient-key]
  (if-not (= :gradient (get-in effect [:params gradient-key :type]))
    {:reason :motion-needs-travel-gradient}
    (let [xs (mapv (comp first :position) targets)
          span (when (every? registry/finite-number? xs) (- (apply max xs) (apply min xs)))]
      (if-not (and (registry/finite-number? span) (pos? span))
        {:reason :motion-needs-colour-span}
        {:outputs (mapv (fn [target x]
                          (let [u (fx/add 0.5 (fx/divide (fx/subtract x path-x) span))]
                            (fx/color (fx/gradient gradient-key u) {:targets [(:id target)]})))
                        targets xs)}))))

(defn- motion-proposal [id effect cue target-ids authored sweep spots colour-outputs]
  (if (= id :drop)
    {:id id :operation :omit-cue}
    (let [dimmer (dissoc (:dimmer authored) :targets)
          colour (dissoc (:color authored) :targets)
          outputs (case id
                    :travel-to-level
                    (into [colour] (map (fn [target-id spot]
                                          (fx/intensity (travel-dimmer (:value dimmer) (:x sweep) spot)
                                                        {:targets [target-id]}))
                                        target-ids spots))
                    :travel-to-colour (conj colour-outputs dimmer)
                    :static [colour dimmer])]
      {:id id
       :effect (fx/effect (:id effect)
                          (-> effect (dissoc :capabilities :categories :outputs)
                              (assoc :targets target-ids :outputs outputs)))
       :cue (assoc cue :selector {:fixture-ids target-ids})})))

(defn- standalone-hdr-options [patch model sample-clock]
  (let [model (autopilot/start-hdr-clock model (:time-ms model))
        sample (assoc model :time-ms (:time-ms sample-clock) :transport sample-clock)]
    (autopilot/render-options sample nil false nil (autopilot/standalone-scope nil model patch))))

(defn- audition-group [model patch budget-context targets {:keys [id effect cue] :as proposal}]
  (if-let [errors (seq (when effect (compiler/definition-errors :effects effect {:publication? true})))]
    {:reason :invalid-candidate :errors (vec errors)}
    (try
      (let [options (when (and (= :dimmer-pulse id) (get-in model [:settings :hdr :enabled?]))
                      {:hdr-options-fn (partial standalone-hdr-options patch)})
            frame (predict-frame model patch budget-context cue effect options)]
        (if (:reason frame)
          frame
          (assoc proposal :predicted-look (into {} (map (juxt :id #(fixture-look frame %))) targets))))
      (catch clojure.lang.ExceptionInfo error
        (if-let [ack (:ack (ex-data error))]
          {:reason :launch-rejected :ack ack}
          {:reason :prediction-failed :message (ex-message error)})))))

(defn- motion-targets? [targets]
  (and (every? some? targets)
       (apply = (map :fixture-type-id targets))
       (every? #(and (map? (:channels %)) (capability/capable? % :color)
                     (not-any? (partial contains? (:channels %)) [:pan :tilt]))
               targets)))

(defn- motion-candidates
  [model {:keys [source-head target-ids receiver-id travel-gradient effect cue]}]
  (let [base (assoc (dissoc (result-base :aim nil) :target-id) :target-ids target-ids)
        fail #(assoc base :reason %)]
    (cond
      (not (and (vector? target-ids) (<= 1 (count target-ids) 32)
                (= (count target-ids) (count (distinct target-ids)))))
      (fail :invalid-motion-targets)
      (not (and (map? (:channels source-head)) (capability/capable? source-head :aim))) (fail :source-has-no-aim)
      (or (:reactive effect) (:layer effect) (seq (:blocks effect))) (fail :unsupported-motion-effect)
      :else
      (try
        (let [patch (render/compile-patch (get-in model [:rig :fixtures]))
              targets (mapv (:by-id patch) target-ids)
              source-id (:id source-head)
              entries (registry/output-entries (:outputs effect))
              authored (into {} (map (juxt :attribute identity)) entries)
              scope-error (scope-problem source-id effect cue)]
          (cond
            scope-error (merge base scope-error)
            (not (contains? #{nil {:fixture-ids [source-id]}} (:selector cue)))
            (fail :unsupported-motion-selector)
            (not (motion-targets? targets)) (fail :incompatible-motion-targets)
            (or (not= #{:aim :color :dimmer} (set (keys authored))) (not= 3 (count entries))
                (not-every? #(and (= :replace (:blend % :replace))
                                  (contains? #{nil [source-id]} (:targets %)))
                            (conj (vec entries) (assoc effect :blend :replace))))
            (fail :unsupported-motion-outputs)
            (and (nil? (:targets effect)) (nil? (:selector cue)) (some #(nil? (:targets %)) entries))
            (fail :motion-needs-single-source)
            :else
            (let [plan (compiler/compile-plan effect)
                  lights (remove #(= :aim (:attribute %)) (:outputs plan))
                  sweep (linear-sweep (:value (:aim authored)))]
              (cond
                (nil? sweep) (fail :unsupported-aim-path)
                (not-every? constant-output? lights) (fail :motion-needs-constant-look)
                :else
                (let [physical-dimmers? (every? #(contains? (:channels %) :dimmer) targets)
                      spots (when physical-dimmers? (wash-spots model targets receiver-id sweep))
                      colour (colour-plan effect targets (:x sweep) travel-gradient)
                      reachability (delay (reachability-problem source-head sweep))
                      budget-context (budget/planning-context model patch)]
                  (candidate-results
                   base
                   (mapv (fn [id]
                           (let [problem (case id
                                           :travel-to-level (cond
                                                              (not physical-dimmers?) {:reason :motion-needs-physical-dimmers}
                                                              (nil? spots) {:reason :motion-needs-receiver-spots}
                                                              :else @reachability)
                                           :travel-to-colour (if-let [reason (:reason colour)] {:reason reason}
                                                                    @reachability)
                                           nil)]
                             (assoc (or problem
                                        (audition-group model patch budget-context targets
                                                        (motion-proposal id effect cue target-ids authored sweep spots
                                                                         (:outputs colour))))
                                    :id id)))
                         (rules/candidate-order model :aim source-head (first targets)))))))))
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error))))))

(defn- rgb-head? [fixture]
  (and (:id fixture) (map? (:channels fixture)) (capability/capable? fixture :color)))

(defn- block-mapping? [source-heads layouts]
  (let [ids (mapv :id source-heads)]
    (and (map? layouts) (seq ids)
         (= (count ids) (count layouts) (count (set ids)) (count (set (vals layouts))))
         (= (set ids) (set (keys layouts)))
         (every? #(and (rgb-head? %) (nil? (:pixel-layout-id %))) source-heads))))

(defn- layout-pixels [rig layout-ids]
  (let [specs (group-by :id (:pixel-layouts rig))
        fixtures (group-by :pixel-layout-id (:fixtures rig))]
    (into {} (keep (fn [id]
                     (let [[spec :as layouts] (get specs id)
                           pixels (get fixtures id)
                           expected-count (when (= 1 (count layouts)) (pixel-layout/pixel-count spec))]
                       (when (and expected-count (= expected-count (count pixels))
                                  (= (set (range expected-count)) (set (map :pixel-index pixels)))
                                  (= expected-count (count (set (map :id pixels))))
                                  (every? rgb-head? pixels))
                         [id (vec (sort-by :pixel-index pixels))]))))
          layout-ids)))

(defn- pixel-blocks [rig source-ids layouts]
  (let [pixels (layout-pixels rig (vals layouts))]
    (mapv (fn [id]
            (let [layout (get layouts id)]
              (when-let [heads (get pixels layout)]
                {:source-id id :target-layout-id layout :target-ids (mapv :id heads)})))
          source-ids)))

(defn- density-outputs? [source-ids entries]
  (and (seq entries)
       (every? (fn [{:keys [attribute targets]}]
                 (and (#{:color :dimmer} attribute) (vector? targets) (seq targets)
                      (every? source-ids targets)))
               entries)))

(defn- fixture-independent? [effect]
  (let [{:keys [outputs block-plan shader]} (compiler/compile-plan effect)]
    (and (nil? block-plan) (nil? shader)
         (not-any? :video outputs)
         (not-any? #{:position :surface-uv}
                   (map first (mapcat :inputs outputs))))))

(defn- density-proposal [model patch budget-context id effect cue entries target-ids by-source report]
  (let [outputs (into [] (keep (fn [output]
                                 (let [targets (into [] (mapcat by-source) (distinct (:targets output)))]
                                   (when (seq targets) (assoc output :targets targets))))) entries)
        proposal {:id id :report report
                  :effect (assoc effect :targets target-ids :outputs outputs)
                  :cue (assoc cue :selector {:fixture-ids target-ids})}]
    (assoc (audition-group model patch budget-context (mapv (:by-id patch) target-ids) proposal) :id id)))

(defn- audition-density [model base id effect cue entries target-ids by-source report]
  (let [patch (render/compile-patch (get-in model [:rig :fixtures]))]
    (candidate-results
     (assoc base :target-ids target-ids)
     [(density-proposal model patch (budget/planning-context model patch)
                        id effect cue entries target-ids by-source report)])))

(defn- block-assignment-plan
  [model base {:keys [source-heads target-layouts effect cue]}]
  (let [fail #(assoc base :reason %)]
    (cond
      (not (and (vector? source-heads) (block-mapping? source-heads target-layouts)))
      (fail :invalid-block-mapping)
      (some #(get effect %) [:reactive :layer :modulation :scene-owner])
      (fail :unsupported-block-effect)
      :else
      (try
        (let [ids (mapv :id source-heads)
              id-set (set ids)
              entries (registry/output-entries (:outputs effect))
              selector (:selector cue)
              scope-error (scope-problem (first ids) effect cue)]
          (cond
            scope-error (merge base scope-error)
            (or (and (:targets effect) (not= id-set (set (:targets effect))))
                (and selector (or (not= #{:fixture-ids} (set (keys selector)))
                                  (not= id-set (set (:fixture-ids selector))))))
            (fail :unsupported-block-scope)
            (not (density-outputs? id-set entries)) (fail :blocks-need-explicit-rgb-outputs)
            (not (fixture-independent? effect)) (fail :blocks-need-fixture-independent-outputs)
            :else
            (let [rig (:rig model)
                  blocks (pixel-blocks rig ids target-layouts)]
              (if-not (every? some? blocks)
                (fail :incompatible-pixel-layout)
                {:entries entries :blocks blocks :target-ids (into [] (mapcat :target-ids) blocks)}))))
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error))))))

(defn prepare-block-assignment
  "Check named-head to whole-layout assignment and return its target IDs.
  Preparation is structural. Use candidates to audition a mapped effect."
  [model request]
  (let [base (dissoc (result-base :density nil) :target-id)
        {:keys [blocks target-ids] :as plan} (block-assignment-plan model base request)]
    (if blocks
      (candidate-results (assoc base :target-ids target-ids) [{:id :blocks :report blocks}])
      plan)))

(defn- density-block-candidates
  [model {:keys [effect cue] :as request}]
  (let [base (dissoc (result-base :density nil) :target-id)
        {:keys [entries blocks target-ids] :as plan} (block-assignment-plan model base request)]
    (if blocks
      (try
        (audition-density model base :blocks effect cue entries target-ids
                          (into {} (map (juxt :source-id :target-ids)) blocks) blocks)
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error)))
      plan)))

(defn- pixel-sample? [point]
  (and (map? point) (= #{:layout-id :pixel-index} (set (keys point)))
       (rules/fixture-type-id? (:layout-id point))
       (integer? (:pixel-index point)) (<= 0 (:pixel-index point))))

(defn- point-sample-candidates
  [model {:keys [source-rig source-samples target-layouts effect cue] :as request}]
  (let [base (dissoc (result-base :density nil) :target-id)
        fail #(assoc base :reason %)
        targets (when (map? source-samples)
                  (into [] (filter #(contains? source-samples (:id %))) (get-in model [:rig :fixtures])))
        target-ids (mapv :id targets)]
    (cond
      (not (and (vector? (:fixtures source-rig)) (sequential? (:pixel-layouts source-rig))
                (map? source-samples) (seq source-samples) (nil? target-layouts)
                (every? pixel-sample? (vals source-samples))
                (= (count target-ids) (count source-samples) (count (set target-ids)))
                (or (not (contains? request :target-ids))
                    (and (vector? (:target-ids request)) (= (count target-ids) (count (:target-ids request)))
                         (= (set target-ids) (set (:target-ids request)))))
                (every? #(and (rgb-head? %) (nil? (:pixel-layout-id %))) targets)))
      (fail :invalid-point-sampling)
      (some #(get effect %) [:reactive :layer :modulation :scene-owner])
      (fail :unsupported-point-sample-effect)
      :else
      (try
        (let [layout-ids (into #{} (map :layout-id) (vals source-samples))
              pixels (layout-pixels source-rig layout-ids)
              samples (mapv (fn [target-id]
                              (let [{:keys [layout-id pixel-index]} (get source-samples target-id)
                                    heads (get pixels layout-id)
                                    source-id (when (< pixel-index (count heads)) (:id (get heads pixel-index)))]
                                {:target-id target-id :source-layout-id layout-id
                                 :pixel-index pixel-index :source-id source-id})) target-ids)
              pixel-ids (mapcat #(map :id %) (vals pixels))
              layout-scope (set pixel-ids)
              selected (set (map :source-id samples))
              selector (:selector cue)
              entries (registry/output-entries (:outputs effect))
              errors (registry/validate-definition :effects effect)
              scope-error (when (empty? errors) (scope-problem (:source-id (first samples)) effect cue))]
          (cond
            (or (contains? selected nil) (not= (count pixel-ids) (count layout-scope)))
            (fail :incompatible-source-point)
            (seq errors) (assoc base :reason :invalid-effect :errors errors)
            scope-error (merge base scope-error)
            (let [effect-scope (set (or (:targets effect) layout-scope))
                  cue-scope (set (or (:fixture-ids selector) layout-scope))]
              (or (and selector (not= #{:fixture-ids} (set (keys selector))))
                  (not-every? layout-scope effect-scope) (not-every? layout-scope cue-scope)
                  (not-every? effect-scope selected) (not-every? cue-scope selected)))
            (fail :unsupported-point-sample-scope)
            (or (not (density-outputs? layout-scope entries))
                (not-every? (set (mapcat :targets entries)) selected))
            (fail :point-samples-need-explicit-rgb-outputs)
            (not (fixture-independent? effect)) (fail :point-samples-need-fixture-independent-outputs)
            :else
            (audition-density model base :sample-point effect cue entries target-ids
                              (reduce (fn [mapping {:keys [source-id target-id]}]
                                        (update mapping source-id (fnil conj []) target-id)) {} samples)
                              samples)))
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error))))))

(defn- pixel-layout-entry [rig id]
  (when-let [heads (get (layout-pixels rig [id]) id)]
    (let [spec (some #(when (= id (:id %)) %) (:pixel-layouts rig))]
      (pixel-layout/positions spec [0])
      {:spec spec :heads heads})))

(defn- layout-kind [{:keys [shape closed?]}]
  (case shape
    (:path "path" nil) (when-not closed? :strip)
    (:grid "grid") :matrix
    nil))

(defn- layout-geometry [source target]
  (let [direction (mapv (comp layout-kind :spec) [source target])
        forward? (= [:strip :matrix] direction)
        [strip matrix] (if forward? [source target] [target source])
        {:keys [rows columns]} (:spec matrix)
        strip-count (count (:heads strip))
        width-matches? (= columns strip-count)]
    (when (and (#{[:strip :matrix] [:matrix :strip]} direction)
               (< 1 rows) (< 1 columns) (< 1 strip-count))
      (let [eligible (if forward?
                       (cond-> #{}
                         width-matches? (conj :extrude)
                         (<= strip-count (count (:heads matrix))) (conj :unroll))
                       (cond-> #{}
                         (or width-matches? (= rows strip-count)) (conj :project-dominant-axis)
                         width-matches? (conj :sample-row)))]
        (when (seq eligible)
          {:forward? forward? :eligible eligible :strip strip :matrix matrix})))))

(defn- homogeneous-layout-type [{:keys [heads]}]
  (let [ids (into #{} (map :fixture-type-id) heads)]
    (when (= 1 (count ids)) (first ids))))

(defn- layout-candidate-order [model source target forward?]
  (let [types (mapv homogeneous-layout-type [source target])
        {:keys [path grid]} rules/layout-type-ids
        pair (if (every? rules/fixture-type-id? types) types
                 (if forward? [path grid] [grid path]))]
    (rules/candidate-order model :density pair)))

(defn- matrix-row [{:keys [spec heads]} row]
  (mapv #(nth heads (pixel-layout/grid-wire-index spec row %)) (range (:columns spec))))

(defn- nearest-strip-index [path-index strip-count path-count]
  ;; Round the exact normalized distance to the closest source center. At a
  ;; midpoint choose the earlier strip head without floating-point rounding.
  (let [end (dec path-count)
        numerator (* path-index (dec strip-count))]
    (quot (+ (* 2 numerator) (dec end)) (* 2 end))))

(defn- unroll-mapping [strip-ids matrix]
  (let [path (into [] (mapcat (fn [row]
                               (let [pixels (matrix-row matrix row)]
                                 (if (odd? row) (rseq pixels) pixels))))
                   (range (get-in matrix [:spec :rows])))
        placements (reduce-kv (fn [groups index pixel]
                                (let [source-index (nearest-strip-index index (count strip-ids) (count path))]
                                  (update groups source-index conj (:id pixel))))
                              (vec (repeat (count strip-ids) [])) path)]
    (mapv (fn [index source-id target-ids]
            {:source-pixel-index index :source-id source-id :target-ids target-ids})
          (range) strip-ids placements)))

(defn- layout-mapping [{:keys [strip matrix]} id row]
  (let [strip-ids (mapv :id (:heads strip))
        rows (get-in matrix [:spec :rows])]
    (case id
      :extrude
      (let [{:keys [spec heads]} matrix]
        (mapv (fn [column source-id]
                {:column column :source-id source-id
                 :target-ids (mapv (fn [r] (:id (nth heads (pixel-layout/grid-wire-index spec r column))))
                                   (range rows))})
              (range) strip-ids))
      :unroll (unroll-mapping strip-ids matrix)
      :sample-row
      (mapv (fn [column source target-id]
              {:row row :column column :source-id (:id source) :target-ids [target-id]})
            (range) (matrix-row matrix row) strip-ids))))

(defn- source-cue-scope [rig selector]
  (cond
    (or (nil? selector) (= :all selector)) (into #{} (map :id) (:fixtures rig))
    (or (:fixture-ids selector) (:group-id selector))
    (try (set (selection/resolve-ids {:rig rig} selector))
         (catch clojure.lang.ExceptionInfo _ nil))))

(defn- layout-entries [rig source-ids effect selector]
  (let [source-scope (set source-ids)
        all-ids (into #{} (map :id) (:fixtures rig))
        cue-scope (source-cue-scope rig selector)
        effect-scope (set (or (:targets effect) all-ids))
        scoped (set/intersection cue-scope effect-scope)
        entries (registry/output-entries (:outputs effect))]
    (when (and cue-scope (set/subset? source-scope scoped)
               (set/subset? effect-scope all-ids)
               (every? (fn [{:keys [targets]}]
                         (if targets (every? source-scope targets) (= source-scope scoped)))
                       entries))
      (mapv (fn [entry] (if (:targets entry) entry (assoc entry :targets source-ids))) entries))))

(defn- optional-coordinates? [n coordinates]
  (or (nil? coordinates)
      (and (vector? coordinates) (= n (count coordinates))
           (every? registry/finite-number? coordinates))))

(defn- source-coordinates? [{:keys [position surface-uv]}]
  (and (optional-coordinates? 3 position) (optional-coordinates? 2 surface-uv)))

(defn- source-expression [fixture value]
  (let [position (or (:position fixture) [0 0 0])]
    (walk/postwalk
     (fn [form]
       (case (:op form)
         :position (nth position ({:x 0 :y 1 :z 2} (:axis form)))
         :surface-uv (nth (or (:surface-uv fixture) position) ({:u 0 :v 1} (:axis form)))
         form))
     value)))

(defn- spatial-layout-entries [heads mapped entries outputs]
  (into [] cat
        (map (fn [entry output]
               (if (some #{[:position] [:surface-uv]} (:inputs output))
                 (let [targets (set (:targets entry))]
                   (into [] (comp (filter (fn [{:keys [id]}] (and (mapped id) (targets id))))
                                  (map (fn [fixture]
                                         (-> entry
                                             (assoc :targets [(:id fixture)])
                                             (update :value #(source-expression fixture %))))))
                         heads))
                 [entry]))
             entries outputs)))

(defn- pixel-programs [heads entries outputs]
  (let [source-ids (into #{} (map :id) heads)]
    (reduce (fn [programs {:keys [targets] :as entry}]
              (let [write (assoc (dissoc entry :targets) :blend (:blend entry :replace))]
                (reduce #(update %1 %2 (fnil conj []) write) programs (distinct targets))))
            {} (spatial-layout-entries heads source-ids entries outputs))))


(defn- beat-pulse [value]
  ;; Extract the leaves of an authored fx/intensity (fx/pulse ...). Rebuilding
  ;; the whole expression makes a different DSL shape ineligible.
  (let [[mix] (:args value)
        [_ high subtract] (:args mix)
        [_ floor] (:args subtract)
        [add] (:args floor)
        [fract] (:args add)
        [cycles] (:args fract)
        [divide phase] (:args cycles)
        [_ period] (:args divide)
        period (:value period)
        phase (:value phase)
        high (:value high)]
    (when (and (registry/finite-number? period) (<= 2 period pixel-layout/max-pixels)
               (== period (long period)) (registry/finite-number? phase) (< -1 phase 1)
               (registry/finite-number? high) (< 0 high) (<= high 1))
      (let [slot (Math/round (double (* phase period)))]
        (when (and (== phase (/ slot (double period)))
                   (= value (:value (fx/intensity (fx/pulse {:period {:beats period}
                                                             :duty (/ 1.0 period) :phase phase :high high})))))
          [period (mod slot (long period))])))))

(defn- bright-pulse [program]
  (let [{color :value color-blend :blend} (last (filter #(= :color (:attribute %)) program))
        {dimmer :value dimmer-blend :blend} (last (filter #(= :dimmer (:attribute %)) program))
        rgb (if (= :clamp (:op color)) (get-in color [:args 0 :value]) (:value color))]
    (when (and (= :replace color-blend dimmer-blend)
               (vector? rgb) (= 3 (count rgb)) (every? #(and (registry/finite-number? %) (<= 0 % 1)) rgb)
               (some pos? rgb)
               (or (= color (fx/expression rgb)) (= color (:value (fx/color rgb)))))
      (beat-pulse dimmer))))


(defn- uniform-slice? [programs slice]
  (apply = (map (comp programs :id) slice)))


(defn- moving-slices? [programs slices]
  (let [pulses (keep (comp bright-pulse programs :id first) slices)]
    (some #(> (count (into #{} (map second) %)) 1) (vals (group-by first pulses)))))


(defn- dominant-axis-mapping [{:keys [matrix strip]} programs]
  (let [rows (mapv (partial matrix-row matrix) (range (get-in matrix [:spec :rows])))
        columns (apply mapv vector rows)
        axes (filterv (fn [[_ slices]]
                        (and (every? (partial uniform-slice? programs) slices)
                             (moving-slices? programs slices)))
                      [[:column columns] [:row rows]])
        [[axis slices]] axes]
    (cond
      (not= 1 (count axes)) {:reason :no-provable-dominant-axis}
      (not= (count slices) (count (:heads strip))) {:reason :projection-axis-length-mismatch :axis axis}
      :else
      {:report (into []
                     (keep-indexed (fn [index [source target]]
                                     (when (seq (programs (:id source)))
                                       {:axis axis :row (if (= axis :row) index 0)
                                        :column (if (= axis :column) index 0)
                                        :source-id (:id source) :target-ids [(:id target)]})))
                     (map vector (map first slices) (:heads strip)))})))


(defn- layout-decision [{:keys [geometry row effect heads entries outputs]} id]
  (cond
    (= :project-dominant-axis id)
    (if (:envelope effect)
      {:reason :no-provable-dominant-axis}
      (dominant-axis-mapping geometry (pixel-programs heads entries outputs)))

    (and (= :sample-row id) (nil? row)) {:reason :ambiguous-sample-row}
    :else {:report (layout-mapping geometry id row)}))


(defn- layout-proposal [{:keys [model patch budget-context effect cue heads entries outputs selected] :as context} id]
  (let [{:keys [report reason] :as mapping} (layout-decision context id)]
    (if reason
      (assoc mapping :id id)
      (let [by-source (into {} (map (juxt :source-id :target-ids)) report)
            target-ids (into [] (comp (filter #(selected (:source-id %))) (mapcat :target-ids)) report)]
        (if (empty? target-ids)
          {:id id :reason :no-layout-sample-output}
          (density-proposal model patch budget-context id effect cue
                            (spatial-layout-entries heads by-source entries outputs)
                            target-ids by-source report))))))


(defn- audition-layouts [model base source target geometry row effect cue entries outputs]
  (let [{:keys [forward? eligible]} geometry
        order (filterv eligible (layout-candidate-order model source target forward?))
        patch (render/compile-patch (get-in model [:rig :fixtures]))
        context {:model model :patch patch :budget-context (budget/planning-context model patch)
                 :geometry geometry :row row :effect effect :cue cue :heads (:heads source)
                 :entries entries :outputs outputs :selected (into #{} (mapcat :targets) entries)}
        proposals (mapv (partial layout-proposal context) order)
        result (candidate-results base proposals)
        fallback (or (some #(when (= :sample-row (:id %)) %) proposals) (first proposals))]
    (cond
      (:default result) (assoc result :target-ids (get-in result [:candidates 0 :effect :targets]))
      (#{:ambiguous-sample-row :no-layout-sample-output :no-provable-dominant-axis :projection-axis-length-mismatch}
       (:reason fallback)) (assoc result :reason (:reason fallback))
      :else result)))

(defn- layout-density-candidates
  [model {:keys [source-rig source-layout target-layout sample-row effect cue] :as request}]
  (let [base (dissoc (result-base :density nil) :target-id)
        fail #(assoc base :reason %)]
    (cond
      (or (not-every? rules/fixture-type-id? [source-layout target-layout])
          (not (vector? (:fixtures source-rig)))
          (some #(contains? request %) [:source-head :source-heads :source-samples :target-layouts :target-id :target-ids]))
      (fail :invalid-layout-mapping)
      (some #(contains? effect %) [:reactive :layer :modulation :scene-owner])
      (fail :unsupported-layout-effect)
      :else
      (try
        (let [source (pixel-layout-entry source-rig source-layout)
              target (pixel-layout-entry (:rig model) target-layout)
              {:keys [forward? matrix] :as geometry} (when (and source target) (layout-geometry source target))
              n-rows (get-in matrix [:spec :rows])
              explicit-row? (contains? request :sample-row)
              row (if explicit-row? sample-row (when (and n-rows (odd? n-rows)) (quot n-rows 2)))
              errors (registry/validate-definition :effects effect)
              cue-error (cue-definition-problem effect cue)
              source-ids (mapv :id (:heads source))
              invalid-head (first (remove source-coordinates? (:heads source)))]
          (cond
            (nil? geometry) (fail :incompatible-pixel-layout)
            invalid-head (assoc (fail :invalid-source-coordinates) :fixture-id (:id invalid-head))
            (and forward? explicit-row?) (fail :unexpected-sample-row)
            (and (not forward?) explicit-row? (not (and (integer? row) (<= 0 row (dec n-rows)))))
            (fail :invalid-sample-row)
            (seq errors) (assoc base :reason :invalid-effect :errors errors)
            cue-error (merge base cue-error)
            :else
            (if-let [entries (layout-entries source-rig source-ids effect (:selector cue))]
              (let [{:keys [outputs block-plan shader]} (compiler/compile-plan effect)]
                (cond
                  (not (density-outputs? (set source-ids) entries)) (fail :layouts-need-scoped-rgb-outputs)
                  (or block-plan shader (some :video outputs)) (fail :unsupported-layout-effect)
                  :else (audition-layouts model base source target geometry row effect cue entries outputs)))
              (fail :unsupported-layout-scope))))
        (catch clojure.lang.ExceptionInfo error
          (let [{layout-error :rig/error :keys [path]} (ex-data error)]
            (if (= :invalid-pixel-layout layout-error)
              (assoc (fail :incompatible-pixel-layout) :path path)
              (candidate-error base error))))))))

(defn- strobe-rate [{:keys [functions] [universe index] :coarse [fine-universe] :fine :as channel} level]
  (let [^bytes packet (byte-array 512)
        universes (cond-> {universe packet}
                    (and fine-universe (not= universe fine-universe))
                    (assoc fine-universe (byte-array 512)))]
    (render/pack-value! universes channel level)
    (let [code (bit-and 255 (aget packet (int index)))
          {:keys [start end hz]} (some #(when (and (= :strobe (:type %)) (<= (:start %) code (:end %))) %)
                                       functions)
          [low high] hz
          ;; Portable fixture data gives band endpoints, with no curve for the interior.
          rate (when hz
                 (cond
                   (= low high) low
                   (= start end) nil
                   (= code start) low
                   (= code end) high))]
      (when (and (some? rate) (pos? rate) (Double/isFinite (/ 1000.0 rate)))
        {:source-byte code :requested-rate-hz (double rate)}))))

(def ^:private strobe-fields #{:strobe :shutter})

(defn- profiled-shutter? [attribute channel]
  (and (map? channel) (shutter/valid-channel-options? attribute channel) (seq (:functions channel))))

(defn- strobe-timing [requested-rate-hz frame-rate]
  (if frame-rate
    (let [maximum (/ (double frame-rate) 2.0)]
      {:status (if (> requested-rate-hz maximum) :insufficient-frame-rate :frame-quantized)
       :frame-rate frame-rate :max-distinct-pulses-hz maximum})
    {:status :unknown-frame-rate}))

(defn- strobe-proposal [effect cue entries target-ids envelope-attributes {:keys [requested-rate-hz] :as report}]
  (let [dimmer (some #(when (= :dimmer (:attribute %)) %) entries)
        gate (fx/pulse {:period {:ms (/ 1000.0 requested-rate-hz)} :duty 0.5})
        pulse (fx/output :dimmer (fx/multiply (:value dimmer 1.0) gate) {:targets target-ids})
        outputs (into []
                      (keep (fn [{:keys [attribute] :as entry}]
                              (case attribute
                                (:strobe :shutter) (when-not dimmer pulse)
                                :dimmer pulse
                                (assoc entry :targets target-ids))))
                      entries)
        ;; Keep envelope lifetime and only scale fields that had authored writes.
        effect (cond-> (assoc (dissoc effect :capabilities) :outputs outputs :targets target-ids)
                 (and (nil? dimmer) (:envelope effect) (some #{:dimmer} envelope-attributes))
                 (assoc-in [:envelope :attributes] (filterv #(not= :dimmer %) envelope-attributes)))]
    {:id :dimmer-pulse
     :effect (fx/effect (:id effect) effect)
     :cue (assoc cue :selector {:fixture-ids target-ids})
     :report [(assoc report :pulse-rate-hz requested-rate-hz :pulse-duty 0.5
                     :duty-approximated? true)]}))

(defn- strobe-candidates
  [model {:keys [source-head target-id target-ids target-frame-rate effect cue]}]
  (let [ids (or target-ids (when target-id [target-id]))
        base (assoc (result-base :strobe target-id) :target-ids ids)
        fail #(assoc base :reason %)
        source-id (:id source-head)
        profiled-shutters (into #{} (filter #(profiled-shutter? % (get-in source-head [:channels %]))) strobe-fields)]
    (cond
      (not (and (vector? ids) (seq ids) (= (count ids) (count (distinct ids)))))
      (fail :invalid-strobe-targets)
      (and (some? target-frame-rate)
           (not (and (registry/finite-number? target-frame-rate) (<= 1 target-frame-rate 120))))
      (fail :invalid-target-frame-rate)
      (not (and source-id (seq profiled-shutters)))
      (fail :source-strobe-profile-unavailable)
      (some #(get effect %) [:reactive :layer :modulation :scene-owner]) (fail :unsupported-strobe-effect)
      :else
      (try
        (let [patch (render/compile-patch (get-in model [:rig :fixtures]))
              targets (mapv (:by-id patch) ids)
              entries (registry/output-entries (:outputs effect))
              attributes (set (map :attribute entries))
              strobe-attribute (some attributes strobe-fields)
              scope-error (scope-problem source-id effect cue)]
          (cond
            scope-error (merge base scope-error)
            (not (contains? #{nil {:fixture-ids [source-id]}} (:selector cue)))
            (fail :unsupported-strobe-selector)
            (not (and (contains? #{nil [source-id]} (:targets effect))
                      (or (:selector cue) (:targets effect) (every? :targets entries))
                      (every? #(contains? #{nil [source-id]} (:targets %)) entries)))
            (fail :strobe-needs-single-source)
            (not (and (every? rgb-head? targets)
                      (apply = (map :fixture-type-id targets))
                      (not-any? #(some (:channels %) [:strobe :shutter]) targets)))
            (fail :incompatible-strobe-targets)
            (not (and strobe-attribute (attributes :color)
                      (= 1 (count (filter attributes strobe-fields)))
                      (= (count entries) (count attributes))
                      (every? #{:strobe :shutter :dimmer :color} attributes)
                      (every? #(= :replace (:blend % :replace)) entries)))
            (fail :unsupported-strobe-outputs)
            (not (profiled-shutters strobe-attribute))
            (fail :source-strobe-profile-unavailable)
            (not (fixture-independent? effect)) (fail :strobe-needs-fixture-independent-outputs)
            :else
            (let [{:keys [outputs envelope-fn envelope-attributes]} (compiler/compile-plan effect)
                  strobe (some #(when (= strobe-attribute (:attribute %)) %) outputs)
                  level (when (and (constant-output? strobe)
                                   (not (and envelope-fn (some #{strobe-attribute} envelope-attributes))))
                          ((:evaluate strobe) {}))
                  channel (get-in (render/compile-patch [source-head]) [:by-id source-id :compiled-channels strobe-attribute])
                  rate (when (and (registry/finite-number? level) (<= 0 level 1))
                         (strobe-rate channel level))]
              (if rate
                (let [delivery (strobe-timing (:requested-rate-hz rate) target-frame-rate)
                      report (assoc rate :source-attribute strobe-attribute :target-ids ids :delivery delivery)
                      budget-context (budget/planning-context model patch)]
                  (candidate-results
                   base
                   (mapv (fn [id]
                           (assoc (if (= :insufficient-frame-rate (:status delivery))
                                    {:reason :insufficient-frame-rate :report [report]}
                                    (audition-group model patch budget-context targets
                                                    (strobe-proposal effect cue entries ids envelope-attributes report)))
                                  :id id))
                         (rules/candidate-order model :strobe source-head (first targets)))))
                (fail (if (some? level) :source-strobe-rate-unavailable :unsupported-strobe-write))))))
        (catch clojure.lang.ExceptionInfo error
          (candidate-error base error))))))

(defn candidates
  "Build and audition effect/cue candidates for already matched targets.
  Takes the same request as zoom-candidates plus :attribute. XR6 :white
  replaces a static normalized white write with a saturating addition to
  the effective RGB drives, retaining the existing color writes. :color keeps the authored outputs verbatim.
  :aim uses :target-ids for a linear-aim-sweep in shared room coordinates with
  constant :color and :dimmer. Travel to level uses :receiver-id. Travel to
  colour uses :travel-gradient, a gradient parameter ID on the authored
  effect. A drop candidate omits the cue. :density expands explicit color and
  dimmer writes from :source-heads into whole pixel layouts via :target-layouts
  (source fixture ID to destination layout ID). The reverse uses :source-rig
  and :source-samples (destination fixture ID to {:layout-id :pixel-index}),
  where each zero-based pixel index names one explicit point in its layout.
  Supply :source-rig, :source-layout, and :target-layout for strip/matrix
  substitution. Extrusion and row sampling use matching column counts. A
  forward unroll maps an open strip along the matrix's logical serpentine
  path for equal counts and upsampling. A matrix beat chase can project a
  single varying axis onto an equal-count strip. An optional zero-based
  :sample-row chooses a matrix row. The unique middle row is used when omitted.
  :strobe converts a static regular strobe band endpoint with a documented Hz
  rate into a nominal dimmer pulse. Supply :source-head and one :target-id or
  a vector of matched :target-ids of one RGB fixture type without shutters.
  Supply the target owner's :target-frame-rate to check for at least two
  publication frames per cycle. The report identifies quantized delivery or
  an unknown publication rate."
  [model {:keys [attribute target-id] :as request}]
  (case attribute
    :zoom (zoom-candidates model request)
    (:white :color) (emitter-candidates model request)
    :aim (motion-candidates model request)
    :strobe (strobe-candidates model request)
    :density (cond
               (some #(contains? request %) [:source-layout :target-layout :sample-row])
               (layout-density-candidates model request)
               (contains? request :source-samples) (point-sample-candidates model request)
               :else (density-block-candidates model request))
    (assoc (result-base attribute target-id) :reason :unsupported-attribute)))
