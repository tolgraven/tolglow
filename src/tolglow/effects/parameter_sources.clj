(ns tolglow.effects.parameter-sources
  "Musical waveform inputs attached to one running cue. Only declarations live
  on instances. Compiled waveform functions belong to the frame owner."
  (:require [afterglow.control.instance-order :as instance-order]
            [afterglow.control.params :as params]
            [afterglow.control.system :as system]
            [afterglow.render.ir :as ir]
            [afterglow.time :as time]
            [tolglow.audio.shape :as audio-shape]
            [tolglow.audio-lfo :as audio-lfo]
            [tolglow.modulation :as modulation]
            [tolglow.modulation.period-grid :as period-grid]
            [tolglow.oscillator :as oscillator]
            [tolglow.signals :as signals]
            [tolglow.signals.pulse :as pulse]))

(def ^:private builtins (delay (signals/new-registry)))

(defn- waveforms [model] (or (:waveforms model) @builtins))

(defn- shape-glyph
  "The picker glyph of a waveform, sampled from its registered definition. A
  waveform that cannot be sampled has no glyph and its picker stays text."
  [registry {:keys [id version]}]
  (try (signals/glyph registry id {:version version})
       (catch Exception _ nil)))

(defn- options [registry]
  (->> (:waveforms registry) vals (sort-by (comp str :id))
       (mapv #(assoc (select-keys % [:id :name :range :params :version]) :glyph (shape-glyph registry %)))))

(def ^:private builtin-options (delay (options @builtins)))

;; The catalog is projected on every snapshot. A registry is immutable data, so
;; the glyphs of the last registry seen are kept until the registry changes.
(def ^:private cached-options (atom [nil nil]))

(defn waveform-options
  "The waveform catalog Studio and the Push display read: identity, name,
  range, parameters and the picker glyph of each registered waveform."
  [model]
  (if-let [registry (:waveforms model)]
    (let [[seen result] @cached-options]
      (if (identical? seen registry)
        result
        (let [result (options registry)]
          (reset! cached-options [registry result])
          result)))
    @builtin-options))

(defn- require!
  "Refuse a binding edit. reason, when given, is the keyword the receipt's
  :details and the projected :parameter-source-outcomes carry, so Studio and
  the REPL can tell a stale move from an invalid one."
  ([condition message] (require! condition message nil))
  ([condition message reason]
   (when-not condition
     (throw (ex-info message (cond-> {:type ::invalid-binding} reason (assoc :reason reason)))))))

(def priority-param
  "Reserved waveform destination for an instance's render layer priority. It is
  not an effect parameter, so it never enters effect parameter overlays."
  modulation/priority-param)

(def priority-schema
  "Typed destination for modulated layer priority: integer render tiers within
  explicit bounds, in the priority category."
  modulation/priority-schema)

(def default-hysteresis
  "A sampled priority must pass a tier boundary by a quarter tier before it
  changes, so an oscillator resting on a boundary cannot swap layers per frame."
  {:band 1/4})

(def ^:private continuous-priority-schema
  "The priority destination sampled before quantization to integer tiers."
  (assoc priority-schema :type :number))

(defn destination-schema
  "Return the typed schema for a waveform destination on one definition."
  [definition param]
  (if (= priority-param param) priority-schema (get-in definition [:params param])))

(defn- checked-hysteresis [{:keys [band dwell] :as hysteresis}]
  (require! (and (map? hysteresis) (every? #{:band :dwell} (keys hysteresis)))
            "Priority hysteresis accepts :band and :dwell")
  (require! (or (nil? band) (and (time/finite-number? band) (<= 0 band 8)))
            "Priority hysteresis band must be between 0 and 8 tiers")
  (require! (or (nil? dwell) (oscillator/musical-period? dwell))
            "Priority dwell needs positive beats, bars or phrases")
  hysteresis)

(def gate-defaults
  "A gate on a waveform binding (#886): it reads a 0–1 show variable, opens
  at :open and closes below :close, and fades the waveform toward its :from
  endpoint over :fade-beats of transport beats."
  {:variable :audio/energy :open 0.25 :close 0.15 :fade-beats 1})

(defn- checked-gate [gate]
  (let [{:keys [variable open close fade-beats]} (merge gate-defaults gate)]
    (require! (and (map? gate) (every? #{:variable :open :close :fade-beats} (keys gate)))
              "A waveform gate accepts :variable, :open, :close and :fade-beats")
    (require! (keyword? variable) "A waveform gate reads a show variable keyword")
    (require! (and (time/finite-number? open) (time/finite-number? close) (<= 0 close open 1))
              "A waveform gate needs 0 ≤ :close ≤ :open ≤ 1")
    (require! (and (time/finite-number? fade-beats) (< 0 fade-beats 65))
              "A waveform gate fades over more than 0 and at most 64 beats")
    gate))

(defn- checked-binding
  "Validate a binding for one destination. Only the layer priority destination
  itself (priority? true) accepts :hysteresis, whatever a schema's category."
  [schema waveform binding priority?]
  (require! (and (map? binding) (every? #{:type :waveform :period :phase :phase-reference :from :to :inputs :hysteresis :gate :clip?}
                                        (keys binding))
                 (= :lfo (:type binding))) "Expected a waveform parameter binding")
  (require! (or (not (contains? binding :clip?)) (boolean? (:clip? binding))) "Waveform :clip? must be true or false")
  (require! (or (not (:clip? binding)) (and (not priority?) (#{:number :integer} (:type schema)) (:bounds schema)))
            "Only a bounded number or integer parameter accepts :clip?")
  (require! (or (not (contains? binding :hysteresis)) priority?)
            "Only a layer priority destination accepts hysteresis")
  (require! (or (not (contains? binding :gate)) (not priority?))
            "A layer priority destination cannot be gated")
  (when (contains? binding :hysteresis) (checked-hysteresis (:hysteresis binding)))
  (when (contains? binding :gate) (checked-gate (:gate binding)))
  (let [{:keys [period phase inputs from to] :as binding}
        (merge {:period {:beats 1} :phase 0.0 :inputs {}} binding)]
    (require! (and waveform (= (:id waveform) (:waveform binding))) "Unknown waveform")
    (require! (oscillator/musical-period? period)
              "A waveform period needs positive beats, bars or phrases")
    (require! (oscillator/phase-references (:phase-reference binding :launch))
              "Waveform phase reference must be :launch or :transport")
    (require! (time/finite-number? phase) "Waveform phase must be finite")
    (require! (and (map? inputs) (empty? (params/validate-values (:params waveform) inputs)))
              "Waveform inputs must match the registered scalar parameters")
    ;; With :clip? the endpoints may lie beyond the bounds; the interpolated
    ;; value is clamped to them, so a -1 to 1 swing on [0 1] sits at 0 for
    ;; half its cycle and fades out twice as fast (#474).
    (require! (let [endpoint-schema (if (:clip? binding) (dissoc schema :bounds) schema)]
                (and (params/valid-value? endpoint-schema from) (params/valid-value? endpoint-schema to)))
              (if (:clip? binding)
                "Both waveform endpoints must be finite values of the destination type"
                "Both waveform endpoints must satisfy the destination parameter schema"))
    binding))

(defn- source-identity [entry definition waveform]
  [(:bound-at entry) (:id definition) (:version definition) (:version waveform)])

(defn- patch-binding [current waveform edit]
  (cond-> current
    (contains? edit :period) (assoc :period (:period edit))
    (contains? edit :inputs)
    (update :inputs
            (fn [inputs]
              (let [incoming (:inputs edit)
                    [input value] (when (map? incoming) (first incoming))]
                (require! (and (map? incoming) (= 1 (count incoming))
                               (some #(= input (:input %)) (vals (period-grid/shape-axes waveform inputs))))
                          "Choose one shape axis supported by the current waveform" :unsupported-shape-axis)
                (require! (params/valid-value? (get-in waveform [:params input]) value)
                          "Waveform shape must be between 0 and 1" :invalid-shape-value)
                (assoc inputs input value))))))

(defn- stale-source-message
  "Why the expected source identity no longer matches the bound one.
  Identities are [bound-at definition-id definition-version waveform-version]."
  [expected current]
  (let [[bound-at definition version waveform] (when (and (vector? expected) (= 4 (count expected))) expected)
        [bound-at' definition' version' waveform'] current
        change (cond
                 (not (vector? expected)) "the request did not name the source it saw"
                 (or (not= definition definition') (not= version version'))
                 (str "the effect revision changed from " (pr-str version) " to " (pr-str version'))
                 (not= waveform waveform')
                 (str "the waveform revision changed from " (pr-str waveform) " to " (pr-str waveform'))
                 (not= bound-at bound-at') "the waveform was replaced or edited after it was shown"
                 :else "the source changed")]
    (str "The source or its effect revision changed: " change ". Reopen the source and try again.")))

(defn- require-current-source! [source definition waveform expected-source]
  (require! source "No waveform is bound to the source parameter" :no-source)
  (let [current (source-identity source definition waveform)]
    (require! (= expected-source current) (stale-source-message expected-source current) :stale-source)))

(defn- without-binding [instance param]
  (let [remaining (dissoc (:parameter-bindings instance) param)]
    (if (seq remaining) (assoc instance :parameter-bindings remaining)
        (dissoc instance :parameter-bindings))))

(defn- launch-elapsed
  "Beats since an activation started on its private clock at `clock`: the
  cue-launch phase coordinate the frame owner samples."
  [instance clock]
  (let [beat (:beat (system/private-clock instance clock))]
    (when (time/finite-number? beat) (- beat (or (:started-at-beat instance) 0.0)))))

(defn- periodic-phase?
  "Does `waveform` repeat every phase cycle? The built-in shapes wrap their
  phase, and an audio-shaped LFO reads its table at fract(phase). A custom
  expression is not assumed to be periodic."
  [{:keys [id expression]}]
  (boolean (or (and (keyword? id) (= "audio" (namespace id)))
               (some (fn [[[known-id _] builtin]]
                       (and (= known-id id) (.equals ^Object (:expression builtin) expression)))
                     (:versions @builtins)))))

(defn- carried-phase
  "Keep a cue-launch waveform's phase continuous when it moves to another
  activation: shift its phase offset by the difference of the two
  activations' launch phases at the command's frame clock, each in the meter
  its activation captured. A periodic waveform's offset is wrapped into
  [0, 1). A transport-referenced waveform already reads the shared clock and
  keeps its binding. A paused destination holds the carried phase, and a
  stopped transport freezes both clocks, so nothing catches up."
  [binding waveform source destination frame]
  (if (= :transport (:phase-reference binding :launch))
    binding
    (let [clock (when frame (time/frame-clock frame))
          from (when clock (launch-elapsed source clock))
          to (when clock (launch-elapsed destination clock))
          period (:period binding {:beats 1})]
      (require! (and from to) "Moving a waveform to another activation needs the show's beat clock" :clock-unavailable)
      (let [phase (+ (:phase binding 0.0)
                     (- (/ from (time/duration->beats period (:timing-meter source)))
                        (/ to (time/duration->beats period (:timing-meter destination)))))]
        (assoc binding :phase (if (periodic-phase? waveform) (mod phase 1.0) phase))))))

(defn bind
  "Attach or edit a waveform on one running input, or move a bound waveform.
  An edit with :expected-source compares it with the current projected source
  identity. A binding with just :period, one supported :inputs shape axis, or
  both is a patch. It requires that identity and retains the current waveform
  and the rest of its settings.

  A move names its current input with :from-param, and with
  :from-instance-id when that input belongs to another running activation,
  plus the projected source :identity as :expected-source and the
  destination's :from and :to as :binding. A move to another activation
  needs `frame` ({:time-ms :transport}) to carry its phase.

  Binding changes validate against the definition the frame owner samples:
  `modulation/owner-definition` read through `basis`, the model as the last
  frame read it (`tolglow.show.programs/frame-view` with that frame's
  deferred compiles). While a pending revision waits for its programs (#774)
  that is the captured definition, as the projected source :identity shows.
  Without `basis` the definitions are read from `model` itself."
  ([model payload] (bind model payload nil nil))
  ([model payload frame] (bind model payload frame nil))
  ([model {:keys [instance-id param binding from-param from-instance-id expected-source] :as payload} frame basis]
   (let [basis (or basis model)
         sampled (fn [id] (when-let [instance (get-in basis [:instances id])]
                            (modulation/owner-definition basis instance)))
         instance (get-in model [:instances instance-id])
         moving? (contains? payload :from-param)
         patch? (and (not moving?) (not (contains? payload :from-instance-id))
                     (map? binding) (seq binding) (every? #{:period :inputs} (keys binding)))
         period-edit? (or (not patch?) (contains? binding :period))
         source-id (if (contains? payload :from-instance-id) from-instance-id instance-id)
         across? (and moving? (not= source-id instance-id))
         source-instance (get-in model [:instances source-id])
         bindings (:parameter-bindings instance)
         definition (when instance (sampled instance-id))
         schema (destination-schema definition param)
         registry (waveforms model)
         binding (cond
                   moving?
                   (let [source (get-in source-instance [:parameter-bindings from-param])
                         source-definition (when source-instance (sampled source-id))
                         waveform (get-in registry [:waveforms (get-in source [:binding :waveform])])]
                     (require! instance "Unknown running instance or parameter" :unknown-instance)
                     (require! source-instance "Unknown source activation for the waveform" :unknown-instance)
                     (require! (or (not across?) (= :running (:phase instance)))
                               "The destination activation is no longer running" :destination-ended)
                     (require-current-source! source source-definition waveform expected-source)
                     (require! (or across? (not= from-param param)) "Choose another parameter for the waveform"
                               :same-destination)
                     (require! (not (contains? bindings param)) "A waveform is already bound to the destination parameter"
                               :occupied-destination)
                     (require! (and (map? binding) (= #{:from :to} (set (keys binding))))
                               "Moving a waveform requires both destination endpoints" :invalid-endpoints)
                     (cond-> (merge (:binding source) binding)
                       (not= priority-param param) (dissoc :hysteresis)
                       (= priority-param param) (dissoc :gate :clip?)
                       across? (carried-phase waveform source-instance instance frame)))

                   (or patch? (contains? payload :expected-source))
                   (let [source (get bindings param)
                         waveform (get-in registry [:waveforms (get-in source [:binding :waveform])])]
                     (require! instance "Unknown running instance or parameter" :unknown-instance)
                     (require-current-source! source definition waveform expected-source)
                     (if patch? (patch-binding (:binding source) waveform binding) binding))

                   :else binding)
         waveform (get-in registry [:waveforms (:waveform binding)])]
     (require! (and instance schema) "Unknown running instance or parameter" :unknown-parameter)
     (require! (not (and (= priority-param param) (get-in instance [:source :native-layer])))
               "Compound layer members share one priority. Set it with the layer priority command."
               :native-layer-priority)
     ;; A new binding takes the controller period range; saved bindings keep loading.
     (when period-edit?
       (when-let [message (modulation/period-range-error
                           "Waveform period :period" (:period binding)
                           (if (= :transport (:phase-reference binding))
                             (get-in model [:transport :meter]) (:timing-meter instance))
                           (if (= :transport (:phase-reference binding)) "transport" "cue's captured"))]
         (require! false message :period-out-of-range)))
     (let [checked (try (checked-binding schema waveform binding (= priority-param param))
                        (catch clojure.lang.ExceptionInfo error
                          (throw (if (and moving? (= ::invalid-binding (:type (ex-data error))))
                                   (ex-info (.getMessage error) (assoc (ex-data error) :reason :invalid-endpoints))
                                   error))))
           entry {:binding (if patch? binding checked)
                  :schema schema :waveform-version (:version waveform)
                  :bound-at [(:epoch model 0) (inc (:revision model 0))]}]
       ;; One model update: the waveform leaves its input and reaches the
       ;; destination at the same owner frame, whichever activation runs first.
       (cond-> model
         moving? (update-in [:instances source-id] without-binding from-param)
         true (assoc-in [:instances instance-id :parameter-bindings param] entry))))))

(defn unbind [model {:keys [instance-id param]}]
  (require! (get-in model [:instances instance-id :parameter-bindings param]) "No waveform is bound here" :no-source)
  (update-in model [:instances instance-id] without-binding param))

(defn validate-saved! [model instance]
  (when (contains? instance :parameter-bindings)
    (let [bindings (:parameter-bindings instance)]
      (require! (map? bindings) "Saved parameter bindings must be a map")
      (doseq [[param {:keys [schema binding waveform-version bound-at]}] bindings]
        (require! (and (keyword? param) (params/valid-schema? schema)
                       (or (nil? bound-at) (and (vector? bound-at) (= 2 (count bound-at)) (every? nat-int? bound-at)))
                       (integer? waveform-version) (pos? waveform-version))
                  "Invalid captured target schema or waveform revision")
        (checked-binding schema (let [registry (waveforms model)
                                      current (get-in registry [:waveforms (:waveform binding)])]
                                  ;; A live waveform keeps only its newest version.
                                  (or (get-in registry [:versions [(:waveform binding) waveform-version]])
                                      (when (:live? current) current)))
                         binding (= priority-param param))))))

(defn committed-outcomes
  "Append the terminal results of bind and unbind requests that carried a
  :request-id. A refusal keeps its message and the binding refusal :reason
  (for example :stale-source or :occupied-destination), which Studio and the
  REPL read from the same projection."
  [previous epoch message-receipts]
  (let [completed (keep (fn [[{:keys [type expected-epoch payload]} [_ ack]]]
                          (let [id (:request-id payload) message (:message ack)
                                reason (get-in ack [:details :reason])]
                            (when (and (#{:modulation-bind :modulation-unbind} type)
                                       (= epoch expected-epoch) (#{:accepted :rejected} (:status ack))
                                       (string? id) (<= 1 (count id) 128))
                              (cond-> (assoc (select-keys ack [:status :revision]) :request-id id :epoch epoch)
                                (string? message) (assoc :message (subs message 0 (min (count message) 256)))
                                (and (= :rejected (:status ack)) (keyword? reason)) (assoc :reason reason)))))
                        message-receipts)]
    (if (seq completed) (vec (take-last 256 (into previous completed))) previous)))

(defn- pulse-cycle [waveform schema binding interpolate evaluate]
  (when (and (= :pulse (:id waveform))
             (pulse/hard-at? waveform (get (:inputs binding) :slope (get-in waveform [:params :slope :default])))
             (.equals ^Object [0.0 1.0] (:range waveform))
             ;; A published vector schema can be arbitrarily wide.
             (not-any? #(and (vector? %) (> (count %) 64)) [(:from binding) (:to binding)]))
    (try
      (let [duty (get (:inputs binding) :duty (get-in waveform [:params :duty :default]))
            margin (- 1.0 (min 1.0 (max 0.0 duty)))
            low (interpolate 0.0)
            high (interpolate 1.0)]
        (when (and (params/valid-value? schema low) (params/valid-value? schema high))
          (fn [phase]
            (let [x (double phase)]
              (if (Double/isFinite x)
                ;; Keep the IR's wrapping and addition order at the discontinuity.
                ;; The range clamp maps every nonpositive pulse result to low.
                (if (< (+ (- x (Math/floor x)) margin) 1.0) high low)
                (evaluate phase))))))
      (catch Exception _ nil))))

(def ^:private triangle-expression
  (let [one {:op :const :value 1.0}
        two {:op :const :value 2.0}
        wrapped {:op :fract :args [{:op :param :key signals/phase-input}]}
        ramp {:op :multiply :args [two wrapped]}]
    {:op :subtract :args [one {:op :abs :args [{:op :subtract :args [ramp one]}]}]}))

(defn- triangle-cycle [waveform schema {:keys [from to]} interpolate evaluate]
  (when (and (= :triangle (:id waveform))
             (.equals ^Object triangle-expression (:expression waveform))
             (.equals ^Object [0.0 1.0] (:range waveform))
             (case (:type schema)
               :boolean true
               :enum (every? #(or (keyword? %) (string? %)) [from to])
               ;; Interpolating from integer 0 to 1 gives the triangle's own
               ;; fraction. Rounding it uses the same half-amplitude switch.
               :integer (and (zero? from) (= 1 to))
               false))
    (let [low (interpolate 0.0)
          high (interpolate 1.0)]
      (fn [phase]
        (let [x (double phase)]
          (if (Double/isFinite x)
            ;; Keep the IR's floating-point operation order at both switches.
            (let [value (- 1.0 (Math/abs (- (* 2.0 (- x (Math/floor x))) 1.0)))]
              (if (< value 0.5) low high))
            (evaluate phase)))))))

(defn- prepare [registry waveform schema binding priority?]
  (try
    (checked-binding schema waveform binding priority?)
    (let [[lo hi] (:range waveform)
          sample (ir/compile-expression (signals/sample registry (:id waveform)
                                          {:phase {:op :param :key signals/phase-input} :params (:inputs binding)}))
          interpolate #(modulation/interpolate-value schema (:from binding) (:to binding) %)
          evaluate (fn [phase]
                     (let [value (sample {:params {signals/phase-input phase}})]
                       (require! (time/finite-number? value) "Waveform returned a non-finite value")
                       (interpolate (if (= lo hi) 0.0 (min 1.0 (max 0.0 (/ (- value lo) (- hi lo))))))))
          pulse (pulse-cycle waveform schema binding interpolate evaluate)
          triangle (triangle-cycle waveform schema binding interpolate evaluate)]
      (assoc (cond
               pulse {:evaluate pulse :cycle :pulse}
               triangle {:evaluate triangle :cycle :triangle}
               :else {:evaluate evaluate})
             :interpolate interpolate))
    (catch Exception error {:error (.getMessage error)})))

(defn quantize-priority
  "Choose one integer priority tier from a continuous sample with explicit
  hysteresis. previous is {:value tier :since-beat beat} or nil. A new tier is
  adopted only after the sample passes the held tier's boundary by :band tiers
  and, with :dwell, after that musical interval has elapsed on the instance
  clock since the last change. The result is a pure function of its inputs."
  [{:keys [band dwell]} meter [lo hi] previous raw beat]
  (let [target (long (max lo (min hi (Math/round (double raw)))))
        held (:value previous)]
    (if (or (nil? held) (= target held))
      (or previous {:value target :since-beat beat})
      (let [crossed? (>= (Math/abs (- (double raw) (double held))) (+ 0.5 (double (or band 0))))
            since (:since-beat previous)
            dwelled? (or (nil? dwell) (< beat since)
                         (>= (- beat since) (time/duration->beats dwell meter)))]
        (if (and crossed? dwelled?) {:value target :since-beat beat} previous)))))

(defn- sample-priority [instance transport-clock private-clock previous-priorities plan source result binding]
  (let [id (:id instance)
        elapsed (when (= :launch (:phase-reference binding :launch))
                  (- (:beat private-clock) (or (:started-at-beat instance) 0.0)))
        raw ((:evaluate plan) (oscillator/phase binding transport-clock elapsed (:timing-meter instance)))
        _ (require! (params/valid-value? continuous-priority-schema raw) "Waveform produced an invalid layer priority")
        prior (get previous-priorities id)
        prior (when (= (:identity source) (:identity prior)) prior)
        beat (or (:beat private-clock) 0.0)
        held (quantize-priority (merge default-hysteresis (:hysteresis binding))
                                (:timing-meter instance) (:bounds priority-schema) prior raw beat)
        tier (:value held)]
    (-> result
        (assoc-in [:priorities id] (assoc held :identity (:identity source)))
        (assoc-in [:priority-overrides id] tier)
        (assoc-in [:sources id priority-param] (assoc source :priority tier :raw-priority raw)))))

(defn- period-beats
  "Beats in one cycle of a binding, in the meter its phase reference follows."
  [{:keys [period phase-reference]} instance transport-clock]
  (try (double (time/duration->beats period (if (= :transport phase-reference)
                                              (:meter transport-clock)
                                              (:timing-meter instance))))
       (catch Exception _ nil)))

(defn gate-step
  "The gate's next state {:open? :gain :beat} from its previous state (or
  nil), the variable's value (nil when nothing publishes it, which keeps the
  gate open) and the transport beat. The gain moves toward 1 or 0 by the
  transport beats elapsed over :fade-beats, so a stopped transport holds it
  and play resumes without catching up. The first frame starts at its target."
  [gate previous value beat]
  (let [{:keys [open close fade-beats]} (merge gate-defaults gate)
        was-open? (:open? previous true)
        open? (cond (not (time/finite-number? value)) true
                    was-open? (>= value close)
                    :else (>= value open))
        target (if open? 1.0 0.0)
        beat (double (or beat 0.0))
        elapsed (if previous (max 0.0 (- beat (double (:beat previous beat)))) 0.0)
        gain (if previous
               (let [g (double (:gain previous)) step (/ elapsed fade-beats)]
                 (if (< g target) (min target (+ g step)) (max target (- g step))))
               target)]
    {:open? open? :gain gain :beat beat}))

(def ^:private stale-audio-ms
  "Analyser features older than this no longer stand for the music, as the
  timeline meters and agent observations read them."
  2000.0)

(defn- gate-value
  "The gate variable's value, or nil (which opens the gate) when it is not a
  number or, for the analyser's audio/energy, its features have gone stale."
  [model variable]
  (let [value (get-in model [:variables variable])
        features-ms (get-in model [:variables :audio :features :time-ms])
        now-ms (:time-ms model)]
    (when (and (time/finite-number? value)
               (not (and (= :audio/energy variable) (time/finite-number? features-ms) (time/finite-number? now-ms)
                         (> (- now-ms features-ms) stale-audio-ms))))
      value)))

(defn- sample-one [model instance transport-clock private-clock previous result param {:keys [binding] :as entry}]
  (let [id (:id instance)
        definition (modulation/owner-definition model instance)
        priority? (= priority-param param)
        schema (if priority? continuous-priority-schema (destination-schema definition param))
        registry (waveforms model)
        waveform (get-in registry [:waveforms (:waveform binding)])
        cache-key [(:show-id model) (:epoch model) (:id definition) (:version definition)
                   waveform schema binding]
        plan (or (get-in previous [:plans cache-key]) (get-in result [:plans cache-key])
                 (assoc (prepare registry waveform schema binding priority?)
                        :shape-axes (period-grid/shape-axes waveform (:inputs binding))))
        ;; A live audio-shaped waveform samples its morphing table at this
        ;; frame's transport beat; the compiled template is its latest target.
        live (when-not (:error plan)
               (audio-lfo/live-table model waveform (:beat transport-clock)))
        sampled (if live
                  (let [interpolate (:interpolate plan)]
                    (assoc plan :evaluate #(interpolate (min 1.0 (max 0.0 (audio-shape/table-value live %))))))
                  plan)
        hold (get-in model [:modulation :holds id param])
        held? (boolean (and hold (or (nil? (:until-beat hold))
                                      (< (get-in model [:transport :beat] (:beat private-clock)) (:until-beat hold)))))
        result (assoc-in result [:plans cache-key] plan)
        period-beats (period-beats binding instance transport-clock)
        bound-identity (source-identity entry definition waveform)
        gate (when-let [g (:gate binding)]
               ;; A rebind or a new waveform starts its gate afresh.
               (let [prior (get-in previous [:gates id param])]
                 (assoc (gate-step g (when (= bound-identity (:identity prior)) prior)
                                   (gate-value model (:variable (merge gate-defaults g)))
                                   (:beat transport-clock))
                        :identity bound-identity)))
        result (cond-> result gate (assoc-in [:gates id param] gate))
        source (cond-> {:type :lfo :binding binding :held? held? :identity bound-identity}
                 (and (nil? (:error plan)) (seq (:shape-axes plan))) (assoc :shape-axes (:shape-axes plan))
                 period-beats (assoc :period-beats period-beats)
                 (and held? (:reason hold)) (assoc :hold-reason (:reason hold))
                 gate (assoc :gate (assoc (select-keys gate [:open? :gain])
                                          :variable (:variable (merge gate-defaults (:gate binding)))))
                 ;; A generator standing in for a missing signal (#886) says so wherever the source is shown.
                 (= :stand-in (get-in waveform [:source :type]))
                 (assoc :stand-in (select-keys (:source waveform) [:track-id :signal])))
        diagnostic (fn [result message]
                     (assoc-in result [:sources id param] (assoc source :error message)))]
    (if-let [error (:error plan)]
      (diagnostic result error)
      (let [result (assoc-in result [:sources id param] source)]
        (cond
          held? result
          priority? (try (sample-priority instance transport-clock private-clock (:priorities previous)
                                          sampled source result binding)
                         (catch Exception error (diagnostic result (.getMessage error))))
          :else
          (try
            (let [elapsed (when (= :launch (:phase-reference binding :launch))
                            (- (:beat private-clock) (or (:started-at-beat instance) 0.0)))
                  phase (oscillator/phase binding transport-clock elapsed (:timing-meter instance))
                  value ((:evaluate sampled) phase)
                  ;; A gated waveform rests at its :from endpoint.
                  value (if (and gate (< (:gain gate) 1.0))
                          (modulation/interpolate-value schema (:from binding) value (:gain gate))
                          value)]
              (require! (params/valid-value? schema value) "Waveform produced an invalid parameter value")
              (assoc-in result [:overrides id param] value))
            (catch Exception error (diagnostic result (.getMessage error)))))))))

(defn sample
  "Sample every bound waveform once for a frozen owner frame. previous is the
  prior frame's result (or {}); its compiled :plans are reused and its
  :priorities carry layer-priority hysteresis. :overrides holds effect parameter
  values. :priority-overrides holds integer layer priorities for the engine's
  frame-local ordering and never enters effect parameters."
  [model frame previous]
  (let [transport-clock (time/frame-clock frame)]
    (reduce-kv (fn [result _ instance]
                 (if-let [bindings (not-empty (:parameter-bindings instance))]
                   (let [private-clock (system/private-clock instance transport-clock)]
                     (reduce-kv (partial sample-one model instance transport-clock private-clock previous)
                                result bindings))
                   result))
               {:plans {} :sources {} :overrides {} :priorities {} :priority-overrides {} :gates {}} (:instances model))))

(defn- append [sources id param entry] (update-in sources [id param] (fnil conj []) entry))

(defn- running-cues [model]
  (into {} (for [instance (sort-by :order (vals (:instances model)))
                 :when (= :running (:phase instance))]
             [(:cue-id instance) (:id instance)])))

(defn- patch-sources [sources model]
  (let [routing (:routing model)]
    (if-not (:enabled? routing) sources
      (let [latest (running-cues model)]
        (reduce (fn [out {:keys [id destination source]}]
                  (let [{:keys [contributing? instance-id]} (get-in routing [:state :routes id])
                        {:keys [cue-id param]} (get-in routing [:spec :destinations destination])
                        active? (and contributing? (contains? (get-in routing [:state :last-values]) [destination instance-id]))
                        target (if active? instance-id (get latest cue-id instance-id))]
                    (if (and param (contains? (:instances model) target))
                      (append out target param (cond-> {:type :patch :route-id id :source-id source}
                                                 (not active?) (assoc :pending? true)))
                      out)))
                sources (get-in routing [:spec :routes]))))))

(defn- live-destinations [sources model {:keys [parameters] :as routing}]
  (if-not (seq parameters) sources
    (let [latest (running-cues model)]
      (reduce-kv
        (fn [out controller {:keys [disabled? cue-id instance-id param lane-note]}]
          (let [id (get latest cue-id instance-id)]
            (if (and (not disabled?) (get-in model [:instances id :definition :params param]))
              (append out id param (cond-> (assoc (dissoc routing :parameters) :type :live :controller controller)
                                     lane-note (assoc :lane-note lane-note)))
              out)))
        sources parameters))))

(defn- spatial-sources [sources model overrides]
  (reduce-kv (fn [out id fields]
               (reduce-kv (fn [out param _]
                            (let [source (get-in model [:instances id :definition :spatial-volume :sources param])]
                              (append out id param {:type :spatial :source source})))
                          out fields))
             sources (or overrides {})))

(defn- with-drawn-priorities
  "Give each random entry on a launch's layer priority the tier it drew."
  [index drawn]
  (reduce-kv (fn [result id tier]
               (if (get-in result [id priority-param])
                 (update-in result [id priority-param]
                            (fn [entries] (mapv #(cond-> % (= :random (:type %)) (assoc :priority tier)) entries)))
                 result))
             index (or drawn {})))

(defn source-index [model {:keys [sources spatial-overrides live-routing diagnostics random-priority-overrides]}]
  (let [writers (-> {} (patch-sources model) (live-destinations model live-routing))
        random (merge-with (partial merge-with into) writers
                           (with-drawn-priorities (modulation/source-index model diagnostics)
                                                  random-priority-overrides))
        waveforms (reduce-kv (fn [result id inputs]
                               (reduce-kv (fn [out param entry] (append out id param entry)) result inputs))
                             random (or sources {}))]
    (spatial-sources waveforms model spatial-overrides)))

(defn- parameter-blocks [instance]
  (for [[kind param :as path] (keys (get-in instance [:definition :blocks])) :when (= :params kind)]
    [param {:type :blocks :path path}]))

(defn- add-responses [fields responses]
  (reduce (fn [m {:keys [params id error]}]
            (let [source (cond-> {:type :response :id id} error (assoc :error error))]
              (reduce #(update %1 %2 (fnil conj []) source) m params)))
          fields responses))

(defn- priority-reading [instance entries]
  (let [base (instance-order/effective-priority instance)
        live? #(and (not (or (:held? %) (:error %) (:pending? %))) (some? (:priority %)))
        ;; A waveform tier wins over a random one, as in the frame.
        driving (or (some #(when (and (live? %) (not= :random (:type %))) %) entries)
                    (some #(when (live? %) %) entries))]
    {:base-value base :effective-value (if driving (:priority driving) base)
     :schema priority-schema :sources entries}))

(defn project [instance sources resolve-inputs responses?]
  (let [blocks (parameter-blocks instance)]
    (if (or (seq sources) responses? (seq blocks))
      (let [context (try (resolve-inputs instance)
                         (catch Exception error {:error (.getMessage error)}))
            fields (reduce (fn [m [param source]] (update m param (fnil conj []) source))
                           (add-responses sources (:response-values context)) blocks)]
        (into {} (for [[param entries] fields]
                   (if (= priority-param param)
                     [param (priority-reading instance entries)]
                     (let [error (or (:error context) (some :error (filter #(= :response (:type %)) entries)))]
                       [param (cond-> {:base-value (get-in instance [:params param])
                                       :effective-value (when-not error (get-in context [:instance :params param]))
                                       :sources entries}
                                error (assoc :error error))])))))
      {})))
