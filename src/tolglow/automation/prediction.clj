(ns tolglow.automation.prediction
  "Hypothetical outputs for choosing a look. Prediction owns no show or device state."
  (:require [tolglow.effects.post :as post-effects]
            [afterglow.control.model :as control]
            [tolglow.spatial :as spatial]
            [afterglow.render.frame :as render]
            [afterglow.runtime.engine :as engine]
            [afterglow.runtime.keyframes :as keyframes]
            [afterglow.time :as time]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.automation.prediction-inputs :as prediction-inputs]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.batch :as batch]
            [tolglow.effects.group-channels :as group-channels]
            [tolglow.effects.state-migration :as state-migration]
            [tolglow.modulation :as modulation]
            [tolglow.output.pause-look :as pause-look]
            [tolglow.rig.reflections :as reflections]
            [tolglow.show.position-hold :as position-hold]))

(defn- attack-ms [{:keys [envelope]} clock]
  (time/estimate-ms (time/normalize-duration (or (:attack envelope) {:ms (:attack-ms envelope 0)})
                                             (:meter clock))
                    (:bpm clock 120)))

(defn- admit-cues [model cues clock capture]
  (let [time-ms (:time-ms clock)
        initial (merge (control/new-show {:show-id (:show-id model)}) model {:time-ms time-ms})
        start-offset (if capture 0 1)]
    (binding [aim-paths/*committed-values* (if capture
                                            (aim-paths/committed-value-lookup (:output capture))
                                            aim-paths/*committed-values*)]
      (reduce (fn [[show offset] [i cue]]
                (let [launch (update (:prediction-launch cue) :params #(merge {} (:params cue) %))
                      {:keys [model ack]}
                      (spatial/apply-command show
                        {:op :cue/launch :show-id (:show-id show) :epoch (:epoch show)
                         :command-id (str "auto-prediction:" (:revision show) ":" i)
                         :source :auto-prediction :time-ms time-ms :cue-id (:id cue) :launch launch})]
                  (when (= :rejected (:status ack))
                    (throw (ex-info "Auto prediction launch rejected" {:cue-id (:id cue) :ack ack})))
                  (let [definition (if capture
                                     (get-in model [:instances (:instance-id ack) :definition])
                                     (get-in show [:registry :effects (:effect-id cue)]))]
                    [model (max offset (attack-ms definition clock))])))
              [initial start-offset] (map-indexed vector cues)))))

(defn- evaluate-sample [model patch standby-block background sample-clock sample-time
                       {:keys [params priorities output master authored-response frame-inputs compile-effect] :as capture}
                       hdr-options]
  (let [modulation-inputs (when (seq params) (modulation/middleware params))
        inputs (if (and authored-response modulation-inputs)
                 (comp authored-response modulation-inputs)
                 (or authored-response modulation-inputs))
        compile-step (fn [definition]
                       (let [step ((or compile-effect compiler/compile-effect) definition)]
                         (state-migration/attach nil definition
                           (if inputs
                             (keyframes/with-inputs step inputs {:preserve-time-invariance? true})
                             step))))
        group-levels (when capture (group-channels/frame-levels model))
        result (engine/advance (assoc model :transport sample-clock)
                               (cond-> (assoc frame-inputs :time-ms sample-time :fixtures (:fixtures patch)
                                                           :transport sample-clock)
                                 hdr-options (assoc :hdr? true)
                                 modulation-inputs (assoc :keyframe-params params)
                                 (seq priorities) (assoc ::engine/priority-overrides priorities)
                                 group-levels (assoc ::engine/opacity-factors group-levels))
                               compile-step)
        blocks (into (cond-> [] standby-block (conj standby-block) background (conj background)) (:contributions result))
        ambient (when capture (pause-look/ambient-look model))
        blocks (cond-> blocks ambient (conj (pause-look/ambient-layer (:fixtures patch) ambient)))
        links (when (and capture (seq (get-in model [:rig :edge-tracking])))
                (:links (reflections/plan (:rig model))))
        blocks (if output
                 (position-hold/with-hold patch output blocks (into #{} (map :follower) links) false)
                 blocks)
        ;; A held group blackout masks its heads in the forecast too (#479).
        options (cond-> {:master (if capture master (:master model 1))
                         :blackout? (if capture (pause-look/blackout? model) (:blackout? model false))}
                  hdr-options (assoc :hdr hdr-options)
                  output (assoc :previous-values (or (:values output) {}) :previous-compact (:compact output))
                  links (assoc :edge-tracking links)
                  (post-effects/masks? model) (assoc :blackout-ids (post-effects/blackout-ids model)))
        frame (render/resolve-contributions patch blocks options)]
    {:model (:model result) :frame frame :fault-events (:fault-events result)}))

(defn- background [model]
  (when (and (empty? (:instances model)) (seq (:assignments model)))
    {:kind :assignments :assignments (:assignments model)}))

(defn- sample-frame [model patch cues time-ms standby-block capture {:keys [hdr-options-fn]}]
  (let [clock (time/frame-clock (assoc model :time-ms time-ms))
        [prediction-model attack-offset] (admit-cues model cues clock capture)
        ;; The owner holds both effect clocks while stopped (#699). While
        ;; playing, estimate the horizon at the committed tempo.
        offset (if (and capture (false? (:playing? clock))) 0 attack-offset)
        sample-time (+ time-ms offset)
        sample-clock (cond-> (dissoc clock :time-ms)
                       (and (pos? offset) (number? (:beat clock)))
                       (update :beat + (* offset (/ (:bpm clock 120) 60000.0))))
        hdr-options (when hdr-options-fn
                      (hdr-options-fn prediction-model (assoc sample-clock :time-ms sample-time)))
        existing-ids (when capture (keys (:instances model)))
        ;; The sampled overlays belong to the revisions the owner rendered.
        prediction-model (modulation/without-reloads prediction-model existing-ids)
        capture (some-> capture
                        (update :params select-keys existing-ids)
                        (update :priorities select-keys existing-ids))
        {:keys [frame fault-events]}
        (evaluate-sample prediction-model patch standby-block (background model) sample-clock sample-time capture hdr-options)
        proposed (into #{} (map :id) cues)]
    (cond-> frame
      (some #(and (= :effect/failed (:type %)) (proposed (:cue-id %))) fault-events)
      (assoc ::failed? true))))

(defn- look-compiler [fixtures instances]
  ;; The renderer selects a composition path for native layers as a group.
  (when-not (some #(or (get-in % [:definition :layer]) (get-in % [:source :native-layer])) instances)
    (batch/look-compiler fixtures
                         (map #(engine/launch-program (:definition %) (:targets %)) instances))))

(defn- timeline-frame [model patch cues {:keys [frame-inputs priority-state gate-state] :as capture} offsets look?]
  (let [clock (time/frame-clock model)
        ticks (prediction-inputs/sample-times clock offsets)
        _ (prediction-inputs/validate-capture! model cues capture)
        [admitted] (admit-cues model cues clock capture)
        initial (modulation/without-reloads admitted (keys (:instances model)))
        inputs (assoc capture :authored-response (prediction-inputs/authored-response initial))
        evaluate (fn [model clock inputs]
                   (let [result (evaluate-sample model patch nil (background model) clock (:time-ms clock) inputs nil)]
                     (when-let [fault (some #(when (= :effect/failed (:type %)) %) (:fault-events result))]
                       (throw (ex-info "An effect failed in the copied forecast"
                                       {:code :forecast-effect-failed :cue-id (:cue-id fault)})))
                     result))
        _ (prediction-inputs/validate-instances! initial frame-inputs)
        inputs (cond-> inputs
                 look? (assoc :compile-effect (look-compiler (:fixtures patch) (vals (:instances initial)))))
        launch (prediction-inputs/launch-modulation initial clock inputs (seq cues))
        ;; Launch-beat random tiers join the captured ones; waveform tiers
        ;; (the instances with hysteresis state) still win.
        priorities (merge (:priorities inputs)
                          (apply dissoc (:random-priorities launch) (keys priority-state)))
        first-frame (assoc (evaluate (:model launch) clock (assoc inputs :params (:params launch)
                                                                  :priorities priorities))
                           ;; Gates resume mid-fade, as the owner left them.
                           :samples {:priorities priority-state :gates gate-state})]
    (:frame (reduce (fn [{:keys [model frame samples]} time-ms]
                      (let [clock (prediction-inputs/next-clock (:transport model) time-ms)
                            {:keys [model params samples]} (prediction-inputs/advance model clock inputs samples)
                            inputs (assoc inputs :output frame :params params
                                          :priorities (:priority-overrides samples))]
                        (assoc (evaluate model clock inputs) :samples samples)))
                    first-frame ticks))))

(defn frame
  "Sample the existing show and proposed launches once using the actual compiler
  and resolver. The supplied patch can be reused across a planning decision.
  Optional :hdr-options-fn receives the admitted model and sample clock and
  returns resolved HDR render settings."
  ([model patch cues time-ms] (frame model patch cues time-ms nil))
  ([model patch cues time-ms standby-block]
   (frame model patch cues time-ms standby-block nil))
  ([model patch cues time-ms standby-block options]
   (sample-frame model patch cues time-ms standby-block nil options)))

(defn- forecast-frame
  [{:keys [model resolved-param-overrides parameter-samples output status ::frame-master ::authored-response
            ::owner-inputs ::ramp-params]}
   cues {:keys [fixtures compiled]} options look?]
  (when (or (:error status) (nil? output) (nil? frame-master)
            (and (contains? options :offsets) (nil? owner-inputs)))
    (throw (ex-info "A newly rendered owner frame is required for a forecast"
                    {:code :forecast-snapshot-unavailable
                     :reason (if (:error status) :frame-render-failed :awaiting-committed-frame)})))
  (let [committed-fixtures (get-in model [:rig :fixtures] [])
        patch (or (when (identical? fixtures committed-fixtures) compiled)
                  (render/compile-patch committed-fixtures))
        capture {:params resolved-param-overrides
                 :priorities (:priority-overrides parameter-samples)
                 :output output :master frame-master}]
    (if (contains? options :offsets)
      (timeline-frame model patch cues
                      (assoc capture :frame-inputs owner-inputs :ramp-params ramp-params
                             :waveform-params (:overrides parameter-samples)
                             :spatial-params (:spatial-overrides parameter-samples)
                             :priority-state (:priorities parameter-samples)
                             :gate-state (:gates parameter-samples))
                      (:offsets options) look?)
      (sample-frame model patch cues (:time-ms model 0.0) nil
                    (assoc capture :authored-response authored-response) nil))))

(defn committed-frame
  "Forecast from one owner snapshot, holding existing revisions and their
  resolved inputs fixed. Prospective launches use their requested parameters.
  With :offsets, launch at the committed clock and advance private modulation
  and effects through those strictly increasing durations. Return the last
  forecast frame. A patch cache is used only for the snapshot's fixture vector."
  ([snapshot cues] (committed-frame snapshot cues nil))
  ([snapshot cues patch-cache] (committed-frame snapshot cues patch-cache nil))
  ([snapshot cues patch-cache options]
   (forecast-frame snapshot cues patch-cache options false)))

(defn committed-look-frame
  "Run the measured-look reader on a copy at the captured clock and offsets."
  [snapshot cues patch-cache options]
  (forecast-frame snapshot cues patch-cache (merge {:offsets []} options) true))
