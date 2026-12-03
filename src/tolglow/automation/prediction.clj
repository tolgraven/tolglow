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
            [tolglow.compiler :as compiler]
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

(defn- sample-frame [model patch cues time-ms standby-block
                     {:keys [params priorities output master authored-response] :as capture}
                     {:keys [hdr-options-fn]}]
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
        ;; Captured overlays describe the revisions that the owner actually
        ;; rendered. Pending reloads, including those deferred by a sibling's
        ;; rejection, may use different schemas or inputs on a future frame.
        prediction-model (if (seq existing-ids)
                           (modulation/without-reloads prediction-model existing-ids)
                           prediction-model)
        overrides (when (seq params) (select-keys params existing-ids))
        priorities (when (seq priorities) (select-keys priorities existing-ids))
        modulation-inputs (when (seq overrides) (modulation/middleware overrides))
        inputs (if (and authored-response modulation-inputs)
                 (comp authored-response modulation-inputs)
                 (or authored-response modulation-inputs))
        compile-step (fn [definition]
                       (let [step (compiler/compile-effect definition)]
                         (state-migration/attach nil definition
                           (if inputs
                             (keyframes/with-inputs step inputs {:preserve-time-invariance? true})
                             step))))
        group-levels (when capture (group-channels/frame-levels prediction-model))
        result (engine/advance (assoc prediction-model :transport sample-clock)
                               (cond-> {:time-ms sample-time :fixtures (:fixtures patch) :transport sample-clock}
                                 hdr-options (assoc :hdr? true)
                                 modulation-inputs (assoc :keyframe-params overrides)
                                 (seq priorities) (assoc ::engine/priority-overrides priorities)
                                 group-levels (assoc ::engine/opacity-factors group-levels))
                               compile-step)
        background (when (and (empty? (:instances model)) (seq (:assignments model)))
                     {:kind :assignments :assignments (:assignments model)})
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
        frame (render/resolve-contributions patch blocks options)
        proposed (into #{} (map :id) cues)]
    (cond-> frame
      (some #(and (= :effect/failed (:type %)) (proposed (:cue-id %))) (:fault-events result))
      (assoc ::failed? true))))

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

(defn committed-frame
  "Forecast from one owner snapshot, holding existing revisions and their
  resolved inputs fixed. Prospective launches use their requested parameters.
  A supplied patch cache is used only for the snapshot's fixture vector."
  ([snapshot cues] (committed-frame snapshot cues nil))
  ([{:keys [model resolved-param-overrides parameter-samples output status ::frame-master ::authored-response]}
    cues {:keys [fixtures compiled]}]
   (when (or (:error status) (nil? output) (nil? frame-master))
     (throw (ex-info "A newly rendered owner frame is required for a forecast"
                     {:code :forecast-snapshot-unavailable
                      :reason (if (:error status) :frame-render-failed :awaiting-committed-frame)})))
   (let [committed-fixtures (get-in model [:rig :fixtures] [])
         patch (or (when (identical? fixtures committed-fixtures) compiled)
                   (render/compile-patch committed-fixtures))]
     (sample-frame model patch cues (:time-ms model 0.0) nil
                   {:params resolved-param-overrides
                    :priorities (:priority-overrides parameter-samples)
                    :authored-response authored-response
                    :output output :master frame-master}
                   nil))))
