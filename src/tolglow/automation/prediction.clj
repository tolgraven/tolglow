(ns tolglow.automation.prediction
  "Hypothetical outputs for choosing a look. Prediction owns no show or device state."
  (:require [tolglow.effects.post :as post-effects]
            [afterglow.control.model :as control]
            [tolglow.spatial :as spatial]
            [afterglow.render.frame :as render]
            [afterglow.runtime.engine :as engine]
            [afterglow.runtime.keyframes :as keyframes]
            [afterglow.time :as time]
            [tolglow.compiler :as compiler]
            [tolglow.effects.state-migration :as state-migration]
            [tolglow.modulation :as modulation]))

(defn- sample-frame [model patch cues time-ms standby-block {:keys [params priorities] :as captured-inputs}]
  (let [clock (time/frame-clock (assoc model :time-ms time-ms))
        bpm (:bpm clock 120)
        ;; This is a same-tempo hypothetical sample for dependency planning,
        ;; never conversion of a musical runtime deadline to milliseconds.
        offset (reduce max 1
                       (map #(time/estimate-ms
                              (time/normalize-duration
                               (or (get-in model [:registry :effects (:effect-id %) :envelope :attack])
                                   {:ms (get-in model [:registry :effects (:effect-id %) :envelope :attack-ms] 0)})
                               (:meter clock)) bpm) cues))
        sample-time (+ time-ms offset)
        sample-clock (cond-> (assoc clock :time-ms sample-time)
                       (number? (:beat clock)) (update :beat + (* offset (/ bpm 60000.0))))
        prediction-model
        (reduce (fn [show [i cue]]
                  (let [launch (update (:prediction-launch cue) :params #(merge {} (:params cue) %))
                        {:keys [model ack]}
                        (spatial/apply-command show
                          {:op :cue/launch :show-id (:show-id show) :epoch (:epoch show)
                           :command-id (str "auto-prediction:" (:revision show) ":" i)
                           :source :auto-prediction :time-ms time-ms :cue-id (:id cue) :launch launch})]
                    (when (= :rejected (:status ack))
                      (throw (ex-info "Auto prediction launch rejected" {:cue-id (:id cue) :ack ack})))
                    model))
                (merge (control/new-show {:show-id (:show-id model)}) model {:time-ms time-ms})
                (map-indexed vector cues))
        existing-ids (when captured-inputs (keys (:instances model)))
        ;; Captured overlays describe the revisions that the owner actually
        ;; rendered. Pending reloads, including those deferred by a sibling's
        ;; rejection, may use different schemas or inputs on a future frame.
        prediction-model (if (seq existing-ids)
                           (modulation/without-reloads prediction-model existing-ids)
                           prediction-model)
        overrides (when (seq params) (select-keys params existing-ids))
        priorities (when (seq priorities) (select-keys priorities existing-ids))
        inputs (when (seq overrides) (modulation/middleware overrides))
        compile-step (fn [definition]
                       (let [step (compiler/compile-effect definition)]
                         (state-migration/attach nil definition
                           (if inputs
                             (keyframes/with-inputs step inputs {:preserve-time-invariance? true})
                             step))))
        result (engine/advance (assoc prediction-model :transport (dissoc sample-clock :time-ms))
                               (cond-> {:time-ms sample-time :fixtures (:fixtures patch)
                                        :transport (dissoc sample-clock :time-ms)}
                                 inputs (assoc :keyframe-params overrides)
                                 (seq priorities) (assoc ::engine/priority-overrides priorities))
                               compile-step)
        background (when (and (empty? (:instances model)) (seq (:assignments model)))
                     {:kind :assignments :assignments (:assignments model)})
        blocks (into (cond-> [] standby-block (conj standby-block) background (conj background)) (:contributions result))
        ;; A held group blackout masks its heads in the forecast too (#479).
        frame (render/resolve-contributions patch blocks (cond-> {:master (:master model 1) :blackout? (:blackout? model false)}
                                                           (post-effects/masks? model)
                                                           (assoc :blackout-ids (post-effects/blackout-ids model))))
        proposed (into #{} (map :id) cues)]
    (cond-> frame
      (some #(and (= :effect/failed (:type %)) (proposed (:cue-id %))) (:fault-events result))
      (assoc ::failed? true))))

(defn frame
  "Sample the existing show and proposed launches once using the actual compiler
  and resolver. The supplied patch can be reused across a planning decision."
  ([model patch cues time-ms] (frame model patch cues time-ms nil))
  ([model patch cues time-ms standby-block]
   (sample-frame model patch cues time-ms standby-block nil)))

(defn committed-frame
  "Forecast from one owner snapshot, holding existing revisions and their
  resolved inputs fixed. Prospective launches use their requested parameters.
  A supplied patch cache is used only for the snapshot's fixture vector."
  ([snapshot cues] (committed-frame snapshot cues nil))
  ([{:keys [model resolved-param-overrides parameter-samples]} cues {:keys [fixtures compiled]}]
   (let [committed-fixtures (get-in model [:rig :fixtures] [])
         patch (or (when (identical? fixtures committed-fixtures) compiled)
                   (render/compile-patch committed-fixtures))]
     (sample-frame model patch cues (:time-ms model 0.0) nil
                   {:params resolved-param-overrides
                    :priorities (:priority-overrides parameter-samples)}))))
