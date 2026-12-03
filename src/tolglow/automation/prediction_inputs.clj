(ns tolglow.automation.prediction-inputs
  "Input and clock handling for an owner-backed forecast timeline. All state
  advanced here belongs to the copy."
  (:require [afterglow.time :as time]
            [tolglow.composition.response :as response]
            [tolglow.compiler.video :as video]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.effects.reactive :as reactive]
            [tolglow.modulation :as modulation]
            [tolglow.registry :as registry]))

(defn- refuse! [reason path]
  (throw (ex-info "The owner forecast cannot use this input"
                  {:code :forecast-input-unsupported :reason reason :path path})))

(defn- portable! [value path]
  (when-not (registry/data? value)
    (refuse! :nonportable-value path)))

(defn capture-frame-inputs [inputs model]
  ;; Keep only values the engine read. Connection handles, cadence callbacks,
  ;; and video buffers are outside this snapshot.
  (assoc (select-keys inputs [::reactive/values])
         :resolved-variables (get inputs :resolved-variables (:variables model))))

(defn validate-capture! [model cues {:keys [frame-inputs ramp-params priority-state] :as capture}]
  (portable! cues [:cues])
  (portable! (select-keys capture [:params :priorities]) [:overrides])
  (portable! frame-inputs [:frame-inputs])
  (portable! ramp-params [:ramp-params])
  (portable! priority-state [:parameter-samples :priorities])
  (doseq [key [:modulation :waveforms :audio-lfos :responses]]
    (portable! (get model key) [key])))

(defn validate-instances! [model owner-inputs]
  (doseq [[id {:keys [definition] :as instance}] (:instances model)]
    (let [path [:instances id]
          bound-inputs (get-in definition [:reactive :inputs])
          captured (::reactive/values owner-inputs)]
      (portable! (select-keys instance [:definition :params :state :system :parameter-bindings]) path)
      (when (or (:shader definition) (:spatial-volume definition) (get-in definition [:reactive :transition])
                (some (comp video/video-output? :value) (registry/output-entries (:outputs definition))))
        (refuse! :uncaptured-effect-input (conj path :definition)))
      (when-not (every? #(contains? captured %) (vals bound-inputs))
        (refuse! :missing-reactive-sample (conj path :definition :reactive))))))

(defn authored-response [model]
  ;; Compile only the checked declarations, without retaining an owner closure.
  (when-let [enabled (not-empty (filterv #(not= false (:enabled? %)) (:responses model)))]
    (response/compile-middleware enabled)))

(defn sample-times [{:keys [time-ms bpm meter playing?]} offsets]
  (when-not (and (vector? offsets) (<= (count offsets) 512)
                 (every? #(empty? (time/validate-duration %)) offsets))
    (throw (ex-info "Forecast offsets must be a vector of at most 512 valid durations"
                    {:code :invalid-forecast-offsets})))
  (let [ticks (mapv #(+ time-ms (time/estimate-ms (time/normalize-duration % meter) bpm)) offsets)]
    (when-not (and (every? time/finite-number? ticks) (apply < time-ms ticks))
      (throw (ex-info "Forecast offsets must increase strictly after the committed clock"
                      {:code :invalid-forecast-offsets})))
    (when (and (seq ticks) (false? playing?))
      (throw (ex-info "The transport must be playing to forecast future ticks"
                      {:code :forecast-transport-stopped})))
    ticks))

(defn next-clock [{:keys [time-ms beat bpm] :as clock} next-ms]
  (assoc clock :time-ms next-ms :beat (+ beat (* (- next-ms time-ms) (/ bpm 60000.0)))))

(defn advance [model clock ramp-params previous]
  (let [model (assoc model :transport clock)
        reading (modulation/with-frame-params model ramp-params nil)
        samples (parameter-sources/sample reading clock previous)
        random (modulation/advance (:modulation model) reading clock)]
    {:model (assoc model :modulation (:state random))
     :params (merge-with merge ramp-params (:overrides random) (:overrides samples))
     :samples samples}))
