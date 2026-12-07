(ns tolglow.surface.period-picker
  "A surface edits an LFO against the source shown when the picker opened."
  (:require [tolglow.modulation.period-grid :as grid]))

(defn with-samples
  "Carry the committed frame's sampled LFOs with this read-only device model."
  [model sources]
  (vary-meta model assoc ::sources sources))

(defn samples
  "The sampled LFOs with-samples carried on model, or nil."
  [model]
  (::sources (meta model)))

(defn source
  "Read the live touch target's sampled identity, period and available shape axes."
  [model {:keys [instance-id param]}]
  (let [instance (get-in model [:instances instance-id])
        entry (get-in instance [:parameter-bindings param])
        {:keys [type error identity binding shape-axes]} (get-in (meta model) [::sources instance-id param])]
    (when (and (= :running (:phase instance)) entry (= :lfo type) (nil? error) identity
               (= (first identity) (:bound-at entry)))
      (cond-> {:identity identity :period (:period binding)}
        (seq shape-axes) (assoc :shape-axes shape-axes)))))

(defn command
  "Apply a period or a period and one shape axis against the captured source."
  ([target source position] (command target source :cycles position))
  ([{:keys [instance-id param]} {:keys [identity]} mode position]
   {:op :modulation-bind :instance-id instance-id :param param
    :expected-source identity :binding (grid/cell mode position)}))
