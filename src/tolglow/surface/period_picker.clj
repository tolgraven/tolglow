(ns tolglow.surface.period-picker
  "A surface edits an LFO period against the source shown when the picker opened."
  (:require [tolglow.modulation.period-grid :as grid]))

(defn with-samples
  "Carry the committed frame's sampled LFOs with this read-only device model."
  [model sources]
  (vary-meta model assoc ::sources sources))

(defn source
  "Read the live touch target's sampled identity and exact authored period."
  [model {:keys [instance-id param]}]
  (let [instance (get-in model [:instances instance-id])
        entry (get-in instance [:parameter-bindings param])
        {:keys [type error identity binding]} (get-in (meta model) [::sources instance-id param])]
    (when (and (= :running (:phase instance)) entry (= :lfo type) (nil? error) identity
               (= (first identity) (:bound-at entry)))
      {:identity identity :period (:period binding)})))

(defn command
  "Set just the period, using the source identity captured with the touch target."
  [{:keys [instance-id param]} {:keys [identity]} position]
  {:op :modulation-bind :instance-id instance-id :param param
   :expected-source identity :binding {:period {:beats (grid/beats-per-cycle position)}}})
