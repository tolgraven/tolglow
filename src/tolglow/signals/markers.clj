(ns tolglow.signals.markers
  "Conditions on declared waveform markers shared by sample-based displays.")

(defn enabled?
  "A marker without a condition is always enabled. `value-of` resolves each
  condition's waveform parameter, including its default if omitted."
  [marker value-of]
  (let [conditions (:when marker)]
    (or (nil? conditions)
        (and (map? conditions)
             (every? (fn [[parameter expected]]
                       (let [actual (value-of parameter)]
                         (if (and (number? actual) (number? expected))
                           (== actual expected)
                           (= actual expected))))
                     conditions)))))
