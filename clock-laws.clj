(require '[clojure.pprint :as pprint]
         '[clojure.test :as test]
         '[tolglow.audio.drift :as drift]
         '[tolglow.audio.drift-test])

(def rate 48000.0)
(def frames 480)
(def block-ms (/ (* frames 1000.0) rate))

(defn step-observations [step-ms]
  (let [settled (reduce #(drift/observe %1 (* %2 block-ms) 4.0)
                        (drift/new-tracker rate frames) (range 1 6001))
        next (drift/observe settled (* 6001 block-ms) (+ 4.0 step-ms))
        step-samples (* (/ rate 1000.0) (- (:correction-ms next) (:correction-ms settled)))]
    {:starting-latency-ms 4.0
     :next-delay-ms (+ 4.0 step-ms)
     :state (:state next) :valid? (drift/valid? next)
     :correction-step-samples step-samples
     :half-sample-contiguous? (<= (Math/abs step-samples) 0.5)
     :block-end-before-arrival-ms (- (+ 4.0 step-ms) (:correction-ms next))
     :clamped? (pos? (:clamps next))}))

(defn quantised [clock]
  (let [true-ppm 50.0
        speed (+ 1.0 (* 1.0e-6 true-ppm))
        period-ms (/ 512000.0 rate)
        quantum (case clock :host period-ms :device (/ period-ms speed) :none nil)]
    (loop [i 1 tracker (drift/new-tracker rate frames) settled-error-ms 0.0]
      (if (> i 12000)
        {:period-clock clock :true-ppm true-ppm :period-ms quantum
         :measured-ppm (:ppm tracker) :state (:state tracker)
         :max-settled-error-ms settled-error-ms}
        (let [nominal (* i block-ms)
              real (/ nominal speed)
              arrival (if quantum (+ 3.0 (* quantum (Math/ceil (/ real quantum)))) (+ real 3.0))
              next (drift/observe tracker nominal (- arrival nominal))
              error (Math/abs (- (+ nominal (:correction-ms next)) real))]
          (recur (inc i) next (if (>= i 3000) (max settled-error-ms error) settled-error-ms)))))))

(let [[out] *command-line-args*
      results {:normal-slew (step-observations 0.0)
               :arrival-clamp (step-observations -3.95)
               :delivery-periods (mapv quantised [:none :device :host])}
      tests (test/run-tests 'tolglow.audio.drift-test)]
  (spit out (with-out-str (pprint/pprint (assoc results :archive-tests tests))))
  (assert (zero? (+ (:fail tests) (:error tests))))
  (assert (true? (get-in results [:arrival-clamp :valid?])))
  (assert (false? (get-in results [:arrival-clamp :half-sample-contiguous?]))))
