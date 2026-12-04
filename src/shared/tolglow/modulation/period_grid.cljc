(ns tolglow.modulation.period-grid
  "The shared beats × cycles choices for a waveform period.")

(def beat-columns [1 2 4 8 16 32 64 128])

(def cycle-rows [[1 4] [1 2] [1 1] [2 1] [3 1] [4 1] [6 1] [8 1]])

(defn- period-fraction [[column row]]
  (let [[cycles divisor] (cycle-rows row)]
    [(* (beat-columns column) divisor) cycles]))

(defn fraction-text [numerator denominator]
  (let [divisor (loop [a numerator b denominator]
                  (if (zero? b) a (recur b (mod a b))))
        n (quot numerator divisor)
        d (quot denominator divisor)]
    (if (= 1 d) (str n) (str n "/" d))))

(defn period-text [position]
  (let [[n d] (period-fraction position)]
    (fraction-text n d)))

#?(:clj
   (defn beats-per-cycle
     "Return the exact period in beats at [column row]."
     [position]
     (let [[n d] (period-fraction position)]
       (/ n d))))
