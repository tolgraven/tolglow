(ns tolglow.modulation.period-grid
  "Shared beats × cycles, width and edge slope choices for waveform editors."
  #?(:cljs (:require [tolglow.transit :as transit])))

(def beat-columns [1 2 4 8 16 32 64 128])

(def cycle-rows [[1 4] [1 2] [1 1] [2 1] [3 1] [4 1] [6 1] [8 1]])

(def shape-modes
  {:width {:input :duty :label "Pulse width" :semantic/type :duty-cycle}
   :slope {:input :slope :label "Edge slope" :semantic/type :edge-slope}})

(defn shape-axes
  "Project the normalized axes a waveform schema exposes, using the current
  authored inputs and falling back to registered defaults."
  [waveform inputs]
  (into {}
        (keep (fn [[mode {:keys [input label] semantic :semantic/type}]]
                (let [{:keys [type bounds default] :as schema} (get-in waveform [:params input])
                      [lo hi] bounds]
                  (when (and (= :number type) (number? lo) (number? hi) (== 0 lo) (== 1 hi)
                             (= semantic (get schema :semantic/type (when (= :width mode) :duty-cycle))))
                    [mode {:input input :label label :default default :value (get inputs input default)}]))))
        shape-modes))

(def ^:private shape-rows [[0 1] [1 8] [1 4] [1 3] [1 2] [2 3] [3 4] [1 1]])

(defn axis-rows [mode]
  (if (= :cycles mode) cycle-rows (when (contains? shape-modes mode) shape-rows)))

(defn- period-fraction [[column row]]
  (let [[cycles divisor] (cycle-rows row)]
    [(* (beat-columns column) divisor) cycles]))

(defn- reduced-pair [numerator denominator]
  (let [divisor (loop [a numerator b denominator]
                  (if (zero? b) a (recur b (mod a b))))]
    [(quot numerator divisor) (quot denominator divisor)]))

(defn fraction-text [numerator denominator]
  (let [[n d] (reduced-pair numerator denominator)]
    (if (= 1 d) (str n) (str n "/" d))))

(defn period-text [position]
  (let [[n d] (period-fraction position)]
    (fraction-text n d)))

(defn- exact-number [[numerator denominator]]
  #?(:clj (/ numerator denominator)
     :cljs (let [[n d] (reduced-pair numerator denominator)]
             (if (= 1 d) n (transit/->BeatFraction (str n) (str d))))))

(defn beats-per-cycle
  "Return the exact period in beats at a Beats × Cycles position."
  [position]
  (exact-number (period-fraction position)))

(def ^:private exact-third-text
  {(exact-number [1 3]) "33⅓%" (exact-number [2 3]) "66⅔%"})

(defn shape-text
  "Format an authored normalized shape value for display."
  [value]
  (or (exact-third-text value)
      (let [v #?(:clj (double value) :cljs (transit/fraction-value value))
            rounded #?(:clj (Math/round (* 10000.0 v)) :cljs (js/Math.round (* 10000.0 v)))]
        (str (if (zero? (mod rounded 100)) (quot rounded 100) (/ rounded 100.0)) "%"))))

(defn axis-text [mode row]
  (let [[n d :as pair] (nth (axis-rows mode) row)]
    (if (= :cycles mode) (fraction-text n d) (shape-text (exact-number pair)))))

(defn cell
  "Return the exact partial binding for a picker position. Shape rows choose
  one normalized input and use the selected column as one cycle's period."
  [mode [column row :as position]]
  (case mode
    :cycles {:period {:beats (beats-per-cycle position)}}
    (:width :slope) {:period {:beats (beat-columns column)}
                     :inputs {(get-in shape-modes [mode :input]) (exact-number (shape-rows row))}}))
