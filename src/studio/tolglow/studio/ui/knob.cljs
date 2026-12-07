(ns tolglow.studio.ui.knob
  "A knob that snaps to a list of musically useful values (docs/style-guide.md
  section 11). Turning, dragging, arrow keys and the wheel move between the
  steps; Shift (held while dragging, or with an arrow key) moves in whole
  `:fine` units so odd values like 5 or 7 bars stay one gesture away, and the
  readout in the dial's centre takes any typed value. An off-step value is kept
  exactly and the next turn moves to the neighbouring step."
  (:require [reagent.core :as r]
            [tolglow.studio.numeric-display :as numeric]
            [tolglow.studio.parameter-widgets :as widgets]
            [tolglow.visualization.control-geometry :as geometry]))

(def musical-steps
  "Default step lists by duration unit."
  {"beats" [0.25 0.5 1 2 3 4 6 8 12 16 24 32]
   "bars" [1 2 4 6 8 12 16 24 32 48 64]
   "phrases" [1 2 4 8 16]
   "ms" [0 50 100 250 500 750 1000 1500 2000 3000 5000 10000]})

(def fine-steps
  "The Shift step by duration unit."
  {"beats" 1 "bars" 1 "phrases" 1 "ms" 10})

(defn position
  "The fractional index of `value` in the ascending `steps`, clamped to the
  ends: 2 is the third step, 2.5 halfway between the third and fourth."
  [steps value]
  (let [n (count steps)]
    (cond
      (or (zero? n) (not (number? value)) (js/isNaN value)) 0
      (<= value (first steps)) 0
      (>= value (peek steps)) (dec n)
      :else (let [i (dec (count (take-while #(<= % value) steps)))
                  lo (nth steps i) hi (nth steps (inc i))]
              (+ i (/ (- value lo) (- hi lo)))))))

(defn amount
  "The dial amount (0..1) of `value`."
  [steps value]
  (let [n (count steps)]
    (if (< n 2) 0 (/ (position steps value) (dec n)))))

(defn- round-to [value unit]
  (if (and unit (pos? unit)) (* unit (js/Math.round (/ value unit))) value))

(defn value-at
  "The value at dial amount `a`: the nearest step, or with `fine` a value
  between the neighbouring steps rounded to whole `fine` units."
  [steps a fine]
  (let [n (count steps)
        pos (* (max 0 (min 1 a)) (max 0 (dec n)))]
    (if (and fine (> n 1))
      (let [i (min (- n 2) (js/Math.floor pos))
            lo (nth steps i) hi (nth steps (inc i))]
        (max lo (min hi (round-to (+ lo (* (- pos i) (- hi lo))) fine))))
      (nth steps (js/Math.round pos)))))

(defn step-from
  "The step after (`dir` 1) or before (`dir` -1) `value`. An off-step value
  goes to its neighbour in that direction; a value at or past an end in that
  direction stays where it is."
  [steps value dir]
  (if (pos? dir)
    (or (first (filter #(> % value) steps)) (cljs.core/max value (peek steps)))
    (or (last (filter #(< % value) steps)) (cljs.core/min value (first steps)))))

(defn key-value
  "The value after a key press, or nil when the key does not turn the knob.
  Shift+arrow moves by `fine`, never below the first step or above `max`."
  [steps value key shift? {:keys [fine max]}]
  (let [value (if (number? value) value (first steps))
        top (or max (peek steps))
        bottom (first steps)
        ;; A value already past an end (after a unit change) may stay there.
        clamp #(cljs.core/max (cljs.core/min bottom value) (cljs.core/min (cljs.core/max top value) %))]
    (case key
      ("ArrowUp" "ArrowRight") (if (and shift? fine) (clamp (+ (round-to value fine) fine)) (step-from steps value 1))
      ("ArrowDown" "ArrowLeft") (if (and shift? fine) (clamp (- (round-to value fine) fine)) (step-from steps value -1))
      "PageUp" (step-from steps (step-from steps (step-from steps value 1) 1) 1)
      "PageDown" (step-from steps (step-from steps (step-from steps value -1) -1) -1)
      "Home" bottom
      "End" (peek steps)
      nil)))

(defn value-label
  "Compact text for a value: quarters as fractions, otherwise the number."
  [value]
  (cond
    (not (number? value)) ""
    (== value 0.25) "¼"
    (== value 0.5) "½"
    (== value 0.75) "¾"
    :else (widgets/number-label value)))

(defn- capture! [^js event]
  (when (or (= "touch" (.-pointerType event)) (= 0 (.-button event)))
    (.preventDefault event)
    (.focus (.-currentTarget event))
    (.setPointerCapture (.-currentTarget event) (.-pointerId event))
    true))

(defn- captured? [^js event] (.hasPointerCapture (.-currentTarget event) (.-pointerId event)))

(defn- release! [^js event]
  (when (captured? event) (.releasePointerCapture (.-currentTarget event) (.-pointerId event))))

(defn- dial [steps value unit]
  (let [a (amount steps value) n (count steps)]
    [:svg.step-knob__dial {:view-box "0 0 100 94" :aria-hidden true}
     (for [i (range n) :let [t (if (> n 1) (/ i (dec n)) 0)
                             [x y] (widgets/dial-point t 38) [p q] (widgets/dial-point t 44)]]
       ^{:key i} [:line.step-knob__tick {:x1 x :y1 y :x2 p :y2 q :class (when (<= t a) "step-knob__tick--reached")}])
     (when unit [:text.step-knob__unit {:x 50 :y 67 :text-anchor "middle"} unit])
     [:path.step-knob__track {:d (widgets/arc-path 0 1 32)}]
     (when (pos? a) [:path.step-knob__value {:d (widgets/arc-path 0 a 32)}])
     (let [[x y] (widgets/dial-point a 32)] [:circle.step-knob__position {:cx x :cy y :r 4.5}])]))

(defn <step-knob>
  "A stepped knob with a typed readout. Options: `:value`, `:on-change`
  (called with a number), `:steps` (ascending; default from `:unit`),
  `:unit` (\"beats\" \"bars\" \"phrases\" \"ms\"), `:fine` (the Shift step),
  `:min`/`:max` (typed-value bounds), `:label` (accessible name),
  `:entry-label` (the readout's name, default \"<label> exact value\"),
  `:id` (the readout input's id) and `:class`."
  [{:keys [value on-change steps unit fine min max label entry-label id class]}]
  (r/with-let [node (atom nil)
               latest (atom nil)
               remainder (atom 0)
               on-wheel (fn [^js event]
                          (let [{:keys [steps value on-change]} @latest
                                pixels (geometry/wheel-pixels (.-deltaX event) (.-deltaY event) (.-deltaMode event))]
                            (when (and pixels @node (.contains @node (.. @node -ownerDocument -activeElement)))
                              (.preventDefault event)
                              (let [[n carried] (geometry/wheel-steps @remainder pixels)]
                                (reset! remainder carried)
                                (when-not (zero? n)
                                  (let [next (nth (iterate #(step-from steps % (if (pos? n) 1 -1)) value)
                                                  (js/Math.abs n))]
                                    (when (not= next value) (on-change next))))))))
               attach! (fn [element]
                         (some-> @node (.removeEventListener "wheel" on-wheel))
                         (reset! node element)
                         (some-> element (.addEventListener "wheel" on-wheel #js {:passive false})))]
    (let [steps (or (seq steps) (get musical-steps unit) (get musical-steps "beats"))
          steps (vec steps)
          fine (or fine (get fine-steps unit) 1)
          _ (reset! latest {:steps steps :value value :on-change on-change})
          text (str (value-label value) (when unit (str " " unit)))
          turn! (fn [^js event]
                  (let [bounds (.getBoundingClientRect (.-currentTarget event))
                        scale (/ 100 (cljs.core/max 1 (.-width bounds)))
                        x (* scale (- (.-clientX event) (.-left bounds) (/ (.-width bounds) 2)))
                        y (* scale (- (.-clientY event) (.-top bounds) (* (.-height bounds) (/ 44 94))))]
                    (when-let [a (geometry/dial-amount x y :drag)]
                      (let [next (value-at steps a (when (.-shiftKey event) fine))]
                        (when (not= next value) (on-change next))))))]
      [:div.step-knob {:class class :ref attach!}
       [:div.step-knob__control
        {:role "slider" :tab-index 0
         :aria-label (or label "Value")
         :aria-valuemin (first steps) :aria-valuemax (or max (peek steps))
         :aria-valuenow value :aria-valuetext text
         :on-key-down (fn [^js event]
                        (when-let [next (key-value steps value (.-key event) (.-shiftKey event) {:fine fine :max max})]
                          (.preventDefault event)
                          (when (not= next value) (on-change next))))
         ;; Inside a <label>, a click would focus the readout instead.
         :on-click (fn [^js event] (.preventDefault event))
         :on-pointer-down (fn [event] (when (capture! event) (turn! event)))
         :on-pointer-move (fn [event] (when (captured? event) (turn! event)))
         :on-pointer-up release!
         :on-lost-pointer-capture release!}
        [dial steps value unit]]
       [numeric/number-input
        {:id id :type "number" :class "step-knob__entry" :step "any"
         :min min :max max :value value
         :aria-label (or entry-label (str (or label "Value") " exact value"))
         :on-change (fn [^js event]
                      (let [n (js/parseFloat (.. event -target -value))]
                        (when (and (js/isFinite n) (or (nil? min) (>= n min)) (or (nil? max) (<= n max)))
                          (on-change n))))}]])
    (finally (some-> @node (.removeEventListener "wheel" on-wheel)))))
