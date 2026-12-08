(ns tolglow.studio.ui.knob
  "A knob that snaps to a list of musically useful values (docs/style-guide.md
  section 11). Turning, dragging, arrow keys and the wheel move between the
  steps; Shift (held while dragging, or with an arrow key) moves in whole
  `:fine` units so odd values like 5 or 7 bars stay one gesture away, and the
  readout in the dial's centre takes any typed value, decimal or a fraction
  such as 1/3. An off-step value is kept exactly and the next turn moves to
  the neighbouring step. Tapping the readout selects its text so typing
  replaces it; tapping it again before typing resets the knob to its default,
  as does a force click (Safari and the Mac app). Pressing and holding the
  readout jumps to a random step."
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

(defn fraction-parts
  "`[numerator denominator]` for a positive value below 64 that is a whole
  number of 64ths or less (triplets included), smallest denominator first."
  [x]
  (when (and (number? x) (js/isFinite x) (pos? x) (< x 64))
    (some (fn [d]
            (let [n (js/Math.round (* x d))]
              (when (and (pos? n) (< (js/Math.abs (- (* x d) n)) 1e-9)) [n d])))
          (range 1 65))))

(def ^:private musical-denominators #{2 3 4 6 8 12 16 24 32 48 64})

(def ^:private triplet-denominators #{3 6 12 24 48})

(defn amount-text
  "Readout text: \"1/3\" or \"3/8\" for musical fractions below one and for
  triplets (\"4/3\"), otherwise the number (\"1.5\"). Milliseconds are
  never fractions."
  ([x] (amount-text x nil))
  ([x unit]
   (if-not (number? x)
     ""
     (let [[n d] (when-not (= "ms" unit) (fraction-parts x))]
       (if (and (musical-denominators d) (or (< x 1) (triplet-denominators d)))
         (str n "/" d)
         (numeric/number-label x))))))

(defn parse-amount
  "The number in typed text: a decimal (\"0.5\", \".5\") or a fraction
  (\"1/3\"); nil for anything else."
  [s]
  (let [s (.trim (str s))]
    (if-let [[_ top bottom] (re-matches #"(\d+(?:\.\d+)?)\s*/\s*(\d+(?:\.\d+)?)" s)]
      (let [d (js/Number bottom) n (/ (js/Number top) d)] (when (and (pos? d) (js/isFinite n)) n))
      (when (re-matches #"\d*\.?\d+" s) (let [n (js/Number s)] (when (js/isFinite n) n))))))

(defn number-value
  "A musical amount as a number: numbers, typed text, or a
  `{:numerator :denominator}` fraction; nil otherwise."
  [v]
  (cond
    (number? v) v
    (string? v) (parse-amount v)
    (and (some? (:numerator v)) (some? (:denominator v)))
    (let [d (js/Number (:denominator v))] (when (pos? d) (/ (js/Number (:numerator v)) d)))
    :else nil))

(def ^:private glyphs
  {"1/4" "¼" "1/2" "½" "3/4" "¾" "1/3" "⅓" "2/3" "⅔" "1/8" "⅛" "3/8" "⅜" "5/8" "⅝" "7/8" "⅞"
   "1/6" "⅙" "5/6" "⅚"})

(defn value-label
  "Compact text for a value: common fractions as glyphs, otherwise the readout text."
  [value]
  (let [text (amount-text value)] (get glyphs text text)))

(defn default-value
  "The value a second tap on the readout resets to: `default` when given,
  else 0 when it is a step, else 1 when it is a step, else the first step."
  [steps default]
  (cond
    (number? default) default
    (some zero? steps) 0
    (some #(= 1 %) steps) 1
    :else (first steps)))

(def ^:private hold-ms
  "How long a still press on the readout lasts before it randomizes."
  500)

(def ^:private tap-slop
  "How far (CSS pixels) a pointer may travel and still count as a tap, so a
  drag that selects part of the text never resets."
  8)

(defn- select-all! [^js input]
  (when (and input (= input (.. input -ownerDocument -activeElement)))
    (.setSelectionRange input 0 (.. input -value -length))))

(defn- select-all-after-click!
  "Select now and again once the click's default action has run: pressing
  inside an existing selection collapses it to a caret after the click."
  [input]
  (select-all! input)
  (js/setTimeout #(select-all! input) 0))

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
  "A stepped knob with a typed readout. Options: `:value` (a number, text or
  fraction), `:on-change` (called with the number and its text: what was typed,
  or the readout text for a turn, so a consumer can store typed precision),
  `:steps` (ascending; default from `:unit`),
  `:unit` (\"beats\" \"bars\" \"phrases\" \"ms\"), `:fine` (the Shift step),
  `:min`/`:max` (typed-value bounds; an empty entry means `:min` when that is
  0 or less), `:positive?` (typed values must be above 0), `:default` (what a second tap
  on the readout or a force click resets to; see `default-value`), `:disabled?`, `:label` (accessible name),
  `:entry-label` (the readout's name, default \"<label> exact value\"),
  `:decimal?` (the readout shows decimals, never fractions: for levels and
  other plain numbers), `:id` (the readout input's id) and `:class`."
  [{:keys [value on-change steps unit fine min max positive? default disabled? label entry-label decimal? id class]}]
  (r/with-let [node (atom nil)
               latest (atom nil)
               draft (r/atom nil)
               remainder (atom 0)
               ;; Readout taps: where the press started, and {:value v} for
               ;; the value a select-tap left selected ({:typed? true} once
               ;; something is typed). Only a tap while that value is still
               ;; the knob's resets; focusing from the keyboard or another
               ;; window, or a turn, means the next tap selects instead.
               press (atom nil)
               armed (atom nil)
               ;; A pending press-and-hold, and whether the click that ends a
               ;; hold or force click is already handled.
               hold (atom nil)
               swallow-click? (atom false)
               ;; After a force click on the dial, the rest of that press
               ;; must not turn the knob away from the reset.
               turn-locked? (atom false)
               cancel-hold! (fn [] (some-> @hold js/clearTimeout) (reset! hold nil))
               ;; WebKit force click: stop macOS Look Up, reset instead.
               on-force-will-begin (fn [^js event] (.preventDefault event))
               on-force-down (fn [^js event]
                               (when-let [force-reset! (:force-reset! @latest)]
                                 (.preventDefault event)
                                 (force-reset! (.-target event))))
               on-wheel (fn [^js event]
                          (let [{:keys [steps value emit! blocked?]} @latest
                                pixels (geometry/wheel-pixels (.-deltaX event) (.-deltaY event) (.-deltaMode event))]
                            (when (and pixels @node (not (blocked?)) (.contains @node (.. @node -ownerDocument -activeElement)))
                              (.preventDefault event)
                              ;; A turn means the next readout tap selects.
                              (reset! armed nil)
                              (let [[n carried] (geometry/wheel-steps @remainder pixels)]
                                (reset! remainder carried)
                                (when-not (zero? n)
                                  (let [next (nth (iterate #(step-from steps % (if (pos? n) 1 -1)) value)
                                                  (js/Math.abs n))]
                                    (when (not= next value) (emit! next))))))))
               listeners [["wheel" on-wheel] ["webkitmouseforcewillbegin" on-force-will-begin]
                          ["webkitmouseforcedown" on-force-down]]
               attach! (fn [element]
                         (when-let [old @node] (doseq [[t f] listeners] (.removeEventListener old t f)))
                         (reset! node element)
                         (when element (doseq [[t f] listeners] (.addEventListener element t f #js {:passive false}))))]
    (let [value (number-value value)
          steps (or (seq steps) (get musical-steps unit) (get musical-steps "beats"))
          steps (vec steps)
          fine (or fine (get fine-steps unit) 1)
          text-of (fn [n] (if decimal? (numeric/number-label n) (amount-text n unit)))
          ;; A disabled <fieldset> disables the readout but not the slider div.
          blocked? (fn [] (boolean (or disabled? (some-> @node (.closest "fieldset:disabled")))))
          emit! (fn [n] (when-not (blocked?) (on-change n (text-of n))))
          text (str (if decimal? (text-of value) (value-label value)) (when unit (str " " unit)))
          ;; A typed draft shows only while the value is still the one it set,
          ;; so a turn or an outside change while focused replaces it.
          {draft-text :text draft-value :value} @draft
          shown (if (and draft-text (= draft-value value)) draft-text (text-of value))
          accepts? (fn [n] (boolean (and (number? n) (or (nil? min) (>= n min)) (or (nil? max) (<= n max)) (or (not positive?) (pos? n)))))
          entry (fn [] (some-> @node (.querySelector ".step-knob__entry")))
          ;; Move to `n` as if typed: the readout shows it, selected when
          ;; focused, and a further tap resets.
          jump! (fn [n]
                  (let [input (entry)]
                    (some-> input (.setCustomValidity ""))
                    (reset! draft {:text (text-of n) :value n})
                    (reset! armed {:value n})
                    (when (not= n value) (emit! n))
                    (when input
                      (select-all-after-click! input)
                      ;; The new text lands on the next render; select it then.
                      (r/after-render #(select-all! input)))))
          reset-to-default! (fn []
                              (let [d (default-value steps default)]
                                (when (and (accepts? d) (not (blocked?))) (jump! d) true)))
          randomize! (fn []
                       (let [choices (filterv #(and (accepts? %) (not= % value)) steps)]
                         (when (and (seq choices) (not (blocked?))) (jump! (rand-nth choices)))))
          _ (reset! latest {:steps steps :value value :emit! emit! :blocked? blocked?
                            :force-reset! (fn [target]
                                            (cancel-hold!)
                                            ;; The click that ends a force click on the readout is done.
                                            (if (= target (entry)) (reset! swallow-click? true) (reset! turn-locked? true))
                                            (reset-to-default!))
                            :randomize! randomize!})
          turn! (fn [^js event]
                  (let [bounds (.getBoundingClientRect (.-currentTarget event))
                        scale (/ 100 (cljs.core/max 1 (.-width bounds)))
                        x (* scale (- (.-clientX event) (.-left bounds) (/ (.-width bounds) 2)))
                        y (* scale (- (.-clientY event) (.-top bounds) (* (.-height bounds) (/ 44 94))))]
                    (when-let [a (geometry/dial-amount x y :drag)]
                      (let [next (value-at steps a (when (.-shiftKey event) fine))]
                        (when (not= next value) (emit! next))))))]
      [:div.step-knob {:class [class (when disabled? "step-knob--disabled")] :ref attach!}
       [:div.step-knob__control
        {:role "slider" :tab-index (if disabled? -1 0) :aria-disabled (when disabled? true)
         :aria-label (or label "Value")
         :aria-valuemin (first steps) :aria-valuemax (or max (peek steps))
         :aria-valuenow value :aria-valuetext text
         :on-key-down (fn [^js event]
                        (when-let [next (and (not (blocked?)) (key-value steps value (.-key event) (.-shiftKey event) {:fine fine :max max}))]
                          (.preventDefault event)
                          (when (not= next value) (emit! next))))
         ;; Inside a <label>, a click would focus the readout instead.
         :on-click (fn [^js event] (.preventDefault event))
         :on-pointer-down (fn [event]
                            (reset! turn-locked? false)
                            (when (and (not (blocked?)) (capture! event)) (turn! event)))
         :on-pointer-move (fn [event] (when (and (captured? event) (not @turn-locked?)) (turn! event)))
         :on-pointer-up (fn [event] (reset! turn-locked? false) (release! event))
         :on-lost-pointer-capture release!}
        [dial steps value unit]]
       [:input
        {:id id :type "text" :class "step-knob__entry" :auto-complete "off" :spell-check false :disabled disabled?
         :input-mode (when (or (every? integer? steps) (and decimal? (not (neg? (or min 0))))) "decimal")
         :value shown
         :data-chars (cljs.core/min 5 (cljs.core/max 2 (count shown)))
         :aria-label (or entry-label (str (or label "Value") " exact value"))
         :on-focus (fn [^js event]
                     (reset! armed nil)
                     (reset! draft {:text (text-of value) :value value})
                     (select-all! (.-target event)))
         :on-pointer-down (fn [^js event]
                            (reset! press {:x (.-clientX event) :y (.-clientY event) :touch? (= "touch" (.-pointerType event))})
                            (reset! swallow-click? false)
                            (cancel-hold!)
                            ;; Ctrl-click on a Mac opens the context menu instead.
                            (when (or (= "touch" (.-pointerType event)) (and (= 0 (.-button event)) (not (.-ctrlKey event))))
                              (reset! hold (js/setTimeout (fn []
                                                            (reset! hold nil)
                                                            (reset! swallow-click? true)
                                                            ;; This render's closure may be 500 ms old.
                                                            (some-> @latest :randomize! (apply [])))
                                                          hold-ms))))
         :on-pointer-move (fn [^js event]
                            (when-let [{:keys [x y]} (and @hold @press)]
                              (when (> (js/Math.hypot (- (.-clientX event) x) (- (.-clientY event) y)) tap-slop) (cancel-hold!))))
         :on-pointer-up cancel-hold!
         :on-pointer-cancel cancel-hold!
         :on-pointer-leave cancel-hold!
         ;; A touch long press opens the context menu (Android, from 400 ms)
         ;; unless the hold has it; any other context menu ends the hold.
         :on-context-menu (fn [^js event]
                            (if (or @swallow-click? (and @hold (:touch? @press)))
                              (.preventDefault event)
                              (cancel-hold!)))
         ;; The first tap selects the text so typing replaces it (a click
         ;; would otherwise drop the caret where it landed); a second tap
         ;; before any typing or turn (a double-click included, as on a
         ;; hardware-style knob) resets to the default and selects that.
         :on-click (fn [^js event]
                     (let [input (.-currentTarget event)
                           {:keys [x y]} @press
                           ;; A <label> click forwarded to the readout has detail 0.
                           tap? (and x (pos? (.-detail event)) (<= (js/Math.hypot (- (.-clientX event) x) (- (.-clientY event) y)) tap-slop))]
                       (reset! press nil)
                       (cond
                         ;; A hold or force click already acted.
                         @swallow-click? (do (reset! swallow-click? false) (select-all-after-click! input))
                         ;; After typing, a tap only places the caret.
                         (or (not tap?) (:typed? @armed)) nil
                         (and @armed (= (:value @armed) value)) (or (reset-to-default!) (select-all-after-click! input))
                         :else (do (reset! armed {:value value}) (select-all-after-click! input)))))
         ;; Leaving the field reverts invalid text, so clear its error too:
         ;; a stale one would block the surrounding form's submit.
         :on-blur (fn [^js event] (.setCustomValidity (.-target event) "") (reset! draft nil) (reset! press nil) (reset! armed nil) (cancel-hold!))
         :on-key-down (fn [^js event]
                        (case (.-key event)
                          "Enter" (do (.preventDefault event) (.blur (.-target event)))
                          "Tab" nil
                          ;; Caret keys and the like count as editing: the next tap places the caret.
                          (reset! armed {:typed? true})))
         :on-change (fn [^js event]
                      (let [typed (.. event -target -value)
                            trimmed (.replace typed (js/RegExp. "\\s+" "g") "")
                            n (cond
                                (and (= "" trimmed) (some? min) (<= min 0)) min
                                ;; A minus sign only where the range goes below zero.
                                (and (some? min) (neg? min) (.startsWith trimmed "-")) (some-> (parse-amount (subs trimmed 1)) -)
                                :else (parse-amount trimmed))
                            ok? (accepts? n)]
                        (reset! armed {:typed? true})
                        (reset! draft {:text typed :value (if ok? n value)})
                        (.setCustomValidity (.-target event) (if ok? "" "Enter a number or fraction in range"))
                        (when ok? (on-change n (if (= "" trimmed) (text-of n) trimmed)))))}]])
    (finally
      (cancel-hold!)
      (when-let [old @node] (doseq [[t f] listeners] (.removeEventListener old t f))))))
