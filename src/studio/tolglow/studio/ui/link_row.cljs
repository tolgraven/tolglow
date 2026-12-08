(ns tolglow.studio.ui.link-row
  "One line per knob link, shared by the Multi-params cards and the
  + Multi-param draft: label, a shape glyph of what turning the knob does to
  the destination, and its value. Hover previews the detail; the summary is a
  disclosure button that opens it for keyboard, touch and screen readers
  (Joen asked for expand on hover, 2026-12-08)."
  (:require [afterglow.render.easing :as easing]
            [clojure.string :as str]
            [tolglow.studio.events :as events]))

(defn colour? [x] (and (vector? x) (= 3 (count x)) (every? number? x)))

(defn css-colour [[r g b]]
  (let [channel #(js/Math.round (* 255 (js/Math.pow (max 0 (min 1 %)) (/ 1 2.2))))]
    (str "rgb(" (channel r) "," (channel g) "," (channel b) ")")))

;; Shape glyph: what turning the knob does to one destination, drawn
;; against the destination's bounds, so a link that uses a sliver of its range
;; looks flat and one that sweeps it all looks steep.

(defn- clamp01 [x] (min 1 (max 0 x)))

(defn schema-type [link] (some-> (get-in link [:schema :type]) events/wire-id))

(defn- level-count
  "How many distinct steps a stepped link has, or nil when it moves smoothly.
  The projection's :steps is the server's own count; the rest covers a link
  without one."
  [{:keys [quantize range schema steps] :as link}]
  (let [[a b] range
        type (schema-type link)
        values (mapv events/wire-id (or (:values schema) (:options schema)))]
    (cond
      (and (number? steps) (> steps 1)) steps
      (= "boolean" type) 2
      (= "enum" type) (let [[i j] (map #(.indexOf values (events/wire-id %)) [a b])]
                        (when (and (>= i 0) (>= j 0)) (inc (js/Math.abs (- j i)))))
      (and (or (= "integer" type) (= "integer" (some-> quantize events/wire-id))) (every? number? [a b]))
      (inc (js/Math.round (js/Math.abs (- b a))))
      (and (map? quantize) (number? (:step quantize)) (pos? (:step quantize)) (every? number? [a b]))
      (inc (js/Math.round (/ (js/Math.abs (- b a)) (:step quantize))))
      :else nil)))

(defn- curve-spec
  "The link's curve as easing/sample takes it: a keyword, or a map whose
  :type is one."
  [{:keys [curve]}]
  (cond (map? curve) (update curve :type #(keyword (events/wire-id %)))
        curve (keyword (events/wire-id curve))
        :else :linear))

(defn link-position
  "0–1 along the link's range at knob value x: its input window, curve,
  steps and direction, as knobs/shaped and knobs/link-step resolve it."
  [link x]
  (let [[i0 i1] (map js/Number (or (:input link) [0 1]))
        t (cond (<= x i0) 0 (>= x i1) 1 :else (/ (- x i0) (- i1 i0)))
        c (clamp01 (try (easing/sample (curve-spec link) t) (catch :default _ t)))
        n (level-count link)
        c (if (and n (> n 1)) (/ (max 0 (min (dec n) (js/Math.floor (+ (* c n) 1e-9)))) (dec n)) c)]
    (if (= "down" (events/wire-id (or (:direction link) "up"))) (- 1 c) c)))

(defn- musical-time?
  "Periods read better on a log scale: 1/4 to 4 beats is a wide range."
  [schema]
  (or (= "beat-ratio" (some-> (:semantic/type schema) events/wire-id))
      (contains? #{"beats" "bars"} (some-> (:unit schema) events/wire-id))))

(defn- normalise
  "x in the destination's bounds, 0–1, or nil when the bounds are unknown."
  [schema x]
  (let [[lo hi] (:bounds schema)]
    (when (and (every? number? [x lo hi]) (> hi lo))
      (clamp01 (if (and (musical-time? schema) (pos? lo) (pos? x))
                 (/ (js/Math.log (/ x lo)) (js/Math.log (/ hi lo)))
                 (/ (- x lo) (- hi lo)))))))

(defn- bounds-span
  "Where the link's range sits in its destination's bounds, as [from to] in
  0–1, or [0 1] when the bounds are unknown or not numbers."
  [{:keys [range schema]}]
  (let [[a b] range
        span [(normalise schema a) (normalise schema b)]]
    (if (every? some? span) span [0 1])))

(defn glyph-points
  "[x y] pairs in 0–1 (y up) tracing the link from knob 0 to knob 1."
  [link samples]
  (let [[from to] (bounds-span link)]
    (mapv (fn [k] (let [x (/ k (dec samples))]
                    [x (+ from (* (- to from) (link-position link x)))]))
          (range samples))))

(def ^:private glyph-w 64)

(def ^:private glyph-h 20)

(defn- glyph-xy [[x y]] [(* x glyph-w) (- glyph-h 2 (* y (- glyph-h 4)))])

(defn colour-link? [link]
  (if-let [type (schema-type link)]
    (= "color" type)
    (let [range (:range link)] (and (seq range) (every? colour? range)))))

(defn- mix [a b t] (mapv #(+ %1 (* t (- %2 %1))) a b))

(defn glyph
  "The shape glyph of a link: an SVG line, or a gradient for a colour."
  [link sweep]
  (if (and (colour-link? link) (every? colour? (:range link)))
    ;; Stops sampled through window, curve, steps and direction, so the colour
    ;; under the tick is the one the link writes there.
    (let [[a b] (:range link)
          stops (for [k (range 9) :let [x (/ k 8)]]
                  (str (css-colour (mix a b (link-position link x))) " " (* 100 x) "%"))]
      [:span.link-glyph.link-glyph--colour
       {:aria-hidden true :style {:background (str "linear-gradient(90deg," (str/join "," stops) ")")
                                  "--sweep" (str (* 100 sweep) "%")}}
       [:span.link-glyph__tick]])
    (let [points (glyph-points link 65)
          [from to] (bounds-span link)
          ;; The dot sits on the value the server resolved, when it is a number.
          resolved (get-in link [:resolved :value])
          y-at (or (when (number? resolved) (normalise (:schema link) resolved))
                   (+ from (* (- to from) (link-position link sweep))))
          [mx my] (glyph-xy [sweep y-at])]
      [:svg.link-glyph {:aria-hidden true :viewBox (str "0 0 " glyph-w " " glyph-h) :preserveAspectRatio "none"}
       [:line.link-glyph__floor {:x1 0 :y1 (- glyph-h 2) :x2 glyph-w :y2 (- glyph-h 2)}]
       [:polyline {:points (str/join " " (map #(str/join "," (map (fn [v] (.toFixed v 2)) (glyph-xy %))) points))}]
       [:line.link-glyph__sweep {:x1 mx :y1 0 :x2 mx :y2 glyph-h}]
       ;; A zero-length round-capped line, not a circle: the glyph stretches to
       ;; the row's height (preserveAspectRatio none) and a circle would squash.
       [:line.link-glyph__dot {:x1 mx :y1 my :x2 mx :y2 my}]])))


(defn row
  "A link line. opts: :id (DOM id stem), :label, :link (a link view with
  :range :direction :curve :input :schema :steps :resolved :status), :sweep
  (knob value 0–1), :open?, :on-toggle, :value-label (the value's accessible
  name), :class (an extra class on the li), :note (a span shown at rest, for
  status that must not hide: beside the label when the row is wide, under
  it with the glyph spanning both lines when narrow). children render in the
  detail."
  [{:keys [id class label link sweep open? on-toggle value-label note]} & children]
  (let [detail-id (str id "-detail")
        note-id (str id "-note")
        {:keys [text value]} (:resolved link)
        shown (or (not-empty text) "—")]
    (cond-> [:li {:class ["link-row" class] :data-link-id (events/wire-id (:id link))
                  :data-status (events/wire-id (:status link)) :data-open open?
                  ;; A click settles the row: no hover peek until the pointer
                  ;; leaves, so unpinning under the pointer really closes it.
                  ;; data-peek is set on the element itself; Reagent never owns it.
                  :on-pointer-leave #(.removeAttribute (.-currentTarget %) "data-peek")}
             [:button.link-row__summary {:type "button" :aria-expanded open? :aria-controls detail-id
                                         :aria-describedby (when note note-id)
                                         :class (when note "link-row__summary--noted")
                                         :aria-label (str label ": " shown) :title label
                                         :on-click (fn [e]
                                                     (some-> (.closest (.-currentTarget e) ".link-row")
                                                             (.setAttribute "data-peek" "off"))
                                                     (when on-toggle (on-toggle e)))}
              [:span.link-row__label label]
              [glyph link sweep]
              [:output.link-row__value {:aria-label value-label :title shown}
               (if (and (colour-link? link) (colour? value))
                 ;; The glyph already shows the colour range; three channel
                 ;; numbers only crowd the row (they are in the title).
                 [:span.link-row__swatch {:style {:background (css-colour value)}}]
                 shown)]]]
      ;; The note sits inside the summary, so one grid lays out label, note,
      ;; glyph and value (index 2 is the summary button).
      note (update 2 conj [:span.link-row__note {:id note-id} note])
      true (conj (into [:div.link-row__detail {:id detail-id}] children)))))
