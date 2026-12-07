(ns tolglow.automation.palette-fit
  "Whether colours fit a palette, by hue in OKLCH (#827).

  Colours are linear RGB triples in [0,1], as palettes, colour parameters and
  emitted output already are. A colour with almost no chroma (white, greys,
  black) has no meaningful hue: it fits a palette that holds a neutral entry.
  A chromatic colour fits when its hue is within the tolerance of a chromatic
  palette entry. Pure functions; no show state.")

(def default-tolerance-deg
  "Hue tolerance in OKLCH degrees (docs/research/native-agent/orchestration.md)."
  30.0)

(def neutral-chroma
  "OKLCH chroma under which a colour counts as neutral. White and greys are 0,
  a warm white like [0.96 0.96 0.92] about 0.006; a pale pink like
  [1.0 0.8 0.8] (about 0.026) still has a hue."
  0.02)

(defn rgb?
  "A linear RGB triple of finite numbers within [0,1]."
  [x]
  (and (sequential? x) (= 3 (count x))
       (every? #(and (number? %) (Double/isFinite (double %)) (<= 0.0 (double %) 1.0)) x)))

(defn oklch
  "[L C h-degrees] of a linear RGB colour (Björn Ottosson's OKLab)."
  [[r g b]]
  (let [cbrt #(Math/cbrt (double %))
        l (cbrt (+ (* 0.4122214708 r) (* 0.5363325363 g) (* 0.0514459929 b)))
        m (cbrt (+ (* 0.2119034982 r) (* 0.6806995451 g) (* 0.1073969566 b)))
        s (cbrt (+ (* 0.0883024619 r) (* 0.2817188376 g) (* 0.6299787005 b)))
        L (+ (* 0.2104542553 l) (* 0.7936177850 m) (* -0.0040720468 s))
        a (+ (* 1.9779984951 l) (* -2.4285922050 m) (* 0.4505937099 s))
        bb (+ (* 0.0259040371 l) (* 0.7827717662 m) (* -0.8086757660 s))
        h (Math/toDegrees (Math/atan2 bb a))]
    [L (Math/hypot a bb) (if (neg? h) (+ h 360.0) h)]))

(defn neutral? [color] (< (second (oklch color)) neutral-chroma))

(defn hue-distance
  "Shortest distance between two hues in degrees, in [0,180]."
  [a b]
  (let [d (mod (Math/abs (- (double a) (double b))) 360.0)]
    (if (> d 180.0) (- 360.0 d) d)))

(defn palette-colors
  "The colours of a palette as linear RGB triples. Takes an auto palette
  ([{:color [r g b] :weight w}]), a personality palette (colours, {:split
  [...]}, {:gradient [{:color ...}]}) or plain triples. Unreadable entries
  are left out."
  [palette]
  (vec (mapcat (fn [entry]
                 (cond (rgb? entry) [(vec entry)]
                       (rgb? (:color entry)) [(vec (:color entry))]
                       (:split entry) (filter rgb? (:split entry))
                       (:gradient entry) (filter rgb? (map :color (:gradient entry)))
                       :else []))
               palette)))

(defn distance
  "How far colour lies outside the palette, in hue degrees: 0 when it fits,
  180 when nothing in the palette can take it (a chromatic colour against an
  all-neutral palette, or a neutral against an all-chromatic one). nil for an
  empty palette, which constrains nothing."
  [palette-rgb color]
  (when (seq palette-rgb)
    (let [neutrals (filter neutral? palette-rgb)
          chromatic (remove neutral? palette-rgb)]
      (if (neutral? color)
        (if (seq neutrals) 0.0 180.0)
        (if (seq chromatic)
          (let [h (nth (oklch color) 2)]
            (reduce min (map #(hue-distance h (nth (oklch %) 2)) chromatic)))
          180.0)))))

(defn fits?
  "Does colour fit the palette within tolerance-deg? An empty palette takes anything."
  ([palette-rgb color] (fits? palette-rgb color default-tolerance-deg))
  ([palette-rgb color tolerance-deg]
   (let [d (distance palette-rgb color)]
     (or (nil? d) (<= d (double tolerance-deg))))))

(defn fit-score
  "Share of colours that fit, in [0,1]: 1.0 when there are none to judge or
  the palette is empty."
  ([palette-rgb colors] (fit-score palette-rgb colors default-tolerance-deg))
  ([palette-rgb colors tolerance-deg]
   (if (or (empty? colors) (empty? palette-rgb))
     1.0
     (/ (double (count (filter #(fits? palette-rgb % tolerance-deg) colors))) (count colors)))))
