(ns tolglow.rig.signal-substitute
  "Recalibrating a substitute signal (#886). When a translation rebinds a
  route from a signal the venue lacks to one of the same meaning (a kick stem
  to the mix's kick band), the substitute has its own scale and noise floor.
  The route's source range is fitted again by matching recorded percentiles
  of the two signals over the same passage, and the source's confidence floor
  by matching the share of recorded confidences it refuses,
  so the destination sees about the distribution it saw before. Smoothing is
  kept: it is the route's musical response, not a property of the signal.
  `distance` is the check: the earth mover's distance between two destination
  distributions, normalised to the destination range.

    (recalibrate route original-values substitute-values)
    (distance route original-values route' substitute-values)"
  (:require [tolglow.integrations.patch :as patch]))

(def matched-percentiles
  "The percentile pairs a recalibrated source range lines up, tried in order.
  The first is inside the extremes, so a stray peak or dropout does not set
  the scale; a sparse signal (a trigger resting at zero most of the time) has
  no spread there and falls back to wider pairs."
  [[0.05 0.95] [0.0 0.99] [0.0 1.0]])

(defn quantile
  "The q quantile (0–1) of a non-empty sorted vector, linearly interpolated."
  [sorted q]
  (let [n (count sorted)
        position (* q (dec n))
        below (long (Math/floor position))
        above (min (dec n) (inc below))
        t (- position below)]
    (+ (* (- 1.0 t) (double (nth sorted below))) (* t (double (nth sorted above))))))

(defn- finite-sorted [xs]
  (vec (sort (filter #(and (number? %) (Double/isFinite (double %))) xs))))

(defn source-range
  "The source range [low high] a substitute needs so that its matched
  percentiles land where the original's did inside the original source range
  [a b], using the first pair of matched-percentiles where both signals have
  spread. nil when one of them is constant, so there is nothing to match."
  [[a b] original substitute]
  (let [xs (finite-sorted original) ys (finite-sorted substitute)
        width (- (double b) (double a))]
    (when (and (seq xs) (seq ys))
      (some (fn [[p q]]
              (let [x1 (quantile xs p) x2 (quantile xs q) y1 (quantile ys p) y2 (quantile ys q)
                    f1 (/ (- x1 a) width) f2 (/ (- x2 a) width)]
                (when (and (> (- x2 x1) 1.0e-9) (> (- y2 y1) 1.0e-9))
                  ;; y1 sits at fraction f1 and y2 at f2 of the new range [c d].
                  (let [d-c (/ (- y2 y1) (- f2 f1))
                        c (- y1 (* f1 d-c))]
                    [c (+ c d-c)]))))
            matched-percentiles))))

(defn confidence-floor
  "A substitute source's :min-confidence that refuses the same share of its
  recorded confidences as min-confidence refused of the original's (patch
  passes a sample whose confidence is >= the floor). original and substitute
  are confidence series (0–1), not signal values. Tied confidences pass or
  fail together, so the share is matched as closely as the ties allow; when
  the original refused everything, the floor sits just above the substitute's
  highest confidence (at most 1)."
  [min-confidence original substitute]
  (let [xs (finite-sorted original) ys (finite-sorted substitute)]
    (if (and (seq xs) (seq ys) (pos? min-confidence))
      (let [refused (count (take-while #(< % min-confidence) xs))]
        (if (= refused (count xs))
          (min 1.0 (Math/nextUp (double (peek ys))))
          (max 0.0 (min 1.0 (quantile ys (/ (double refused) (count xs)))))))
      min-confidence)))

(defn recalibrate
  "route (a validated patch route, with :source-range) with its source range
  fitted to the substitute signal's recorded values over the same passage as
  the original's. A route whose signals have no spread to match is returned
  unchanged; `source-range` tells the two apart."
  [route original substitute]
  (if-let [range (source-range (:source-range route) original substitute)]
    (assoc route :source-range range)
    route))

(defn destination-values
  "What route makes of each source value, as fractions 0–1 of its output."
  [route values]
  (mapv #(patch/fraction route %) (filter #(and (number? %) (Double/isFinite (double %))) values)))

(def ^:private distance-points 512)

(defn distance
  "Earth mover's distance between the destination values route-a gives
  values-a and route-b gives values-b, as fractions of the route output
  before its :range, envelope and smoothing (0 = the same distribution, 1 =
  all the mass moved across the whole range). Approximate: the quantile
  functions are compared at 512 points."
  [route-a values-a route-b values-b]
  (let [as (vec (sort (destination-values route-a values-a)))
        bs (vec (sort (destination-values route-b values-b)))]
    (when (and (seq as) (seq bs))
      (/ (reduce + (for [i (range distance-points)
                         :let [q (/ (+ i 0.5) distance-points)]]
                     (Math/abs (- (quantile as q) (quantile bs q)))))
         distance-points))))
