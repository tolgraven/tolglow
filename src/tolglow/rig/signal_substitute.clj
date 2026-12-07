(ns tolglow.rig.signal-substitute
  "Recalibrating a substitute signal (#886). When a translation rebinds a
  route from a signal the venue lacks to one of the same meaning (a kick stem
  to the mix's kick band), the substitute has its own scale and noise floor.
  The route's source range and its source's confidence floor are fitted again
  by matching recorded percentiles of the two signals over the same passage,
  so the destination sees about the distribution it saw before. Smoothing is
  kept: it is the route's musical response, not a property of the signal.
  `distance` is the check: the earth mover's distance between two destination
  distributions, normalised to the destination range.

    (recalibrate route original-values substitute-values)
    (distance route original-values route' substitute-values)"
  (:require [tolglow.integrations.patch :as patch]))

(def matched-percentiles
  "The two percentiles a recalibrated source range lines up. Inside the
  extremes, so a stray peak or dropout does not set the scale."
  [0.05 0.95])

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
  [a b]. nil when either signal has no spread between those percentiles, so
  there is nothing to match."
  [[a b] original substitute]
  (let [xs (finite-sorted original) ys (finite-sorted substitute)
        [p q] matched-percentiles]
    (when (and (seq xs) (seq ys))
      (let [x1 (quantile xs p) x2 (quantile xs q) y1 (quantile ys p) y2 (quantile ys q)
            width (- (double b) (double a))
            f1 (/ (- x1 a) width) f2 (/ (- x2 a) width)]
        (when (and (> (- x2 x1) 1.0e-9) (> (- y2 y1) 1.0e-9))
          ;; y1 sits at fraction f1 and y2 at f2 of the new range [c d].
          (let [d-c (/ (- y2 y1) (- f2 f1))
                c (- y1 (* f1 d-c))]
            [c (+ c d-c)]))))))

(defn confidence-floor
  "A substitute source's minimum confidence that passes the same share of its
  samples as min-confidence passed of the original's."
  [min-confidence original substitute]
  (let [xs (finite-sorted original) ys (finite-sorted substitute)]
    (if (and (seq xs) (seq ys) (pos? min-confidence))
      (let [refused (/ (double (count (take-while #(< % min-confidence) xs))) (count xs))]
        (max 0.0 (min 1.0 (quantile ys refused))))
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
  (mapv #(patch/fraction route %) (filter number? values)))

(def ^:private distance-points 512)

(defn distance
  "Earth mover's distance between the destination values route-a gives
  values-a and route-b gives values-b, normalised to the route output (0 =
  the same distribution, 1 = all the mass moved across the whole range)."
  [route-a values-a route-b values-b]
  (let [as (vec (sort (destination-values route-a values-a)))
        bs (vec (sort (destination-values route-b values-b)))]
    (when (and (seq as) (seq bs))
      (/ (reduce + (for [i (range distance-points)
                         :let [q (/ (+ i 0.5) distance-points)]]
                     (Math/abs (- (quantile as q) (quantile bs q)))))
         distance-points))))
