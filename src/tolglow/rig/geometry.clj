(ns tolglow.rig.geometry
  "Geometry shared by the rig descriptor and agent observations."
  (:import [java.util HashMap]))

(defn fixture-position
  "A fixture's three finite metre coordinates, when present."
  [{:keys [position]}]
  (when (and (sequential? position) (= 3 (count position))
             (every? #(and (number? %) (Double/isFinite (double %))) position))
    position))

(defn bounds
  "The minimum and maximum of each axis, with a zero extent for no points."
  [positions]
  (if (seq positions)
    [(apply mapv min positions) (apply mapv max positions)]
    [[0.0 0.0 0.0] [0.0 0.0 0.0]]))

(defn- median [xs]
  (when (seq xs)
    (let [v (vec (sort xs)) n (count v)]
      (if (odd? n) (v (quot n 2)) (/ (+ (v (dec (quot n 2))) (v (quot n 2))) 2.0)))))

(defn- cell-key ^long [^long cx ^long cy ^long cz]
  (+ (* (+ cx 1048576) 4398046511104) (* (+ cy 1048576) 2097152) (+ cz 1048576)))

(defn- grid
  "Uniform grid hash of points (flat x y z doubles) with cells of `size`
  metres: cell key -> int array of point indices."
  [^doubles xyz ^double size]
  (let [cells (HashMap.)
        n (quot (alength xyz) 3)]
    (dotimes [i n]
      (let [k (cell-key (long (Math/floor (/ (aget xyz (* 3 i)) size)))
                        (long (Math/floor (/ (aget xyz (+ 1 (* 3 i))) size)))
                        (long (Math/floor (/ (aget xyz (+ 2 (* 3 i))) size))))]
        (.put cells k (conj (or (.get cells k) []) i))))
    (doseq [k (vec (.keySet cells))] (.put cells k (int-array (.get cells k))))
    cells))

(def ^:private max-neighbour-ring 4)

(def ^:private ring-offsets
  "Cell offsets at Chebyshev distance r, as flat [dx dy dz ...] longs."
  (memoize (fn [r]
             (long-array (for [dx (range (- r) (inc r)) dy (range (- r) (inc r)) dz (range (- r) (inc r))
                               :when (= r (max (abs dx) (abs dy) (abs dz)))
                               v [dx dy dz]]
                           v)))))

(defn- dist2 [^doubles xyz i x y z]
  (let [i (int i) x (double x) y (double y) z (double z)
        dx (- (aget xyz (* 3 i)) x) dy (- (aget xyz (+ 1 (* 3 i))) y) dz (- (aget xyz (+ 2 (* 3 i))) z)]
    (+ (* dx dx) (* dy dy) (* dz dz))))

(defn- flat-positions ^doubles [positions]
  (let [xyz (double-array (* 3 (count positions)))]
    (dorun (map-indexed (fn [i [x y z]] (aset xyz (* 3 i) (double x)) (aset xyz (+ 1 (* 3 i)) (double y))
                          (aset xyz (+ 2 (* 3 i)) (double z)))
                        positions))
    xyz))

(defn- ring-min
  "The smallest squared distance from point i to another point in the cells
  of ring r around cell (cx cy cz), or `best` if none is closer."
  [^HashMap cells ^doubles xyz i r best cx cy cz]
  (let [i (long i) best (double best)
        ^longs offsets (ring-offsets r)
        x (aget xyz (* 3 i)) y (aget xyz (+ 1 (* 3 i))) z (aget xyz (+ 2 (* 3 i)))
        cx (long cx) cy (long cy) cz (long cz)]
    (loop [o 0 best (double best)]
      (if (>= o (alength offsets)) best
        (let [^ints members (.get cells (cell-key (+ cx (aget offsets o)) (+ cy (aget offsets (+ o 1)))
                                                  (+ cz (aget offsets (+ o 2)))))]
          (recur (+ o 3)
                 (if (nil? members) best
                   (loop [m 0 best (double best)]
                     (if (>= m (alength members)) best
                       (let [j (aget members m)
                             dx (- (aget xyz (* 3 j)) x) dy (- (aget xyz (+ 1 (* 3 j))) y) dz (- (aget xyz (+ 2 (* 3 j))) z)]
                         (recur (inc m) (if (== j i) best (Math/min best (+ (* dx dx) (* dy dy) (* dz dz)))))))))))))))

(defn- scan-neighbours
  "Exact nearest distance in a sparse rig, without visiting empty cells."
  [^doubles xyz i best]
  (let [n (quot (alength xyz) 3)
        x (aget xyz (* 3 i)) y (aget xyz (+ 1 (* 3 i))) z (aget xyz (+ 2 (* 3 i)))]
    (loop [j 0 best (double best)]
      (if (= j n)
        best
        (recur (inc j) (if (= j i) best (Math/min best (double (dist2 xyz j x y z)))))))))

(defn nearest-neighbour-median
  "Median distance to the nearest other fixture, searched ring by ring in a
  uniform grid hash, then by fixture position when the grid is sparse."
  [positions]
  (let [n (count positions)]
    (when (> n 1)
      (let [xyz (flat-positions positions)
            [lo hi] (bounds positions)
            volume (reduce * (map #(max 0.5 (- %2 %1)) lo hi))
            ;; About three points per cell: few lookups, few candidates.
            size (double (max 0.05 (* 1.5 (Math/cbrt (/ volume n)))))
            cells (grid xyz size)]
        (median
         (for [i (range n)]
           (let [cx (long (Math/floor (/ (aget xyz (* 3 i)) size)))
                 cy (long (Math/floor (/ (aget xyz (+ 1 (* 3 i))) size)))
                 cz (long (Math/floor (/ (aget xyz (+ 2 (* 3 i))) size)))]
             (loop [r 0 best Double/MAX_VALUE]
               ;; After rings 0..r-1, every unseen point is at least (r-1) cells away.
               (cond
                 (and (> r 1) (<= best (let [d (* (dec r) size)] (* d d)))) (Math/sqrt best)
                 (> r max-neighbour-ring) (Math/sqrt (scan-neighbours xyz i best))
                 :else (recur (inc r) (ring-min cells xyz i r best cx cy cz)))))))))))

(defn- neighbour-cells [x y z]
  (for [dx [-1 0 1], dy [-1 0 1], dz [-1 0 1]]
    (cell-key (+ x dx) (+ y dy) (+ z dz))))

(defn mirrored-share
  "Share of positions with a partner of the same kind within radius metres
  of its reflection across the supplied X centre."
  [positions kinds centre-x radius]
  (if (empty? positions)
    0.0
    (let [xyz (flat-positions positions)
          ^HashMap cells (grid xyz radius)
          radius2 (* radius radius)
          matches? (fn [i]
                     (let [x (- (* 2.0 centre-x) (aget xyz (* 3 i)))
                           y (aget xyz (+ 1 (* 3 i)))
                           z (aget xyz (+ 2 (* 3 i)))
                           cx (long (Math/floor (/ x radius)))
                           cy (long (Math/floor (/ y radius)))
                           cz (long (Math/floor (/ z radius)))
                           kind (kinds i)]
                       (some (fn [key]
                               (some #(and (= kind (kinds %)) (<= (dist2 xyz % x y z) radius2))
                                     (.get cells key)))
                             (neighbour-cells cx cy cz))))]
      (/ (count (filter matches? (range (count positions)))) (double (count positions))))))
