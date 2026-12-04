(ns tolglow.signal-tracks.gesture-curve
  "Optional bounded interpolation of continuous operator gesture samples."
  (:require [tolglow.signal-tracks :as signal-tracks]))

(def ^:private block-size 32)

(defn- interpolate [position left-position left-value right-position right-value]
  (let [weight (double (/ (- position left-position) (- right-position left-position)))]
    (+ (* (- 1.0 weight) (double left-value)) (* weight (double right-value)))))

(defn- continuous-run [{:keys [rows row-order gesture-rows]} index]
  (let [[actor control gesture op type] (get gesture-rows index)]
    (when (and (= :gesture/sample op) (= :number type) (float? (get-in rows [index 2])))
      [actor control gesture (get-in rows [index 4]) (get-in row-order [index 1])])))

(defn- interior-errors [{:keys [rows row-order]} block]
  (let [positions (mapv #(get-in row-order [% 2]) block)]
    ;; Simultaneous writes remain distinct, and each block retains its endpoints.
    (when (and (> (count positions) 2) (apply < positions))
      (let [left-value (get-in rows [(first block) 2])
            right-value (get-in rows [(peek block) 2])]
        (mapv (fn [index position]
                [index (Math/abs (- (double (get-in rows [index 2]))
                                   (interpolate position (first positions) left-value (peek positions) right-value)))])
              (subvec block 1 (dec (count block)))
              (subvec positions 1 (dec (count positions))))))))

(defn compact
  "Keep a subset of continuous values within `tolerance` in native parameter
  units at every recorded sample. Exact numbers, cancellations, simultaneous
  writes and run boundaries are exact. The packed track keeps all replay times
  and global ordering; use `expand` to recover ordinary signal track rows."
  [{:keys [rows] :as track} tolerance]
  (when-not (and (signal-tracks/valid-track? track) (= :control (:source track))
                 (number? tolerance) (Double/isFinite (double tolerance)) (<= 0 tolerance))
    (throw (ex-info "A gesture curve needs a valid control track and a finite nonnegative tolerance" {})))
  (let [runs (partition-by #(continuous-run track %) (range (count rows)))
        errors (into {} (mapcat (fn [run]
                                  (when (continuous-run track (first run))
                                    (mapcat (fn [block]
                                              (let [errors (interior-errors track (vec block))]
                                                (when (every? #(<= (second %) tolerance) errors) errors)))
                                            (partition-all block-size run))))) runs)]
    {:max-error (reduce max 0.0 (vals errors))
     :track (if (seq errors)
              (-> track
                  (dissoc :rows)
                  (assoc :row-layout (mapv (fn [[beat ms _ confidence instance]] [beat ms confidence instance]) rows)
                         :knots (into [] (keep-indexed (fn [index row]
                                                      (when-not (contains? errors index) [index (nth row 2)]))) rows)))
              track)}))

(defn expand
  "Expand a packed curve from `compact` into a replayable signal track."
  [{:keys [track]}]
  (if-let [knots (seq (:knots track))]
    (let [{:keys [row-layout row-order]} track
          position #(get-in row-order [% 2])
          values (into (into {} knots)
                       (mapcat (fn [[[left left-value] [right right-value]]]
                                 (for [index (range (inc left) right)]
                                   [index (interpolate (position index) (position left) left-value
                                                       (position right) right-value)])))
                       (partition 2 1 knots))
          rows (mapv (fn [index [beat ms confidence instance]]
                       [beat ms (get values index) confidence instance])
                     (range) row-layout)]
      (assoc (dissoc track :row-layout :knots) :rows rows))
    track))

(defn replay-bundle
  "Replace the selected track in a bundle with the expanded approximation.
  The original recording remains available for comparison."
  [bundle curve]
  (let [track (expand curve)
        id (:id track)
        old-hash (get-in bundle [:recording :tracks id])
        hash (signal-tracks/content-hash track)]
    (when-not old-hash
      (throw (ex-info "The gesture curve's track is absent from this recording" {:track id})))
    (-> bundle
        (assoc-in [:recording :tracks id] hash)
        (update :tracks #(assoc (dissoc % old-hash) hash track))
        signal-tracks/validate-bundle)))
