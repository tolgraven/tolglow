(ns tolglow.show.preview
  "Bounded Studio projection of a committed Afterglow frame."
  (:require [afterglow.render.frame :as render]
            [afterglow.render.photometry :as photometry]
            [tolglow.rig.pixel-layout :as pixel-layout])
  (:import [java.util PriorityQueue]))

(def ^:private active-limit 128)

(def ^:private idle-limit 16)

(defn- emission-score [rich compact]
  (if rich
    (fn [_ id]
      (let [{:keys [emitted-color channels]} (get rich id)
            level (if emitted-color (double (reduce max emitted-color)) 0.0)]
        (if (and (pos? level) (contains? channels :pan) (contains? channels :tilt))
          (+ 2.0 level) level)))
    ;; Read just the three committed emitter components. Only the selected
    ;; rows will be expanded into ordinary maps with pose and channel data.
    (let [fields (:fields compact)
          ^doubles colors (get-in fields [:emitted-color :values])
          ^booleans valid (get-in fields [:emitted-color :valid])
          ^booleans pan (get-in fields [:pan :valid])
          ^booleans tilt (get-in fields [:tilt :valid])]
      (fn [i _]
        (if (and valid (aget valid i))
          (let [base (* 3 (int i))
                level (max (aget colors base) (aget colors (inc base)) (aget colors (+ base 2)))]
            (if (and (pos? level) pan tilt (aget pan i) (aget tilt i)) (+ 2.0 level) level))
          0.0)))))

(defn- consider! [^PriorityQueue candidates limit level tie i]
  ;; Only allocate a heap entry when it can survive the cutoff.
  (let [full? (= limit (.size candidates))
        weakest (when full? (.peek candidates))]
    (when (or (not full?) (> level (double (first weakest)))
              (and (== level (double (first weakest))) (> tie (long (nth weakest 1)))))
      (when full? (.poll candidates))
      (.add candidates [level tie i]))))

(defn- preview-indices [order score]
  (if (<= (count order) idle-limit)
    (range (count order))
    (let [active (PriorityQueue.) fixed (PriorityQueue.)]
      (dotimes [i (count order)]
        (let [id (nth order i)
              level (double (score i id))]
          (when (pos? level)
            (let [tie (hash id)]
              (consider! active active-limit level tie i)
              ;; Preserve some strip/static emitters even in a wall of movers.
              (when (<= level 1.0) (consider! fixed idle-limit level tie i))))))
      (let [lit (if (= active-limit (.size active))
                  (into #{} (comp (map peek) (distinct) (take active-limit))
                        (concat fixed (sort #(compare %2 %1) active)))
                  (into #{} (map peek) active))]
        (if (< (count lit) idle-limit)
          (into lit (take (- idle-limit (count lit)) (remove lit (range idle-limit))))
          lit)))))

(defn brightness-gains
  "Compile optional full-white gains once when the installed rig changes."
  [fixtures]
  (into {} (keep (fn [{:keys [max-watts measured-relative-brightness id] :as fixture}]
                   (when (or max-watts measured-relative-brightness)
                     [id (photometry/relative-brightness fixture)]))) fixtures))

(defn- calibrated-score [score gains]
  (if (empty? gains) score
    (fn [index id]
      (let [raw (double (score index id))
            mover? (> raw 1.0)
            emitted (* (if mover? (- raw 2.0) raw) (double (get gains id 1.0)))]
        ;; Keep both classes of score distinct even for gains greater than one.
        (if (pos? emitted)
          (+ (if mover? 2.0 0.0) (/ emitted (+ 1.0 emitted)))
          0.0)))))

(defn values
  "Prefer emitting moving heads, then the brightest emitting pixels. Keep a
  small idle selection for inspection. Never changes packaged universe data."
  ([output fixtures] (values output fixtures (brightness-gains fixtures)))
  ([{:keys [target-order compact] rich :values} fixtures gains]
  (when (or rich compact)
    (let [indices (preview-indices target-order (calibrated-score (emission-score rich compact) gains))
          rows (if rich (map #(get rich (nth target-order %)) indices)
                   (render/project-compact compact indices))
          by-id (delay (into {} (map (juxt :id identity)) fixtures))]
      (into {}
            (keep identity)
            (map (fn [i row]
                   (when row
                     (let [id (nth target-order i)
                           same-slot (nth fixtures i nil)
                           fixture (if (= id (:id same-slot)) same-slot (get @by-id id))
                           pose (when fixture (render/fixture-pose fixture row))]
                       [id (cond-> row pose (assoc :pose pose))])))
                 indices rows))))))

(defn- diffuser-plan [fixtures]
  (let [pixels (keep-indexed (fn [index {:keys [pixel-layout-id diffuser-radius-m] :as fixture}]
                              (when (and pixel-layout-id (not= "" pixel-layout-id)
                                         diffuser-radius-m (not= 0 diffuser-radius-m))
                                [index fixture]))
                            fixtures)
        layout-id (fn [[_ {:keys [pixel-layout-id]}]]
                    ;; Studio presents a keyword's full spelling, so the two
                    ;; portable representations name the same browser sleeve.
                    (if (keyword? pixel-layout-id) (subs (str pixel-layout-id) 1) pixel-layout-id))]
    (when (and (<= (bounded-count (inc pixel-layout/max-pixels) pixels) pixel-layout/max-pixels)
               (every? (fn [[_ {:keys [pixel-index diffuser-radius-m]} :as pixel]]
                         (and (string? (layout-id pixel))
                              (integer? pixel-index) (<= 0 pixel-index 9007199254740991)
                              (number? diffuser-radius-m) (pos? diffuser-radius-m)))
                       pixels))
      (let [groups (group-by layout-id pixels)]
        {:order (mapv :id fixtures)
         :indices (into [] (comp (mapcat #(sort-by (comp :pixel-index second) (get groups %))) (map first))
                        (distinct (map layout-id pixels)))}))))

(defn- scalar-at [{:keys [values valid]} index]
  (if (and valid (aget ^booleans valid index))
    (aget ^doubles values index)
    Double/NaN))

(defn- packed-diffusers [{:keys [order indices]} {:keys [target-order compact] rich :values}]
  (when (and (seq indices) (or rich compact) (= target-order order))
    (let [count (count indices)
          rgba (float-array (* 4 count))
          shutters (double-array (* 2 count))
          fields (:fields compact)
          {:keys [values valid]} (:emitted-color fields)
          ^doubles values values
          ^booleans valid valid
          compact-shutter (:shutter fields)
          compact-strobe (:strobe fields)]
      (dotimes [pixel count]
        (let [index (int (nth indices pixel))
              at (* 4 pixel)
              row (when rich (get rich (nth order index)))
              rgb (:emitted-color row)
              color? (if rich (some? rgb) (and valid (aget valid index)))
              strobe? (if rich
                        (or (pos? (double (get row :strobe 0)))
                            (pos? (double (get-in row [:channels :strobe] 0))))
                        (pos? (scalar-at compact-strobe index)))
              shutter (if rich (get row :shutter Double/NaN) (scalar-at compact-shutter index))
              channel (if rich (get-in row [:channels :shutter] Double/NaN) Double/NaN)]
          (when color?
            (dotimes [axis 3]
              (let [value (if rich (nth rgb axis) (aget values (+ (* 3 index) axis)))]
                (aset-float rgba (+ at axis) (float value)))))
          (aset-float rgba (+ at 3) (float (+ (if (:cut? row) 1 0) (if strobe? 2 0) (if color? 0 4))))
          ;; The browser compares the same IEEE-754 values as the ordinary
          ;; projection. A byte-sized shutter key can merge distinct steps.
          (aset-double shutters (* 2 pixel) (double shutter))
          (aset-double shutters (inc (* 2 pixel)) (double channel))))
      {:rgba rgba :shutters shutters})))

(defn diffuser-sampler
  "Lease a Room-only stream of owned colour, flags and exact shutter arrays.
  Run on the Studio sampler from the same commit as the ordinary projection."
  [query]
  (when (= [:room/pixels] query)
    (let [installed (volatile! nil)]
      {:sample! (fn [{:keys [model output]}]
                  (let [fixtures (get-in model [:rig :fixtures])
                        current @installed
                        plan (if (identical? fixtures (:fixtures current))
                               (:plan current)
                               (let [plan (diffuser-plan fixtures)]
                                 (vreset! installed {:fixtures fixtures :plan plan})
                                 plan))]
                    (when-let [pixels (packed-diffusers plan output)]
                      (assoc pixels :show-id (:show-id model) :epoch (:epoch model)
                              :revision (:revision model) :frame-number (get model :frame-number 0)))))})))
