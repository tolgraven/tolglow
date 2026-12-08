(ns tolglow.show.preview
  "Bounded Studio projection of a committed Afterglow frame."
  (:require [afterglow.render.frame :as render]
            [afterglow.render.photometry :as photometry]
            [tolglow.rig.pixel-layout :as pixel-layout]))

(def ^:private active-limit 128)

(def ^:private idle-limit 16)

(defn- emission-score
  "A primitive `(fn ^double [^long index id])`: no boxing per target per frame."
  [rich compact]
  (if rich
    (fn ^double [^long _ id]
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
      (fn ^double [^long i _]
        (if (and valid (aget valid i))
          (let [base (* 3 i)
                level (max (aget colors base) (aget colors (inc base)) (aget colors (+ base 2)))]
            (if (and (pos? level) pan tilt (aget pan i) (aget tilt i)) (+ 2.0 level) level))
          0.0)))))

(definterface Candidates
  (^void offer [^double level ^long tie ^long index])
  (^long size [])
  (^long index [^long slot])
  (^long popWeakest []))

(definterface HeapSlots
  (^void place [^long slot ^double level ^long tie ^long index])
  (^boolean weaker [^long a ^long b])
  (^void swapSlots [^long a ^long b])
  (^void siftUp [^long slot])
  (^void siftDown [^long slot]))

;; Internal to this namespace: HeapSlots only exists so the heap's helpers
;; take primitive arguments. A bounded min-heap over parallel primitive arrays, ordered by
;; [level tie index] like Clojure's vector compare. The Studio projection
;; scores every target on every streamed frame; boxed [level tie index] heap
;; entries were the state stream's largest allocation (tolglow#298).
(deftype CandidateHeap [^doubles levels ^longs ties ^longs indices ^long limit
                        ^:unsynchronized-mutable ^long n]
  Candidates
  (size [_] n)
  (index [_ slot] (aget indices slot))
  (offer [this level tie index]
    ;; Replace the weakest only when the new entry beats it on [level tie],
    ;; so an exact tie keeps the entry that arrived first.
    (cond
      (< n limit)
      (let [slot n]
        (set! n (inc n))
        (.place this slot level tie index)
        (.siftUp this slot))
      (or (> level (aget levels 0))
          (and (== level (aget levels 0)) (> tie (aget ties 0))))
      (do (.place this 0 level tie index)
          (.siftDown this 0))))
  (popWeakest [this]
    (let [weakest (aget indices 0)
          last-slot (dec n)]
      (set! n last-slot)
      (when (pos? last-slot)
        (.place this 0 (aget levels last-slot) (aget ties last-slot) (aget indices last-slot))
        (.siftDown this 0))
      weakest))
  HeapSlots
  (place [_ slot level tie index]
    (aset levels slot level) (aset ties slot tie) (aset indices slot index))
  (weaker [_ a b]
    (let [la (aget levels a) lb (aget levels b)]
      (or (< la lb)
          (and (== la lb)
               (let [ta (aget ties a) tb (aget ties b)]
                 (or (< ta tb) (and (== ta tb) (< (aget indices a) (aget indices b)))))))))
  (swapSlots [this a b]
    (let [level (aget levels a) tie (aget ties a) index (aget indices a)]
      (.place this a (aget levels b) (aget ties b) (aget indices b))
      (.place this b level tie index)))
  (siftUp [this slot]
    (loop [child slot]
      (when (pos? child)
        (let [parent (quot (dec child) 2)]
          (when (.weaker this child parent)
            (.swapSlots this child parent)
            (recur parent))))))
  (siftDown [this slot]
    (loop [parent slot]
      (let [left (inc (* 2 parent)) right (inc left)
            weakest (if (and (< left n) (.weaker this left parent)) left parent)
            weakest (if (and (< right n) (.weaker this right weakest)) right weakest)]
        (when-not (== weakest parent)
          (.swapSlots this parent weakest)
          (recur weakest))))))

(defn- primitive-score
  "`score` as a primitive `(fn ^double [^long index id])`, wrapping an
  ordinary fn so a boxed scorer still works, only slower."
  ^clojure.lang.IFn$LOD [score]
  (if (instance? clojure.lang.IFn$LOD score)
    score
    (fn ^double [^long index id] (double (score index id)))))

(defn- candidate-heap [limit]
  (CandidateHeap. (double-array limit) (long-array limit) (long-array limit) limit 0))

(defn- preview-indices
  "Indices of the targets Studio previews: the `active-limit` strongest
  emitters, keeping the `idle-limit` strongest fixed (level <= 1) emitters
  when movers saturate the selection, then low indices up to `idle-limit`.
  A primitive `(fn ^double [^long index id])` `score` avoids boxing."
  [order score]
  (let [n (count order)]
    (if (<= n idle-limit)
      (range n)
      (let [score (primitive-score score)
            ^CandidateHeap active (candidate-heap active-limit)
            ^CandidateHeap fixed (candidate-heap idle-limit)]
        (dotimes [i n]
          (let [id (nth order i)
                level (.invokePrim score i id)]
            (when (pos? level)
              (let [tie (long (clojure.lang.Util/hasheq id))]
                (.offer active level tie i)
                ;; Preserve some strip/static emitters even in a wall of movers.
                (when (<= level 1.0) (.offer fixed level tie i))))))
        (let [lit (if (== active-limit (.size active))
                    ;; Fixed emitters first, then movers strongest first.
                    (let [by-strength (long-array active-limit)]
                      (dotimes [k active-limit]
                        (aset by-strength (- active-limit 1 k) (.popWeakest active)))
                      (loop [lit (transient (into #{} (map #(.index fixed %)) (range (.size fixed))))
                             k 0]
                        (if (and (< k active-limit) (< (count lit) active-limit))
                          (recur (conj! lit (aget by-strength k)) (inc k))
                          (persistent! lit))))
                    (into #{} (map #(.index active %)) (range (.size active))))]
          (if (< (count lit) idle-limit)
            (into lit (take (- idle-limit (count lit)) (remove lit (range idle-limit))))
            lit))))))

(defn brightness-gains
  "Compile optional full-white gains once when the installed rig changes."
  [fixtures]
  (into {} (keep (fn [{:keys [max-watts measured-relative-brightness id] :as fixture}]
                   (when (or max-watts measured-relative-brightness)
                     [id (photometry/relative-brightness fixture)]))) fixtures))

(defn- calibrated-score [score gains]
  (if (empty? gains) score
    (let [score (primitive-score score)]
      (fn ^double [^long index id]
        (let [raw (.invokePrim score index id)
              mover? (> raw 1.0)
              emitted (* (if mover? (- raw 2.0) raw) (double (get gains id 1.0)))]
          ;; Keep both classes of score distinct even for gains greater than one.
          (if (pos? emitted)
            (+ (if mover? 2.0 0.0) (/ emitted (+ 1.0 emitted)))
            0.0))))))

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
