(ns tolglow.signal-tracks.grid
  "Build one rhythmic beat-grid lane from a recorded audio feature or stem level."
  (:require [afterglow.time :as time]
            [tolglow.routing :as routing]
            [tolglow.signal-tracks :as tracks])
  (:import [java.util Collections List]))

(def ^:private divisions [8 12 16 24 32])

(def ^:private epsilon 1e-8)

(defn- fail! [message details]
  (throw (ex-info message (assoc details :signal-grid/error :invalid))))

(defn- closest-cell [beat from to step cell-count loop?]
  (let [index (min (dec cell-count) (long (Math/floor (+ 0.5 (/ (- beat from) step)))))
        offset (- beat (+ from (* index step)))
        wrapped-offset (- beat to)]
    (if (and loop? (< (abs wrapped-offset) (abs offset)))
      [0 wrapped-offset]
      [index offset])))

(defn- choose-grid [onsets from to error-bound loop?]
  (or (some (fn [division]
              (let [step (/ 4.0 division)
                    cells (Math/ceil (/ (- to from) step))]
                (when (<= 1 cells tracks/default-max-rows)
                  (let [cell-count (long cells)
                        offsets (mapv #(closest-cell % from to step cell-count loop?) onsets)
                        error (transduce (map (fn [[_ offset]] (abs offset))) max 0.0 offsets)]
                    (when (and (<= error (+ error-bound epsilon))
                               (= (count offsets) (count (into {} offsets))))
                      {:division division :step-beats step :cell-count cell-count
                       :max-error-beats error :offsets (into {} offsets)})))))
            divisions)
      (fail! "No supported beat grid meets the error and one-onset-per-cell limits"
             {:from from :to to :max-error-beats error-bound :onsets (count onsets)})))

(defn- attack-beats [prior rows rise]
  (into [] (keep (fn [[a b]] (when (>= (- (:value b) (:value a)) rise) (:beat b))))
        (partition 2 1 (cons prior rows))))

(defn- cells [rows prior {:keys [from to step-beats cell-count offsets groove? loop?]}]
  (let [by-cell (group-by #(first (closest-cell (:beat %) from to step-beats cell-count loop?)) rows)]
    (second
     (reduce (fn [[held result] index]
               (let [peak (or (some->> (get by-cell index) (apply max-key :value)) held)
                     beat (+ from (* index step-beats))
                     offset (get offsets index)
                     point (cond-> {:beat beat :at-beat (+ beat (if groove? (or offset 0.0) 0.0))
                                    :value (:value peak) :confidence (:confidence peak)}
                             (some? offset) (assoc :onset-offset offset))]
                 [peak (conj result point)]))
             [prior []] (range cell-count)))))

(defn- cold-grid [rows prior {:keys [from to step-beats cell-count offsets loop?] :as plan}]
  (when loop?
    (let [local-rows (into [] (remove (fn [{:keys [beat]}]
                                        (let [[index offset] (closest-cell beat from to step-beats cell-count loop?)]
                                          (and (zero? index) (neg? offset))))) rows)]
      (when (< (count local-rows) (count rows))
        (let [plan (cond-> plan (neg? (get offsets 0 0.0)) (update :offsets dissoc 0))
              points (cells local-rows prior plan)]
          {:cells points :times (mapv :at-beat points)})))))

(defn prepare
  "Build a bounded lane from an existing portable signal bundle. The window
  is [from,to) in beats. Pick the coarsest note division within the maximum
  onset quantisation error, with one onset per cell. Each cell keeps its
  peak and a signed onset offset. Offsets apply unless groove? is false.
  Empty cells hold, and a loop repeats the explicit beat window."
  [bundle {:keys [track-id from to interpolation loop? groove? onset-rise max-error-beats]
           :or {interpolation :hold loop? false groove? true onset-rise 0.2 max-error-beats 1/16}}]
  (let [bundle (tracks/validate-bundle bundle)
        {:keys [address range unit rows] :as track} (tracks/track bundle track-id)
        signal (:signal address)]
    (when-not (and (= :port (:source track)) (= :normalized unit)
                   (or (= :stem/level signal) (some #{signal} routing/audio-keys)))
      (fail! "Choose a recorded normalized audio feature or stem level" {:track-id track-id}))
    (when-not (and (#{:hold :linear} interpolation) (boolean? loop?) (boolean? groove?)
                   (time/finite-number? onset-rise) (< 0 onset-rise) (<= onset-rise 1) (time/finite-number? max-error-beats) (not (neg? max-error-beats)))
      (fail! "Invalid grid interpolation or onset limits" {:track-id track-id :interpolation interpolation}))
    (let [rows (mapv #(tracks/row-map track %) rows)
          beats (mapv :beat rows)
          from (or from (first beats))
          to (or to (some-> (peek beats) (+ 1/8)))]
      (when-not (and (seq rows) (time/finite-number? from) (time/finite-number? to) (< from to) (apply <= beats))
        (fail! "Select a forward beat window in a recording with ordered beats" {:track-id track-id :from from :to to}))
      (let [[low high] range
            [before rest] (split-with #(< (:beat %) from) rows)
            window (take-while #(< (:beat %) to) rest)
            initial (or (last before) {:value low :confidence 1.0})
            onsets (attack-beats initial window (* onset-rise (- high low)))
            choice (choose-grid onsets from to max-error-beats loop?)
            plan (merge choice {:track-id track-id :from (double from) :to (double to) :interpolation interpolation
                                :loop? loop? :groove? groove? :error-bound-beats max-error-beats})
            points (cells window initial plan)]
        (when-not (seq window)
          (fail! "The selected window has no recorded samples" {:track-id track-id :from from :to to}))
        (-> plan (dissoc :offsets)
            (assoc :cells points :times (mapv :at-beat points) :initial initial :terminal (assoc (last window) :at-beat to)
                   :cold (cold-grid window initial plan) :address address
                   :truncated? (or (:truncated? track) (get-in bundle [:recording :truncated?]))))))))

(defn- before-index [^List points beat]
  (let [index (Collections/binarySearch points (double (+ beat epsilon)))]
    (if (neg? index) (- -2 index) index)))

(defn- lane-value [{:keys [from to loop? interpolation initial terminal cold cells] :as lane} at]
  (cond
    (< at from) initial
    (and (not loop?) (>= (+ at epsilon) to)) terminal
    :else
    (let [length (- to from)
          offset (mod (- at from) length)
          phase (if (<= (- length offset) epsilon) from (+ from offset))
          first-cell (first cells)
          next-origin (when loop? (+ (:at-beat first-cell) length))
          ;; The first pass has no incoming loop tail before its pickup plays.
          first-pass? (and loop? (< (+ at epsilon) (min to next-origin)))
          playing (if (and first-pass? cold) cold lane)
          ;; An early pickup on the next downbeat plays at the end of this period.
          beat (cond (not loop?) at
                     (>= (+ phase epsilon) next-origin) (- phase length)
                     :else phase)
          index (before-index (:times playing) beat)
          points (:cells playing)
          point (or (get points index)
                    (cond first-pass? (assoc initial :at-beat from)
                          loop? (update (peek cells) :at-beat - length)))
          next (or (get points (inc index))
                   (if loop? (assoc first-cell :at-beat next-origin) terminal))]
      (cond
        (nil? point) initial
        (or (= :hold interpolation) (contains? next :onset-offset) (>= (:at-beat point) (:at-beat next))) point
        :else (let [fraction (/ (- beat (:at-beat point)) (- (:at-beat next) (:at-beat point)))
                    lerp (fn [key] (+ (key point) (* (max 0.0 fraction) (- (key next) (key point)))))]
                {:value (lerp :value) :confidence (lerp :confidence)})))))

(defn replay-row
  "Sample at the rehearsal's next owner beat, using the existing feature input."
  [{:keys [track-id address] :as lane} beat time-ms]
  (let [{:keys [value confidence]} (lane-value lane beat)]
    {:track track-id :source :port :track-data {:address address} :grid? true
     :row [beat time-ms value confidence]}))

(defn receipt
  "The chosen grid, measured error and per-cell values and timing."
  [lane]
  (dissoc lane :times :initial :terminal :cold :address))
