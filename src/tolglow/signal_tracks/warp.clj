(ns tolglow.signal-tracks.warp
  "Replay one recorded continuous signal at another tempo (#886, strategy A
  of docs/research/native-agent/cross-rig.md).

  Inside the tempo-ratio bound (replay BPM over recorded BPM, 0.85 to 1.18
  by default) every recorded sample is delivered on its recorded beat, so
  micro-timing and expression stay where they were in the bar. Outside the
  bound physical time inside the signal would stretch, so the lane splits
  events from envelopes: each onset still lands on its recorded beat, and
  the samples after it replay at their recorded spacing in milliseconds,
  cut off by the next onset. The step taken, the ratio and the valid
  alternatives are kept on the lane and logged.

  Both paths are pure functions of the transport beat: a transport stop
  holds the lane and a resume continues without catching up."
  (:require [afterglow.time :as time]
            [taoensso.timbre :as timbre]
            [tolglow.signal-tracks :as tracks]))

(def default-ratio-bound [0.85 1.18])

(def ^:private epsilon 1e-9)

(defn- fail! [message details]
  (throw (ex-info message (assoc details :signal-warp/error :invalid))))

(defn- recorded-bpms
  "The tempo of every segment the track's rows were recorded in."
  [{:keys [tempo]} {:keys [row-order]}]
  (let [segments (if (seq row-order)
                   (keep #(get tempo %) (distinct (map #(nth % 1) row-order)))
                   tempo)]
    (into (sorted-set) (comp (filter #(not (false? (:playing? %)))) (map :bpm)) segments)))

(defn- entry
  "A replay cursor entry for one row, as signal-tracks/replay-cursor builds it."
  [track-id {:keys [source] :as track} index {:keys [beat time-ms value confidence instance-id]}]
  {:track track-id :source source :index index
   :track-data (dissoc track :rows :row-order :closed-pitch-rows :gesture-rows)
   :position (get-in track [:row-order index])
   :row (cond-> [beat time-ms value confidence] (= :control source) (conj instance-id))})

(defn- onset-indexes
  "The first row, where the gesture begins, and every row whose value rose
  by at least rise over the row before it."
  [rows rise]
  (into [0] (keep (fn [index]
                   (when (>= (- (:value (rows index)) (:value (rows (dec index)))) (- rise epsilon)) index)))
        (range 1 (count rows))))

(defn- envelope-segments
  "One segment per onset: its recorded beat, and its samples' offsets in
  recorded milliseconds from the onset."
  [rows onsets]
  (mapv (fn [start end]
          (let [onset (rows start)]
            {:beat (:beat onset)
             :start start
             :offsets (mapv #(- (:time-ms (rows %)) (:time-ms onset)) (range start end))}))
        onsets (concat (rest onsets) [(count rows)])))

(defn- choose [ratio [low high] forced]
  (let [inside? (<= (- low epsilon) ratio (+ high epsilon))]
    (cond
      (= forced :warp) (if inside?
                         {:strategy :warp :alternatives [:events-and-envelopes] :reason :operator}
                         (fail! "A warp is only valid inside the tempo-ratio bound" {:ratio ratio :bound [low high]}))
      (= forced :events-and-envelopes) {:strategy :events-and-envelopes :alternatives (if inside? [:warp] [])
                                        :reason :operator}
      inside? {:strategy :warp :alternatives [:events-and-envelopes] :reason :inside-ratio-bound}
      :else {:strategy :events-and-envelopes :alternatives [] :reason :outside-ratio-bound})))

(defn prepare
  "Build the lane for one recorded :port or :control track of a validated
  bundle, to replay at bpm. Options: :ratio-bound [low high], :onset-rise
  (the rise that starts an event, as a fraction of the track's range or its
  recorded span) and :strategy to take :warp or :events-and-envelopes
  instead of the ladder's choice. The decision is logged and kept under
  :decision."
  [bundle {:keys [track-id bpm ratio-bound onset-rise strategy]
           :or {ratio-bound default-ratio-bound onset-rise 0.2}}]
  (let [bundle (tracks/validate-bundle bundle)
        {:keys [source rows] :as track} (tracks/track bundle track-id)
        [low high] ratio-bound]
    (when-not (#{:port :control} source)
      (fail! "Choose a recorded port or controller track" {:track-id track-id}))
    (when-not (and (time/finite-number? bpm) (pos? bpm) (time/finite-number? low) (time/finite-number? high)
                   (< 0 low 1 high) (time/finite-number? onset-rise) (< 0 onset-rise 1)
                   (contains? #{nil :warp :events-and-envelopes} strategy))
      (fail! "Invalid replay tempo, ratio bound, onset rise or strategy" {:track-id track-id :bpm bpm}))
    (let [rows (mapv #(tracks/row-map track %) rows)
          bpms (recorded-bpms (:recording bundle) track)]
      (when-not (and (seq rows) (every? (comp time/finite-number? :value) rows) (apply <= (map :beat rows)))
        (fail! "The track needs numeric values in beat order" {:track-id track-id}))
      (when (empty? bpms)
        (fail! "The recording has no playing tempo for this track" {:track-id track-id}))
      (let [ratios (mapv #(/ (double bpm) %) bpms)
            ;; The ratio furthest from 1 decides: every segment must fit the bound.
            ratio (apply max-key #(Math/abs (Math/log %)) ratios)
            decision (merge (choose ratio ratio-bound strategy)
                            {:ratio ratio :bound [(double low) (double high)] :replay-bpm (double bpm)
                             :recorded-bpm (vec bpms) :track-id track-id})
            values (map :value rows)
            span (let [[a b] (:range track)]
                   (if (and (time/finite-number? a) (time/finite-number? b) (< a b))
                     (- b a)
                     (max epsilon (- (apply max values) (apply min values)))))
            onsets (onset-indexes rows (* onset-rise span))
            entries (vec (map-indexed #(entry track-id track %1 %2) rows))]
        (timbre/info "Signal warp" track-id (:strategy decision) "ratio" ratio "bound" ratio-bound)
        {:track-id track-id :decision decision :entries entries
         :segments (when (= :events-and-envelopes (:strategy decision)) (envelope-segments rows onsets))
         :next 0 :emitted nil :delivered 0}))))

(defn- warp-due [{:keys [entries next] :as lane} beat]
  (let [due (into [] (take-while #(<= (first (:row %)) (+ beat epsilon))) (subvec entries next))]
    [due (-> lane (update :next + (count due)) (update :delivered + (count due)))]))

(defn- last-before [values x]
  (loop [index 0]
    (if (and (< (inc index) (count values)) (<= (values (inc index)) (+ x epsilon))) (recur (inc index)) index)))

(defn- envelope-due [{:keys [entries segments emitted] :as lane} beat bpm time-ms]
  (let [segment-index (dec (count (take-while #(<= (:beat %) (+ beat epsilon)) segments)))
        current (when (<= 0 segment-index)
                  (let [{onset-beat :beat :keys [start offsets]} (segments segment-index)
                        elapsed-ms (/ (* (- beat onset-beat) 60000.0) bpm)]
                    [segment-index (+ start (last-before offsets elapsed-ms))]))
        due (cond-> []
              (and current (not= current emitted))
              (conj (-> (entries (second current))
                        (assoc-in [:row 0] beat)
                        (assoc-in [:row 1] time-ms))))]
    [due (-> lane (assoc :emitted (or current emitted)) (update :delivered + (count due)))]))

(defn due
  "The rows to deliver on the frame that resolves the transport at beat,
  with the transport's bpm and the frame's show time, and the advanced lane."
  [lane beat bpm time-ms]
  (if (= :warp (get-in lane [:decision :strategy]))
    (warp-due lane beat)
    (envelope-due lane beat bpm time-ms)))

(defn receipt
  "The decision taken and what was delivered."
  [{:keys [decision entries segments delivered]}]
  (cond-> (assoc decision :rows (count entries) :delivered delivered)
    segments (assoc :events (mapv :beat segments))))
