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

  Both paths advance with the transport beat: a transport stop holds the
  lane and a resume continues without catching up. A return to an earlier
  beat replays from there. The decision is taken once, for the replay
  tempo given to prepare."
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

(defn- track-cursor
  "The track's rows as signal-tracks/replay-cursor delivers them: the same
  row shape, closed pitch gates and replay positions."
  [bundle track-id]
  (let [cursor (tracks/replay-cursor bundle)]
    {:layout (:layout cursor)
     :entries (filterv #(= track-id (:track %)) (:pending cursor))}))

(defn- onset-indexes
  "The first row, where the gesture begins, and every row whose value rose
  by at least rise over the row before it."
  [rows rise]
  (into [0] (keep (fn [index]
                   (when (>= (- (:value (rows index)) (:value (rows (dec index)))) (* rise (- 1.0 epsilon))) index)))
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
      (when-not (and (seq rows) (every? (comp time/finite-number? :value) rows)
                     (apply <= (map :beat rows)) (apply <= (map :time-ms rows)))
        (fail! "The track needs numeric values in beat and time order" {:track-id track-id}))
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
            {:keys [layout entries]} (track-cursor bundle track-id)]
        (timbre/info "Signal warp" track-id (:strategy decision) "ratio" ratio "bound" ratio-bound)
        {:track-id track-id :decision decision :entries entries :layout layout
         :segments (when (= :events-and-envelopes (:strategy decision)) (envelope-segments rows onsets))
         :next 0 :emitted nil :delivered 0 :beat nil :elapsed-ms 0.0}))))

(defn- seek
  "The index of the first entry recorded after beat."
  [entries beat]
  (count (take-while #(<= (first (:row %)) (+ beat epsilon)) entries)))

(defn- warp-due [{:keys [entries next delivered] :as lane} beat]
  (let [rewound? (and (:beat lane) (< beat (- (:beat lane) epsilon)))
        next (if rewound? (seek entries beat) next)
        ;; A return to an earlier beat (a loop or seek) restores the value
        ;; recorded at or before it, as a new command, and warps on from there.
        restored (when (and rewound? (pos? next))
                   [(update (entries (dec next)) :index #(str % "@" delivered))])
        due (into (vec restored) (take-while #(<= (first (:row %)) (+ beat epsilon))) (subvec entries next))]
    [due (-> lane (assoc :next (+ next (- (count due) (count restored))) :beat beat) (update :delivered + (count due)))]))

(defn- last-before [values x]
  (loop [index 0]
    (if (and (< (inc index) (count values)) (<= (values (inc index)) (+ x epsilon))) (recur (inc index)) index)))

(defn- emit
  "A sample of the envelope, resolved now. Each emission has its own command."
  [entries index beat time-ms n]
  (-> (entries index)
      (assoc-in [:row 0] beat)
      (assoc-in [:row 1] time-ms)
      (update :index #(str % "@" n))))

(defn- envelope-due [{:keys [entries segments emitted elapsed-ms] :as lane} beat bpm time-ms]
  (let [segment-index (dec (count (take-while #(<= (:beat %) (+ beat epsilon)) segments)))
        previous (first emitted)
        rewound? (and (:beat lane) (< beat (- (:beat lane) epsilon)))
        ;; Elapsed time accumulates frame by frame at each frame's tempo, so a
        ;; tempo change inside an envelope never steps it backwards.
        elapsed-ms (cond
                     (neg? segment-index) 0.0
                     (or rewound? (not= segment-index previous))
                     (/ (* (- beat (:beat (segments segment-index))) 60000.0) bpm)
                     :else (+ elapsed-ms (/ (* (max 0.0 (- beat (:beat lane))) 60000.0) bpm)))
        current (when (<= 0 segment-index)
                  (let [{:keys [start offsets]} (segments segment-index)]
                    [segment-index (+ start (last-before offsets elapsed-ms))]))
        ;; Onsets of events passed over inside one frame still reach the show, in order.
        skipped (when (and current (not rewound?))
                  (map #(:start (segments %)) (range (inc (or previous -1)) segment-index)))
        indexes (cond-> (vec skipped) (and current (not= current emitted)) (conj (second current)))
        due (vec (map-indexed #(emit entries %2 beat time-ms (+ (:delivered lane) %1)) indexes))]
    [due (-> lane
             (assoc :emitted (or current emitted) :beat beat :elapsed-ms elapsed-ms)
             (update :delivered + (count due)))]))

(defn due
  "The rows to deliver on the frame that resolves the transport at beat,
  with the transport's bpm and the frame's show time, and the advanced lane."
  [lane beat bpm time-ms]
  (if (= :warp (get-in lane [:decision :strategy]))
    (warp-due lane beat)
    (envelope-due lane beat bpm time-ms)))

(defn receipt
  "The decision taken and what was delivered. :undelivered counts warped
  rows not yet reached."
  [{:keys [decision entries segments delivered next]}]
  (cond-> (assoc decision :rows (count entries) :delivered delivered
                 :undelivered (if segments 0 (- (count entries) next)))
    segments (assoc :events (mapv :beat segments))))
