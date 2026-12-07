(ns tolglow.signal-tracks.stand-in
  "A labelled stand-in for a signal the target lacks (#886, strategy D of
  docs/research/native-agent/cross-rig.md): a seeded generator fitted to a
  recorded track's statistics and published as a registered waveform.

  `fit` reads the recorded onsets and levels: the pulse period in beats
  (snapped to a musical division), its phase within the period (on the bar when the period divides it), peak and floor
  levels, the decay to half in beats, and the peaks' variation. `waveform`
  turns the fit into one table cycle on the beat clock, so it is on the beat
  by construction and a transport stop holds it. The same fit and seed give
  the same table. The waveform's :source says it is a stand-in and names the
  track it replaces, so every surface that shows a waveform can label it."
  (:require [afterglow.time :as time]
            [clojure.string :as str]
            [tolglow.audio-lfo :as audio-lfo]
            [tolglow.signal-tracks :as tracks]
            [tolglow.signals :as signals])
  (:import (java.util SplittableRandom)))

(def periods
  "Pulse periods a fit snaps to, in beats."
  [1/4 1/3 1/2 2/3 1 3/2 2 3 4])

(def ^:private table-points
  "Points per cycle. 48 makes every allowed period a whole number of points
  in its cycle (4 or 12 beats), so each pulse starts on a point; the IR's
  sum holds 63."
  48)

(defn- fail! [message details]
  (throw (ex-info message (assoc details :stand-in/error :invalid))))

(defn- median [xs]
  (let [sorted (vec (sort xs)) n (count sorted)]
    (when (pos? n)
      (if (odd? n) (sorted (quot n 2)) (/ (+ (sorted (dec (quot n 2))) (sorted (quot n 2))) 2.0)))))

(defn- snap [period]
  (apply min-key #(Math/abs (Math/log (/ (double period) %))) periods))

(defn- pulses
  "Onset beats and their peaks: an event track's events, or a level track's
  rises of at least onset-rise of its range."
  [{:keys [source] :as track} rows onset-rise]
  (case source
    :event (into [] (keep (fn [{:keys [event-beat beat value confidence]}]
                            (when (>= (double (or confidence 1.0)) 0.5)
                              {:beat (double (or event-beat beat))
                               :peak (min 1.0 (max 0.0 (double (if (number? value) value 1.0))))})))
                 rows)
    :port (let [[low high] (:range track)
                rise (* onset-rise (- high low))
                ;; The first row rises from the range's low end.
                starts (keep (fn [[index a b]] (when (>= (- (:value b) (:value a)) rise) index))
                             (map vector (range (count rows)) (cons {:value low} rows) rows))
                ;; A slow attack over consecutive rows is one onset.
                starts (vec (keep (fn [[previous start]] (when-not (= previous (dec start)) start))
                                  (map vector (cons -2 starts) starts)))]
            (mapv (fn [start end]
                    (let [window (subvec rows start end)
                          peak (apply max-key :value window)
                          floor (:value (apply min-key :value window))
                          half (+ floor (/ (- (:value peak) floor) 2.0))
                          fall (first (filter #(and (> (:beat %) (:beat peak)) (<= (:value %) half)) window))]
                      {:beat (:beat (rows start)) :peak (:value peak) :floor floor
                       :half-beats (when fall (- (:beat fall) (:beat peak)))}))
                  starts (concat (rest starts) [(count rows)])))
    (fail! "A stand-in is fitted to an event or level track" {:track-id (:id track)})))

(defn fit
  "Fit a stand-in to one recorded event track (onsets) or normalized level
  track of a validated bundle. Needs at least three onsets. Options: :seed
  (an integer, default 0), :onset-rise (default 0.2 of the range)."
  [bundle {:keys [track-id seed onset-rise] :or {seed 0 onset-rise 0.2}}]
  (let [bundle (tracks/validate-bundle bundle)
        {:keys [source rows address] :as track} (tracks/track bundle track-id)]
    (when-not (and (integer? seed) (time/finite-number? onset-rise) (< 0 onset-rise 1)
                   (or (= :event source)
                       (and (= :port source) (= :normalized (:unit track))
                            (let [[low high] (:range track)] (and (time/finite-number? low) (time/finite-number? high) (< low high))))))
      (fail! "Choose a recorded event or normalized level track, an integer seed and an onset rise in (0,1)"
             {:track-id track-id}))
    (let [rows (mapv #(tracks/row-map track %) rows)
          found (pulses track rows onset-rise)
          beats (vec (sort (map :beat found)))
          gaps (filter #(> % 1e-6) (map - (rest beats) beats))]
      (when (< (count gaps) 2)
        (fail! "A stand-in needs at least three recorded onsets at distinct beats" {:track-id track-id :onsets (count found)}))
      (let [period (snap (median gaps))
            ;; The circular mean of each onset's place in its period.
            angles (map #(* 2 Math/PI (/ (mod % period) period)) beats)
            phase (mod (* period (/ (Math/atan2 (reduce + (map #(Math/sin %) angles))
                                                (reduce + (map #(Math/cos %) angles)))
                                    (* 2 Math/PI)))
                       period)
            peaks (map :peak found)
            peak (median peaks)
            spread (Math/sqrt (/ (reduce + (map #(Math/pow (- % peak) 2) peaks)) (count peaks)))
            floor (or (median (keep :floor found)) (first (:range track)) 0.0)
            half (or (median (keep :half-beats found)) (/ period 4.0))]
        {:track-id track-id :signal (or (:signal address) (:type (:template track))) :seed seed
         :period-beats (double period) :phase-beats phase :peak peak :floor (double floor)
         :half-beats (double (max 1/64 (min half period)))
         :variation (if (> peak floor) (min 0.5 (/ spread (- peak floor))) 0.0)
         :onsets (count found)}))))

(defn cycle-beats
  "The waveform's cycle: one bar of four beats, or twelve beats when the
  period does not divide a bar."
  [{:keys [period-beats]}]
  (if (< (Math/abs (- (/ 4.0 period-beats) (Math/rint (/ 4.0 period-beats)))) 1e-9) 4.0 12.0))

(defn table
  "One cycle of the fitted generator: each pulse jumps to its seeded peak on
  its beat and decays toward the floor with the fitted half-life. The phase
  rounds to a table point and the half-life is at least one point."
  [{:keys [period-beats peak floor variation seed] :as fit}]
  (let [cycle (cycle-beats fit)
        step (/ cycle table-points)
        phase-beats (* step (Math/round (/ (:phase-beats fit) step)))
        half-beats (max step (:half-beats fit))
        n (long (Math/round (/ cycle period-beats)))
        random (SplittableRandom. (unchecked-long seed))
        gains (vec (repeatedly n #(max 0.0 (+ 1.0 (* variation (- (* 2.0 (.nextDouble random)) 1.0))))))]
    (mapv (fn [point]
            (let [beat (* cycle (/ point (double table-points)))
                  since (mod (- beat phase-beats) cycle)
                  index (long (Math/floor (/ since period-beats)))
                  elapsed (- since (* index period-beats))
                  height (* (- peak floor) (gains (mod index n)))]
              (min 1.0 (max 0.0 (+ floor (* height (Math/pow 2.0 (- (/ elapsed half-beats)))))))))
          (range table-points))))

(defn waveform-id
  "A readable keyword ID derived from the track ID."
  [{:keys [track-id]}]
  (keyword "stand-in" (str "track-" (str/replace (str track-id) #"[^A-Za-z0-9*+!_?-]+" "-"))))

(defn waveform
  "The registered waveform for a fit. Bind it with a period of cycle-beats
  and phase reference :transport so its pulses land on the recorded beats."
  [fit version]
  {:id (waveform-id fit) :version version :name (str "Stand-in · " (:track-id fit)) :category :stand-in
   :range [0.0 1.0] :params {} :discontinuities []
   :source {:type :stand-in :track-id (:track-id fit) :signal (:signal fit) :seed (:seed fit)
            :fit (dissoc fit :track-id :signal :seed) :cycle-beats (cycle-beats fit)}
   :expression (audio-lfo/table-expression (table fit))})

(defn stand-in?
  "Whether a registered waveform is a stand-in for a missing signal."
  [waveform]
  (= :stand-in (get-in waveform [:source :type])))

(defn publish
  "Publish or republish the stand-in for fit in a waveform registry."
  [registry fit]
  (let [registry (or registry (signals/new-registry))
        current (get-in registry [:waveforms (waveform-id fit)])
        candidate (waveform fit (:version current 1))]
    (when (and current (not (and (stand-in? current) (= (:track-id fit) (get-in current [:source :track-id])))))
      (fail! "Another waveform already uses this stand-in ID" {:track-id (:track-id fit) :id (waveform-id fit)}))
    (cond
      (nil? current) (signals/publish registry candidate)
      (= (dissoc current :version) (dissoc candidate :version)) registry
      :else (signals/publish registry (assoc candidate :version (inc (:version current)))))))
