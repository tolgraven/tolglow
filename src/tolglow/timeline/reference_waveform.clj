(ns tolglow.timeline.reference-waveform
  "Zoom levels for an offline recording, prepared once outside the show frame.
  The timeline only visits the slice visible at its current zoom."
  (:require [tolglow.integrations.track-profile :as track-profile]))

(def ^:private max-columns 256)

(defn- merge-bins [[amin amax & a] [bmin bmax & b] frames-a frames-b]
  (let [rms (fn [x y]
              (Math/sqrt (/ (+ (* frames-a x x) (* frames-b y y))
                            (+ frames-a frames-b))))]
    (into [(min amin bmin) (max amax bmax)] (map rms a b))))

(defn- coarser [bins width frames]
  (mapv (fn [i]
          (if-let [right (get bins (inc i))]
            (merge-bins (nth bins i) right width (min width (- frames (* (inc i) width))))
            (nth bins i)))
        (range 0 (count bins) 2)))

(defn prepare
  "Validate the optional track-profile waveform and index it for display.
  Older profiles have no waveform. No recording is opened by this operation."
  [{:keys [provenance reference] :as profile}]
  (when-let [{:keys [frames-per-bin bins]} (track-profile/validate-waveform! profile)]
    (let [{:keys [sample-rate-hz frames]} provenance
          sample-rate-hz (double sample-rate-hz)]
      {:reference (select-keys reference [:id :version])
       :duration-ms (/ (* 1000.0 frames) sample-rate-hz)
       :levels (loop [width frames-per-bin rows bins levels []]
                 (let [levels (conj levels {:bin-ms (/ (* 1000.0 width) sample-rate-hz) :bins rows})]
                   (if (<= (count rows) max-columns)
                     levels
                     (recur (* 2 width) (coarser rows width frames) levels))))})))

(defn- slice [{:keys [bin-ms bins]} start end]
  [(min (count bins) (long (Math/floor (/ start bin-ms))))
   (min (count bins) (long (Math/ceil (/ end bin-ms))))])

(defn- forecast [levels start end span beat beats-per-recording-ms]
  (let [;; Any position within a bin can add one partly visible column. Use
        ;; that allowance to keep the same tier as the playhead slides.
        {:keys [bin-ms bins] :as level}
        (some (fn [{:keys [bin-ms bins] :as level}]
                (when (or (<= (count bins) max-columns)
                          (<= (inc (Math/ceil (/ span bin-ms))) max-columns))
                  level))
              levels)
        [from to] (slice level start end)]
    {:placement {:origin-beat (- beat (* start beats-per-recording-ms))
                 :beats-per-bin (* bin-ms beats-per-recording-ms)
                 :from-beat beat
                 :to-beat (+ beat (* (- end start) beats-per-recording-ms))}
     :columns (into {} (map (fn [i] [i (nth bins i)])) (range from (min to (+ from max-columns))))}))

(defn project
  "Draw a tentative recording preview only for a fresh matching lock. A known
  cut or loop caps it. This visual forecast grants no scheduling authority."
  [{:keys [waveform lock profile]} beat future-beats beats-per-ms]
  (let [{:keys [position-ms rate until-position-ms]} lock]
    (cond
      (nil? waveform) {:available? false :reason :no-reference-waveform}
      (not= :locked (:status lock)) {:available? false :reason (or (:reason lock) :unlocked)}
      (not= (:reference waveform) (:reference lock) (select-keys (:reference profile) [:id :version]))
      {:available? false :reason :reference-change}
      (not (pos? beats-per-ms)) {:available? false :reason :no-tempo}
      :else
      (let [slope (/ beats-per-ms rate)
            boundary (min (:duration-ms waveform) (or until-position-ms Double/POSITIVE_INFINITY))
            span (min (/ future-beats slope) (- boundary position-ms))
            end (min boundary (+ position-ms span))]
        (if (< position-ms end)
          (merge {:available? true :reference (:reference waveform) :confidence (:score lock)
                  :lock-key [(:provenance lock) (:occurrence lock) (:generation lock) (:observed-at-ms lock)]
                  :valid-for-ms (:valid-for-ms lock)}
                 (forecast (:levels waveform) position-ms end span beat slope))
          {:available? false :reason :playback-boundary})))))
