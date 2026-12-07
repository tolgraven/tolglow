(ns tolglow.recorded-signal-warp-test
  "Strategy A of the cross-rig ladder (#886): a recorded pressure gesture
  replays on its recorded beats at a nearby tempo, and outside the ratio
  bound its onsets keep their beats while each envelope keeps its recorded
  milliseconds. Captured through the rehearsal owner."
  (:require [clojure.test :refer [deftest is]]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.signal-tracks.warp :as signal-warp]))

(def ^:private track "control/push-3/chorus-wash/level@push-3-rehearsal")

(def ^:private presses
  [[1.0 0.9] [1.0625 0.7] [1.125 0.5] [1.25 0.3] [1.5 0.2]
   [2.5 0.8] [2.5625 0.6] [2.625 0.4] [2.875 0.25]])

(defn- frame-ms [bpm] (/ 60000.0 bpm 32.0))

(defn- gesture-passage [bpm]
  (let [section (assoc (first passage/concert-sections) :bars 1)
        launch {:beat 0.0 :label "Launch chorus wash"
                :command {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent}}}
        writes (for [[beat value] presses]
                 {:beat beat :label "Press" :command {:op :param/set :param :level :value value}
                  :select {:cue-id :chorus-wash}})]
    (assoc (passage/concert 886 :b {:sections [section] :agent-lag-beats 8})
           :bpm bpm :routes {} :onsets [] :levels [] :stops [] :gestures (into [launch] writes))))

(def ^:private recorded
  (delay (rehearsal/run-take (gesture-passage 124.0)
                             {:model (passage/model 124.0) :frame-ms (frame-ms 124.0) :max-frames 200
                              :record-signals? true})))

(defn- replay [bpm & {:as options}]
  (rehearsal/run-take (merge (gesture-passage bpm) (select-keys options [:stops]))
                      {:model (passage/model bpm) :frame-ms (frame-ms bpm) :max-frames 400
                       :signal-tracks (:signal-tracks @recorded)
                       :signal-warp (merge {:track-id track} (dissoc options :stops))}))

(defn- level [frame]
  (some (fn [{:keys [cue-id params]}] (when (= :chorus-wash cue-id) (:level params))) (vals (:instances frame))))

(defn- levels-by-beat [take]
  (into (sorted-map) (keep (fn [frame] (when (:playing? frame) [(Math/round (* 32.0 (:beat frame))) (level frame)])))
        (:frames take)))

(defn- recorded-rows [] (:rows (get-in @recorded [:signal-tracks :tracks (get-in @recorded [:signal-tracks :recording :tracks track])])))

(deftest a-pressure-gesture-replays-on-its-recorded-beats-at-a-nearby-tempo
  (let [take (replay 130.0)
        {:keys [delivered warp]} (:signal-replay take)
        rows (recorded-rows)]
    (is (= (count presses) (count rows)) "one recorded row per accepted press write")
    (is (= [:warp :inside-ratio-bound [:events-and-envelopes]] ((juxt :strategy :reason :alternatives) warp)))
    (is (< (Math/abs (- (/ 130.0 124.0) (:ratio warp))) 1e-9))
    (is (= (count rows) (count delivered) (:delivered warp)))
    (is (every? (fn [[_ recorded-beat replayed-beat]] (< (Math/abs (- recorded-beat replayed-beat)) 1e-6)) delivered)
        "every sample is delivered on the frame that resolves its recorded beat")
    (is (= (levels-by-beat @recorded) (levels-by-beat take)) "the captured parameter matches the recording beat for beat")))

(deftest outside-the-bound-onsets-keep-their-beats-and-envelopes-keep-their-milliseconds
  (let [take (replay 70.0)
        warp (get-in take [:signal-replay :warp])
        recorded-levels (levels-by-beat @recorded)
        replayed (levels-by-beat take)
        ;; The beat (in 1/32) where the level first falls to 0.5 after the first press.
        half-at (fn [levels] (some (fn [[b v]] (when (and (>= b 32) (some? v) (<= v 0.5)) b)) levels))
        ms (fn [bpm b] (* (- (/ b 32.0) (/ (some (fn [[b v]] (when (and (>= b 32) (some? v) (>= v 0.9)) b)) recorded-levels) 32.0))
                          (/ 60000.0 bpm)))]
    (is (= [:events-and-envelopes :outside-ratio-bound []] ((juxt :strategy :reason :alternatives) warp)))
    (is (= 2 (count (:events warp))))
    (is (= (mapv first (filter #(> (nth % 2) 0.75) (recorded-rows))) (:events warp))
        "an event at each press, on the beat the recording resolved it")
    (is (= 0.9 (get replayed (Math/round (* 32.0 (first (:events warp))))))
        "the first onset lands on its recorded beat")
    (is (< (Math/abs (- (ms 124.0 (half-at recorded-levels)) (ms 70.0 (half-at replayed)))) (frame-ms 70.0))
        "the decay to half keeps its recorded milliseconds, not its beats")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"only valid inside"
                          (replay 70.0 :strategy :warp)))))

(deftest a-transport-stop-holds-the-lane-and-resumes-without-catching-up
  (doseq [bpm [130.0 70.0]]
    (let [straight (levels-by-beat (replay bpm))
          paused-take (replay bpm :stops [{:beat 1.1 :hold-ms 400}])
          hold (filterv (comp false? :playing?) (:frames paused-take))
          paused (levels-by-beat paused-take)]
      (is (<= 5 (count hold)))
      (is (= 1 (count (set (map level hold)))) "the level holds through the stop")
      (is (= [] (into [] (keep (fn [[b v]] (when (and (contains? straight b) (not= v (get straight b))) b))) paused)))
          (str "after the resume each beat matches the unpaused replay at " bpm " BPM"))))

(deftest prepare-rejects-tracks-and-options-it-cannot-warp
  (let [bundle (:signal-tracks @recorded)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"port or controller"
                          (signal-warp/prepare bundle {:track-id "missing" :bpm 120.0})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid replay tempo"
                          (signal-warp/prepare bundle {:track-id track :bpm 120.0 :ratio-bound [1.1 1.2]})))
    (is (= :events-and-envelopes
           (get-in (signal-warp/prepare bundle {:track-id track :bpm 124.0 :strategy :events-and-envelopes})
                   [:decision :strategy])))))

(deftest a-tempo-change-inside-an-envelope-never-steps-it-back
  (let [bundle (:signal-tracks @recorded)
        lane (signal-warp/prepare bundle {:track-id track :bpm 70.0})
        ;; 70 BPM up to beat 1.05, then 180 BPM: the elapsed time keeps growing.
        frames (concat (map #(vector (+ 1.0 (* % 0.01)) 70.0) (range 6))
                       (map #(vector (+ 1.05 (* % 0.01)) 180.0) (range 1 30)))
        emitted (second (reduce (fn [[lane emitted] [beat bpm]]
                                  (let [[rows lane] (signal-warp/due lane beat bpm 0.0)]
                                    [lane (into emitted rows)]))
                                [lane []] frames))
        values (mapv #(nth (:row %) 2) emitted)]
    (is (= 0.9 (first values)))
    (is (= [0.9 0.7 0.5] values))
    (is (apply >= values) "the decay only moves forward")
    (is (apply distinct? (map :index emitted)) "each emission is its own command")))

(deftest a-return-to-an-earlier-beat-warps-from-there
  (let [lane (signal-warp/prepare (:signal-tracks @recorded) {:track-id track :bpm 124.0})
        [first-pass lane] (signal-warp/due lane 1.2 124.0 0.0)
        [again lane] (signal-warp/due lane 1.05 124.0 0.0)
        [rest-rows lane] (signal-warp/due lane 1.2 124.0 0.0)]
    (is (= 3 (count first-pass)))
    (is (= 1 (count again)) "the value recorded at or before the earlier beat is restored")
    (is (not= (:index (first again)) (:index (first first-pass))))
    (is (= 2 (count rest-rows)))
    (is (= 6 (:undelivered (signal-warp/receipt lane))))))
