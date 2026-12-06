(ns tolglow.recorded-signal-grid-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.routing :as routing]
            [tolglow.show :as show]
            [tolglow.signal-tracks :as signal-tracks]
            [tolglow.signal-tracks.grid :as signal-grid]
            [tolglow.signal-tracks.recorder :as recorder]))

(def ^:private source "audio/kick-rms")

(def ^:private notes [[0.0 0.0] [0.64 1.0] [0.94 0.0] [1.64 0.8] [1.94 0.0]
                      [2.64 1.0] [2.94 0.0] [3.64 0.8] [3.94 0.0]])

(defn- kick-model [bpm]
  (let [patch {:version 1 :id :kick-grid :revision 1
               :sources {source {:kind :audio :range [0.0 1.0] :timeout {:beats 16}}}
               :destinations {:wash {:cue-id :chorus-wash :param :level :range [0.0 1.0] :base 0.0 :combine :max}}
               :routes [{:id :kick-to-wash :source source :destination :wash}]}]
    (-> (passage/model bpm) (routing/save patch 0.0) (routing/set-enabled true 0.0))))

(defn- record-kick [samples]
  (let [runtime (show/create-runtime {:model (kick-model 124.0) :workers 1 :workspace-options nil})
        features! (:features! (show/audio-callbacks runtime))]
    (try
      (let [recording (recorder/attach! runtime {:id "swung-kick" :attached-to {:kind :rehearsal-take}})]
        (doseq [[beat value] samples
                :let [time-ms (* beat (/ 60000.0 124.0))]]
          (features! {:time-ms time-ms :kick-rms value})
          (show/tick! runtime time-ms))
        (recorder/finish! recording))
      (finally (show/stop! runtime)))))

(defn- single-bar [bpm]
  (let [section (assoc (first passage/concert-sections) :bars 1)]
    (assoc (passage/concert 886 :b {:sections [section] :agent-lag-beats 8})
           :bpm bpm :routes {} :onsets [] :levels [] :stops []
           :gestures [{:beat 0.0 :label "Launch the kick wash"
                       :command {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent :params {:level 0.0}}}}])))

(defn- run-grid [bundle bpm options]
  (rehearsal/run-take (single-bar bpm)
                      {:model (kick-model bpm) :max-frames 384 :frame-ms (/ 60000.0 bpm 96.0)
                       :signal-tracks bundle
                       :signal-grid (merge {:track-id source :from 0.0 :to 4.0 :interpolation :hold} options)}))

(defn- lit-onsets [frames]
  (into [] (keep (fn [[before after]]
                   (when (and (empty? (:lit before)) (seq (:lit after))) (:beat after))))
        (partition 2 1 (cons {} frames))))

(deftest recorded-swing-reaches-the-capture-sink-on-the-same-beats-at-three-tempos
  (let [bundle (record-kick notes)
        captured (signal-tracks/track bundle source)
        expected (mapv first (filter (comp pos? second) notes))
        takes (mapv #(run-grid bundle % {}) [70.0 124.0 180.0])
        straight (run-grid bundle 124.0 {:groove? false})
        actual (mapv (comp lit-onsets :frames) takes)]
    (is (= (count notes) (count (:rows captured))) "the input came from a live capture callback and bounded recorder")
    (is (= [12 12 12] (mapv #(get-in % [:signal-replay :grid :division]) takes)))
    (is (every? #(<= 0.02 % 0.0625) (map #(get-in % [:signal-replay :grid :max-error-beats] ##Inf) takes)))
    (is (= [384 384 384] (mapv #(count (:frames %)) takes)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No supported beat grid"
                          (run-grid bundle 124.0 {:max-error-beats 0})))
    (let [packets (mapv #(mapv :dmx-hash (:frames %)) takes)]
      (is (true? (apply = packets)) (str "Captured packet vectors at common beats " (mapv hash packets))))
    (doseq [onsets actual]
      (is (= 4 (count onsets)))
      (is (every? #(< % (/ 1.0 96.0)) (map #(Math/abs (- %1 %2)) expected onsets))))
    (let [onsets (lit-onsets (:frames straight))]
      (is (= 4 (count onsets)))
      (is (some #(> % (/ 1.0 96.0)) (map #(Math/abs (- %1 %2)) expected onsets))))))

(deftest a-loop-and-transport-hold-use-the-recorded-beat-position
  (let [bundle (record-kick notes)
        passage (single-bar 124.0)
        options {:model (kick-model 124.0) :max-frames 768 :frame-ms (/ 60000.0 124.0 96.0)
                 :signal-tracks bundle :signal-grid {:track-id source :from 0.0 :to 4.0 :loop? true}}
        looped (rehearsal/run-take (assoc-in passage [:sections 0 :bars] 2) options)
        first-bar (subvec (:frames looped) 0 384)
        second-bar (subvec (:frames looped) 384 768)
        paused (rehearsal/run-take (assoc passage :stops [{:beat (/ 61.0 96.0) :hold-ms 150}]) options)
        hold (filterv (comp false? :playing?) (:frames paused))
        resolve-beat #(Math/round (* 96.0 (:beat %)))
        reference (into {} (map (juxt resolve-beat :dmx-hash)) first-bar)
        differences (into [] (keep (fn [{:keys [dmx-hash] :as frame}]
                                      (let [index (resolve-beat frame)]
                                        (when (and (contains? reference index) (not= dmx-hash (get reference index)))
                                          index)))) (:frames paused))]
    (is (true? (= (mapv :dmx-hash first-bar) (mapv :dmx-hash second-bar))) "both loop iterations render the same packets")
    (is (<= 20 (count hold)))
    (is (= 1 (count (set (map (juxt resolve-beat :dmx-hash) hold)))))
    (is (= [] differences) "the stop, hold and resume agree with the unpaused rendering at each beat")))

(deftest linear-and-held-cells-read-the-same-recorded-peaks
  (let [bundle (record-kick [[0.0 0.1] [0.5 0.2] [1.0 0.3] [1.5 0.4]])
        options {:track-id source :from 0.0 :to 2.0}
        hold (signal-grid/prepare bundle options)
        linear (signal-grid/prepare bundle (assoc options :interpolation :linear))
        read-level (fn [lane at] (nth (:row (signal-grid/replay-row lane at 0.0)) 2))]
    (is (= 8 (:division linear)))
    (is (= [0.1 0.2 0.3 0.4] (mapv :value (:cells linear))))
    (is (= 0.2 (read-level hold 0.75)))
    (is (< (Math/abs (- 0.25 (read-level linear 0.75))) 1e-8))
    (is (= 0.4 (read-level linear 2.5)))))

(deftest a-loop-pickup-uses-the-wrapped-origin-cell
  (let [bundle (record-kick [[0.0 0.0] [0.5 0.0] [2.0 0.0] [3.98 1.0]])
        options {:track-id source :from 0.0 :to 4.0 :loop? true}
        groove (signal-grid/prepare bundle options)
        straight (signal-grid/prepare bundle (assoc options :groove? false))
        levels (fn [lane beats] (mapv #(nth (:row (signal-grid/replay-row lane % 0.0)) 2) beats))
        passage (assoc-in (single-bar 124.0) [:sections 0 :bars] 2)
        captured (rehearsal/run-take passage {:model (kick-model 124.0) :max-frames 768
                                             :frame-ms (/ 60000.0 124.0 96.0) :signal-tracks bundle
                                             :signal-grid options})
        levels-by-beat (into {} (map (fn [{:keys [beat lit]}] [(Math/round (* 96.0 beat)) (boolean (seq lit))]))
                             (:frames captured))]
    (is (= 8 (:division groove)))
    (is (< (abs (- (:max-error-beats groove) 0.02)) 1e-8))
    (is (< (abs (+ (get-in groove [:cells 0 :onset-offset]) 0.02)) 1e-8))
    (is (= [0.0 0.0 1.0 1.0 0.0 1.0] (levels groove [0.0 3.97 3.98 4.0 4.5 7.98])))
    (is (= [0.0 0.0 1.0] (levels straight [0.0 3.98 4.0])))
    (is (= [false false true true true false false true]
           (mapv levels-by-beat [1 382 383 384 385 432 766 767])))))

(deftest a-sparse-loop-does-not-inherit-a-pickup-before-the-first-pass-plays-it
  (let [bundle (record-kick [[0.0 0.0] [3.875 0.0] [3.98 1.0]])
        passage (assoc-in (single-bar 124.0) [:sections 0 :bars] 2)
        captured (rehearsal/run-take passage {:model (kick-model 124.0) :max-frames 400
                                             :frame-ms (/ 60000.0 124.0 96.0) :signal-tracks bundle
                                             :signal-grid {:track-id source :from 0.0 :to 4.0 :loop? true}})
        frames (:frames captured)]
    (is (= 8 (get-in captured [:signal-replay :grid :division])))
    (is (= 400 (count frames)))
    (is (every? (comp empty? :lit) (subvec frames 0 382)))
    (is (every? (comp seq :lit) (subvec frames 382 400)))))
