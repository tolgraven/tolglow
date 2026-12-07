(ns tolglow.signal-tracks.stand-in-test
  "A seeded stand-in fitted to a recorded kick (#886, strategy D)."
  (:require [clojure.test :refer [deftest is]]
            [tolglow.effects.parameter-sources :as sources]
            [tolglow.modulation-test :as fixture]
            [tolglow.recorded-signal-grid-test :as grid-test]
            [tolglow.signal-tracks.stand-in :as stand-in]
            [tolglow.signals :as signals]))

(def ^:private source "audio/kick-rms")

(def ^:private kick
  ;; Two bars of a four-on-the-floor kick with uneven hits and a 1/4-beat decay to half.
  (vec (for [beat (range 8) [offset level] [[0.0 1.0] [0.25 0.5] [0.5 0.1]]]
         [(+ beat offset) (* level (if (even? beat) 1.0 0.8))])))

(def ^:private bundle (delay (#'grid-test/record-kick kick)))

(deftest a-kick-fits-a-pulse-on-every-beat
  (let [fit (stand-in/fit @bundle {:track-id source :seed 7})]
    (is (= 8 (:onsets fit)))
    (is (= 1.0 (:period-beats fit)))
    (is (< (min (:phase-beats fit) (- 1.0 (:phase-beats fit))) 1e-6) "on the beat")
    (is (< (Math/abs (- 0.9 (:peak fit))) 1e-6))
    (is (< (Math/abs (- 0.25 (:half-beats fit))) 1e-6))
    (is (< 0.0 (:variation fit) 0.2))
    (is (= 4.0 (stand-in/cycle-beats fit)))))

(deftest one-seed-gives-one-table-with-its-pulses-on-the-beat
  (let [fit (stand-in/fit @bundle {:track-id source :seed 7})
        table (stand-in/table fit)
        peaks (keep-indexed (fn [i v] (when (> v (max (nth table (mod (dec i) 60)) (nth table (mod (inc i) 60)))) i))
                            table)]
    (is (= table (stand-in/table (stand-in/fit @bundle {:track-id source :seed 7}))) "the same seed, the same output")
    (is (not= table (stand-in/table (assoc fit :seed 8))) "another seed varies the peaks")
    (is (= [0 15 30 45] peaks) "a peak on each of the bar's four beats")
    (is (every? #(<= 0.0 % 1.0) table))))

(deftest the-published-waveform-is-labelled-a-stand-in
  (let [fit (stand-in/fit @bundle {:track-id source})
        registry (stand-in/publish nil fit)
        waveform (get-in registry [:waveforms (stand-in/waveform-id fit)])]
    (is (stand-in/stand-in? waveform))
    (is (= "Stand-in · audio/kick-rms" (:name waveform)))
    (is (= {:type :stand-in :track-id source :seed 0 :cycle-beats 4.0}
           (select-keys (:source waveform) [:type :track-id :seed :cycle-beats])))
    (is (identical? registry (stand-in/publish registry fit)) "republishing the same fit is idempotent")
    (is (= 2 (get-in (stand-in/publish registry (assoc fit :seed 3)) [:waveforms (stand-in/waveform-id fit) :version])))
    (is (empty? (signals/validate-waveform waveform)))))

(deftest too-few-onsets-are-refused
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"at least three"
                        (stand-in/fit (#'grid-test/record-kick [[0.0 0.0] [1.0 1.0] [1.5 0.0]]) {:track-id source}))))

(deftest a-bound-stand-in-pulses-on-the-transport-beat-and-is-labelled
  (let [fit (stand-in/fit @bundle {:track-id source :seed 7})
        model (assoc (fixture/model) :waveforms (stand-in/publish (signals/new-registry) fit))
        bound (sources/bind model {:instance-id "0:1" :param :level
                                   :binding {:type :lfo :waveform (stand-in/waveform-id fit) :phase-reference :transport
                                             :period {:beats (stand-in/cycle-beats fit)} :from 0.0 :to 1.0}})
        level (fn [beat] (get-in (sources/sample bound {:time-ms (* beat 500.0) :beat beat} {}) [:overrides "0:1" :level]))
        sampled (sources/sample bound {:time-ms 0 :beat 0.0} {})]
    (is (= {:track-id source :signal :kick-rms} (get-in sampled [:sources "0:1" :level :stand-in]))
        "the projected source names the signal it stands in for")
    (is (every? #(> (level %) (level (+ % 0.5))) [0.0 1.0 2.0 3.0 4.0]) "a pulse on each beat, decaying after it")
    (is (= (level 1.0) (level 5.0)) "one bar per cycle")
    (is (= (mapv level [0.0 1.0 2.0 3.0]) (mapv level [0.0 1.0 2.0 3.0])) "deterministic")))
