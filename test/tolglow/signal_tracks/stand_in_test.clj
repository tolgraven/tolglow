(ns tolglow.signal-tracks.stand-in-test
  "A seeded stand-in fitted to a recorded kick (#886, strategy D)."
  (:require [clojure.edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.controllers.parameter-display :as parameter-display]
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
        peaks (keep-indexed (fn [i v] (when (> v (max (nth table (mod (dec i) 48)) (nth table (mod (inc i) 48)))) i))
                            table)]
    (is (= table (stand-in/table (stand-in/fit @bundle {:track-id source :seed 7}))) "the same seed, the same output")
    (is (not= table (stand-in/table (assoc fit :seed 8))) "another seed varies the peaks")
    (is (= [0 12 24 36] peaks) "a peak on each of the bar's four beats")
    (is (every? #(<= 0.0 % 1.0) table))))

(deftest the-published-waveform-is-labelled-a-stand-in
  (let [fit (stand-in/fit @bundle {:track-id source})
        registry (stand-in/publish nil fit)
        waveform (get-in registry [:waveforms (stand-in/waveform-id fit)])]
    (is (stand-in/stand-in? waveform))
    (is (= "Stand-in · audio/kick-rms" (:name waveform)))
    (is (= :stand-in/track-audio-kick-rms (:id waveform)))
    (is (= (:id waveform) (clojure.edn/read-string (pr-str (:id waveform)))) "the ID reads back as EDN")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Another waveform"
                          (stand-in/publish registry (assoc fit :track-id "audio:kick-rms"))))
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
    (is (every? #(and (> (level %) (level (- % (/ 1.0 12)))) (> (level %) (level (+ % (/ 1.0 12))))) [1.0 2.0 3.0 4.0])
        "each beat is a local peak: the pulse lands on it, not a point late")
    (is (= (level 1.0) (level 5.0)) "one bar per cycle")
    (is (= (:fit (get-in model [:waveforms :waveforms (stand-in/waveform-id fit) :source]))
           (:fit (get-in (stand-in/publish (signals/new-registry) (stand-in/fit @bundle {:track-id source :seed 7}))
                         [:waveforms (stand-in/waveform-id fit) :source])))
        "a second fit of the same recording publishes the same generator")))

(deftest a-slow-attack-is-one-onset
  (let [slow (vec (for [beat (range 4) [offset level] [[0.0 0.5] [0.0625 1.0] [0.25 0.4] [0.5 0.0]]]
                    [(+ beat offset) level]))
        fit (stand-in/fit (#'grid-test/record-kick slow) {:track-id source})]
    (is (= 4 (:onsets fit)))
    (is (= 1.0 (:period-beats fit)))))

(defn- run-frames
  "Sample the bound model frame by frame, carrying the previous result, with
  energy (a function of beat, or nil) published as audio/energy. Returns
  [beat level gate] per frame."
  [bound beats energy]
  (loop [beats beats previous {} out []]
    (if-let [beat (first beats)]
      (let [model (cond-> bound (energy beat) (assoc-in [:variables :audio/energy] (energy beat)))
            result (sources/sample model {:time-ms (* beat 500.0) :beat beat} previous)]
        (recur (rest beats) result
               (conj out [beat (get-in result [:overrides "0:1" :level]) (get-in result [:sources "0:1" :level :gate])])))
      out)))

(deftest a-gated-stand-in-rests-through-a-breakdown-and-holds-on-stop
  (let [fit (stand-in/fit @bundle {:track-id source :seed 7})
        model (assoc (fixture/model) :waveforms (stand-in/publish (signals/new-registry) fit))
        binding {:type :lfo :waveform (stand-in/waveform-id fit) :phase-reference :transport
                 :period {:beats (stand-in/cycle-beats fit)} :from 0.0 :to 1.0 :gate {:fade-beats 1}}
        bound (sources/bind model {:instance-id "0:1" :param :level :binding binding})
        ungated (sources/bind model {:instance-id "0:1" :param :level :binding (dissoc binding :gate)})
        step 1/12
        beats (mapv #(* step %) (range (* 16 12)))
        ;; Four bars of music, a breakdown from beat 4 to 12, then the drop.
        energy (fn [beat] (if (<= 4 beat 12) 0.05 0.8))
        frames (run-frames bound beats energy)
        plain (run-frames ungated beats energy)
        at (fn [frames beat] (some (fn [[b level gate]] (when (== b beat) [level gate])) frames))]
    (is (= (take 48 (map second plain)) (take 48 (map second frames))) "open: the stand-in pulses untouched")
    (is (every? #(zero? (first (at frames %))) [6.0 7.0 8.0 9.0 10.0 11.0]) "the breakdown rests at :from")
    (is (< (Math/abs (- (/ 5.0 12) (:gain (second (at frames 4.5))))) 1e-9) "a beat-long fade from the frame it closed, not a cut")
    (is (< 0.0 (first (at frames 4.0)) (first (at plain 4.0))) "the fade scales the pulse down")
    (is (= (first (at plain 14.0)) (first (at frames 14.0))) "the drop brings the pulses back")
    (is (= {:open? false :gain 0.0 :variable :audio/energy} (second (at frames 8.0))) "the gate is in the projected source")
    (is (= (run-frames bound beats energy) frames) "the same frames give the same output")
    (testing "stale analyser features open the gate"
      (let [stale (-> bound (assoc-in [:variables :audio :features :time-ms] 1000.0) (assoc :time-ms 5000.0))
            fresh (-> bound (assoc-in [:variables :audio :features :time-ms] 4500.0) (assoc :time-ms 5000.0))]
        (is (= (map second plain) (map second (run-frames stale beats (constantly 0.05)))))
        (is (every? zero? (drop 24 (map second (run-frames fresh beats (constantly 0.05))))))))
    (testing "a rebound waveform starts its gate afresh"
      (let [closed (sources/sample (assoc-in bound [:variables :audio/energy] 0.05) {:time-ms 0 :beat 0.0} {})
            rebound (sources/bind (update bound :revision (fnil inc 0)) {:instance-id "0:1" :param :level :binding (assoc binding :phase 0.5)})
            next (sources/sample (assoc-in rebound [:variables :audio/energy] 0.8) {:time-ms 50 :beat (/ 1.0 12)} closed)]
        (is (= 0.0 (get-in closed [:gates "0:1" :level :gain])))
        (is (= 1.0 (get-in next [:gates "0:1" :level :gain])) "no fade from the old binding's state")))
    (testing "no energy published keeps the gate open"
      (is (= (map second plain) (map second (run-frames bound beats (constantly nil))))))
    (testing "a stopped transport holds the gate's fade and resumes without catching up"
      (let [stopped (concat (map #(* step %) (range 54)) (repeat 30 (* step 54)) (map #(* step %) (range 54 72)))
            gains (map (comp :gain #(nth % 2)) (run-frames bound stopped energy))
            held (take 31 (drop 54 gains))]
        (is (apply = held) "frames at one beat keep the gain")
        (is (< 0.0 (first held) 1.0) "held mid-fade")
        (is (< (Math/abs (- (nth gains (+ 54 31)) (- (first held) step))) 1e-9)
            "the next frame moves one frame's worth")))))

(deftest a-gate-is-validated
  (let [fit (stand-in/fit @bundle {:track-id source :seed 7})
        model (assoc (fixture/model) :waveforms (stand-in/publish (signals/new-registry) fit))
        bind #(sources/bind model {:instance-id "0:1" :param :level
                                   :binding {:type :lfo :waveform (stand-in/waveform-id fit) :from 0.0 :to 1.0 :gate %}})]
    (is (thrown? clojure.lang.ExceptionInfo (bind {:open 0.1 :close 0.3})))
    (is (thrown? clojure.lang.ExceptionInfo (bind {:fade-beats 0})))
    (is (thrown? clojure.lang.ExceptionInfo (bind {:variable "audio/energy"})))
    (is (= {:open 0.4} (get-in (bind {:open 0.4}) [:instances "0:1" :parameter-bindings :level :binding :gate])))))

(deftest the-push-encoder-reading-names-a-stand-in-and-its-rest
  (let [fit (stand-in/fit @bundle {:track-id source :seed 7})
        model (assoc (fixture/model) :waveforms (stand-in/publish (signals/new-registry) fit))
        bound (sources/bind model {:instance-id "0:1" :param :level
                                   :binding {:type :lfo :waveform (stand-in/waveform-id fit) :phase-reference :transport
                                             :period {:beats (stand-in/cycle-beats fit)} :from 0.0 :to 1.0 :gate {}}})
        reading (fn [energy]
                  (let [m (assoc-in bound [:variables :audio/energy] energy)
                        samples (sources/sample m {:time-ms 0 :beat 0.0} {})]
                    ((parameter-display/readings (atom {}) {:model m :parameter-samples samples :modulation-view {}}
                                                 (get-in m [:instances "0:1"]) {} (fn [_] {}))
                     :level)))]
    (is (= {:track-id source :signal :kick-rms} (:source-stand-in (reading 0.8))))
    (is (nil? (:source-resting? (reading 0.8))))
    (is (true? (:source-resting? (reading 0.05))))))
