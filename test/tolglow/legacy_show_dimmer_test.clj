(ns tolglow.legacy-show-dimmer-test
  (:require [afterglow.control.devices.expressive :as mapping]
            [afterglow.control.parameter-edit :as parameter-edit]
            [clojure.test :refer [deftest is testing]]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.show :as show]))

(def ^:private model (delay (legacy/model)))

(def ^:private source {:adapter :repl :session-id "legacy-show-dimmer-test"})

(def ^:private beat-ms (/ 60000.0 124))

(defn- cells-of [page-id]
  (into {} (comp (filter #(= page-id (:page %))) (map (juxt :at identity))) legacy/cells))

(def ^:private every-pad (set (for [x (range 8) y (range 8)] [x y])))

(defn- skipped [page-id] (set (keep (fn [[at c]] (when (:skip c) at)) (cells-of page-id))))

(defn- cue [id] (get-in @model [:registry :cues id]))

(defn- effect-of [id] (get-in @model [:registry :effects (:effect-id (cue id))]))

(deftest every-legacy-pad-is-imported-or-skipped
  (testing "both instances fill all 64 pads: strobes on row 0, a dimmer per param type above"
    (is (= every-pad (set (keys (cells-of :main-dimmer)))))
    (is (= every-pad (set (keys (cells-of :main-dimmer-units))))))
  (testing "page [0 0] skips the :cob, :strip and :tube columns and the strobe-colour pad"
    (is (= (into #{[7 0]} (for [x [4 5 6] y (range 8)] [x y])) (skipped :main-dimmer))))
  (testing "page [1 0] skips :moving-3, :moving-4 and the strobe-colour pad"
    (is (= (into #{[7 0]} (for [x [2 3] y (range 8)] [x y])) (skipped :main-dimmer-units))))
  (testing "columns follow the group order, rows the param types"
    (let [main (cells-of :main-dimmer) units (cells-of :main-dimmer-units)]
      (is (= [:dimmer-strobe-all :dimmer-strobe-moving :dimmer-strobe-moving-mini :dimmer-strobe-wash]
             (map #(:cue-id (main [% 0])) (range 4))))
      (is (= [:dimmer-held-all :dimmer-level-all :dimmer-random-all :dimmer-sawtooth-all
              :dimmer-triangle-all :dimmer-sine-all :dimmer-square-all]
             (map #(:cue-id (main [0 %])) (range 1 8))))
      (is (= [:dimmer-held-all-2 :dimmer-square-all-2] (map #(:cue-id (main [7 %])) [1 7]))
          "Column 7 is the all-fixture param column again")
      (is (= :dimmer-sine-moving-mini-3-units (:cue-id (units [6 6]))))
      (is (= :dimmer-sine-all-units (:cue-id (units [7 6])))
          "main-dimmer read :globals?, so :globals false left the global column on page [1 0]")))
  (testing "the Tolglow page puts each cue on its legacy pad, rows counted from the top"
    (is (= :dimmer-strobe-wash (get-in @model [:pages :main-dimmer :cells [3 7]])))
    (is (= :dimmer-held-moving-2-units (get-in @model [:pages :main-dimmer-units :cells [1 6]])))))

(deftest cues-keep-legacy-priorities-colours-and-hold
  (is (every? #(= 11000 (:priority (cue %))) [:dimmer-strobe-all :dimmer-strobe-moving-1-units]))
  (is (every? #(= 10 (:priority (cue %))) [:dimmer-sine-all :dimmer-sine-all-2 :dimmer-held-wash]))
  (is (= [:held :held nil] (map #(:launch-mode (cue %)) [:dimmer-strobe-all :dimmer-held-all :dimmer-level-all])))
  (is (= ["#9f79ee" "#eedfcc" "#ffffff" "#eecfa1"]
         (map #(:swatch (cue %)) [:dimmer-strobe-all :dimmer-held-all :dimmer-level-all :dimmer-sine-all])))
  (is (= ["All Strobe" "Moving-mini Sine" "Moving-1 Held"]
         (map #(:name (cue %)) [:dimmer-strobe-all :dimmer-sine-moving-mini :dimmer-held-moving-1-units])))
  (is (= rig/all-fixtures (:targets (effect-of :dimmer-sine-all))))
  (is (= (rig/groups :wash) (:targets (effect-of :dimmer-sine-wash)))))

(defn- run
  "Launch `[cue-id params]` pairs in order on a fresh runtime and return a
  snapshot at each of `times` (ms)."
  [launches times]
  (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
    (try
      (let [receipts (mapv (fn [[id params]]
                             (show/submit! runtime (cond-> {:op :cue/launch :cue-id id :source source}
                                                     params (assoc :launch {:params params}))))
                           launches)
            snapshots (mapv (fn [t] (show/tick! runtime t) (show/snapshot runtime)) times)]
        ;; The owner answers a launch on its next tick, so read receipts after ticking.
        (doseq [[[id] receipt] (map vector launches receipts)]
          (is (= :accepted (:status (deref receipt 1000 :no-answer))) (str id)))
        snapshots)
      (finally (show/stop! runtime)))))

(defn- value [snapshot id attribute] (get-in snapshot [:output :values id attribute]))

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 1.0e-6))

(deftest every-dimmer-page-cue-launches-without-faults
  (doseq [page [:main-dimmer :main-dimmer-units]
          :let [ids (vec (distinct (keep :cue-id (vals (cells-of page)))))
                snapshots (run (map vector ids) (range 0 4000 250))]]
    (is (= (if (= page :main-dimmer) 39 47) (count ids)))
    (is (empty? (distinct (keep (comp :message :fault) (mapcat :instances snapshots)))) (str page))
    (is (pos? (value (peek snapshots) :wash-1 :intensity)))))

(deftest dimmer-oscillators-follow-afterglows-shapes
  (testing "sine over four beats: 0 on the bar, full at beat 2, half at beats 1 and 3"
    (let [s (run [[:dimmer-sine-all]] (map #(* % beat-ms) [0 1 2 3]))]
      (is (every? true? (map near? (map #(value % :wash-1 :intensity) s) [0.0 0.5 1.0 0.5])))
      (is (near? 1.0 (value (nth s 2) :moving-mini-4 :intensity)) "All fixtures follow it")))
  (testing "min, max, gain and offset: offset * max + gain * value, clamped to min..max"
    (let [s (run [[:dimmer-sine-wash {:min 0.2 :max 0.8 :offset 0.5}]] [0 (* 2 beat-ms)])]
      (is (near? 0.6 (value (first s) :wash-1 :intensity)) "0.4 + 0.2 at the trough")
      (is (near? 0.8 (value (second s) :wash-1 :intensity)) "1.2 clamped to max")))
  (testing "the sawtooth falls by default (:down) and rises with :down 0"
    (let [at-beat-1 (fn [params] (value (second (run [[:dimmer-sawtooth-wash params]] [0 beat-ms])) :wash-1 :intensity))]
      (is (near? 0.75 (at-beat-1 nil)))
      (is (near? 0.25 (at-beat-1 {:down 0.0})))))
  (testing "the square is on for the first 1/width of each cycle"
    (let [s (run [[:dimmer-square-wash {:width 2.0}]] (map #(* % beat-ms) [0.5 1.5 2.5 3.5]))]
      (is (= [1.0 1.0 0.0 0.0] (map #(value % :wash-1 :intensity) s)))))
  (testing "triangle at a quarter cycle with beats 2 / cycles 1"
    (is (near? 1.0 (value (second (run [[:dimmer-triangle-moving {:beats 2.0}]] [0 beat-ms])) :moving-1 :intensity))))
  (testing "the level knob and alpha"
    (let [s (peek (run [[:dimmer-level-moving-mini {:level 0.5 :alpha 0.5}] [:dimmer-level-moving {:level 0.1}]]
                       [0 25]))]
      (is (near? 0.25 (value s :moving-mini-2 :intensity)))
      (is (near? 0.1 (value s :moving-1 :intensity)) "Each cue only its group")))
  (testing "level starts at the legacy 200 of 255"
    (is (near? (/ 200.0 255.0) (value (peek (run [[:dimmer-level-all]] [0 25])) :wash-2-1 :intensity))))
  (testing "dimmers combine highest-takes-precedence, as Afterglow's HTP dimmer-effect"
    ;; Different columns: a column's rows share a legacy effect key and end each other.
    (let [s (peek (run [[:dimmer-level-wash {:level 0.6}] [:dimmer-held-all {:level 0.3}]] [0 25]))]
      (is (near? 0.6 (value s :wash-1 :intensity)))
      (is (near? 0.3 (value s :moving-1 :intensity)) "the all-fixture pad runs too")))
  (testing "random holds a hashed level per step from launch and the seed replays it"
    ;; The first tick is the launch; steps last beats / cycles = 4 beats.
    (let [levels (fn [seed] (mapv #(value % :wash-1 :intensity)
                                  (run [[:dimmer-random-wash {:seed seed :fade-fraction 0.0}]]
                                       (map #(* % beat-ms) [0 0.5 3.5 4.5 8.5]))))
          a (levels 1.0)]
      (is (= (a 1) (a 2)) "One value through a four-beat step")
      (is (= 3 (count (distinct (subvec a 2)))) "and a new one each step")
      (is (= a (levels 1.0)))
      (is (not= a (levels 2.0))))))

(deftest strobes-drive-each-fixtures-strobe-channel
  (let [s (peek (run [[:dimmer-strobe-all {:level 50.0}] [:dimmer-level-wash {:level 0.2}]] [0 25]))]
    (testing "full dimmers (over a 0.2 level cue) in the legacy grey of :lightness"
      (is (near? 0.2 (value (peek (run [[:dimmer-level-wash {:level 0.2}]] [0 25])) :wash-1 :intensity))
          "The level cue alone")
      (is (= 1.0 (value s :wash-1 :intensity)))
      (is (= [0.9 0.9 0.9] (value s :moving-1 :emitted-color))))
    (testing ":level percent of each fixture's strobe span, as Afterglow's function-effect"
      (is (near? (/ (+ 11 (* 0.5 239)) 255.0) (value s :wash-1 :strobe)))
      (is (near? (/ (+ 10 (* 0.5 245)) 255.0) (value s :moving-mini-1 :strobe)))
      (is (near? (/ (+ 16 (* 0.5 115)) 255.0) (value s :moving-2 :shutter)) "The beam's shutter strobe band")))
  (testing "a group strobe leaves the other fixtures alone"
    (let [s (peek (run [[:dimmer-strobe-moving-1-units]] [0 25]))]
      (is (near? 1.0 (value s :moving-1 :strobe)) "Velocity 127 by default: the top of the span")
      (is (zero? (value s :wash-1 :strobe)))))
  (testing ":lightness sets the strobe's grey"
    (let [s (peek (run [[:dimmer-strobe-wash {:lightness 0.5}]] [0 25]))]
      (is (= [0.5 0.5 0.5] (value s :wash-3 :emitted-color))))))

(deftest min-above-max-never-faults
  ;; tolglow.util/clamp gave :max for values at or above it, else :min.
  (doseq [type ["sine" "sawtooth" "triangle" "square" "random"]
          :let [id (keyword (str "dimmer-" type "-wash"))
                snapshots (run [[id {:min 0.8 :max 0.3}]] (map #(* % beat-ms) [0 0.5 1 1.5 2 3]))]]
    (is (empty? (keep (comp :message :fault) (mapcat :instances snapshots))) (str id))
    (is (every? #(contains? #{0.3 0.8} (/ (Math/round (* 100.0 (value % :wash-1 :intensity))) 100.0)) snapshots)
        (str id " sits on :min or :max"))))

(deftest velocity-sets-strobe-and-held-levels
  (doseq [id [:dimmer-strobe-all :dimmer-held-all]
          :let [schemas (:params (effect-of id))
                [low high] (get-in schemas [:level :bounds])]]
    (testing "a Push pad's velocity sets the level at launch"
      (is (= {:level (+ low (* 0.5 (- high low)))} (parameter-edit/velocity-values (effect-of id) 0.5))))
    (testing "the expressive mapping reads velocity as Strike and aftertouch as Pressure"
      (is (= #{:strike :pressure}
             (set (keep #(when (= :level (:param %)) (:axis %))
                        (:mappings (mapping/plan schemas #{:strike :pressure}))))))))
  (is (empty? (parameter-edit/velocity-values (effect-of :dimmer-level-all) 0.5))
      "The level row has no velocity"))
