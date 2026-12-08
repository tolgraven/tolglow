(ns tolglow.legacy-show-colors-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.effects :as fx]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.registry :as registry]
            [tolglow.show :as show]))

(def ^:private base-color [0.8 0.2 0.2])

(def ^:private model
  "The legacy show plus a red wash on every fixture at priority -1, for the
  modulator cues that grade the colour beneath them."
  (delay (-> (legacy/model)
             (update :registry registry/publish :effects
                     (fx/effect :test-base {:targets rig/all-fixtures} (fx/color base-color) (fx/intensity 1.0)))
             (update :registry registry/publish :cues
                     {:id :test-base :version 1 :effect-id :test-base :params {} :priority -1}))))

(def ^:private source {:adapter :repl :session-id "legacy-show-colors-test"})

(def ^:private beat-ms (/ 60000.0 124))

(defn- cells-of [page-id]
  (into {} (comp (filter #(= page-id (:page %))) (map (juxt :at identity))) legacy/cells))

(defn- imported [page-id] (set (keep (fn [[at c]] (when (:cue-id c) at)) (cells-of page-id))))

(defn- cue [id] (get-in @model [:registry :cues id]))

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

(defn- faults [snapshots] (distinct (keep (comp :message :fault) (mapcat :instances snapshots))))

(defn- close? [a b] (every? #(< (Math/abs (double %)) 1.0e-3) (map - a b)))

(deftest pads-land-where-the-legacy-pages-put-them
  (let [grid (fn [xs ys] (set (for [x xs y ys] [x y])))]
    (testing "colour: all fixtures, moving, moving-mini and wash columns; cob, strip, tube skipped"
      (is (= (grid (range 4) (range 8)) (imported :color)))
      (is (= (grid (range 4 7) (range 8)) (set (keep (fn [[at c]] (when (:skip c) at)) (cells-of :color))))))
    (testing "colour units: moving-3 and moving-4 skipped"
      (is (= (grid [0 1 4 5 6 7] (range 8)) (imported :color-units))))
    (testing "modulator: four transform pads"
      (is (= #{[3 4] [3 2] [3 1] [3 0]} (imported :modulator))))
    (testing "channels: red, green, blue and white columns; amber and uv never patched"
      (is (= (grid (range 4) (range 7)) (imported :channels-color)))
      (is (= (grid [4 5] (range 7)) (set (keep (fn [[at c]] (when (:skip c) at)) (cells-of :channels-color))))))
    (testing "global channels: pan, tilt, white and strobe; fog, movement speed and focus skipped"
      (is (= (grid [2 3 4 5] (range 7)) (imported :channels-global))))
    (testing "pixTol channels are all skipped"
      (is (empty? (imported :channels-pixtol)))
      (is (= 56 (count (cells-of :channels-pixtol)))))))

(deftest colour-cues-keep-the-legacy-priority-and-colour
  (let [id (fn [page at] (:cue-id ((cells-of page) at)))]
    (is (= [0 0 6 21] (map #(:priority (cue (id :color %))) [[0 0] [0 7] [3 2] [3 7]])) "column times row")
    (is (= "#4169e1" (:swatch (cue (id :color [0 0])))) "Row 0 is royal blue")
    (let [[s] (run [[(id :color [3 3])]] [25])]
      (is (close? (colors/rgb :red) (value s :wash-1 :emitted-color)) "The wash column's red, saturation capped")
      (is (= [0.0 0.0 0.0] (value s :moving-1 :emitted-color)) "and nothing else"))
    (let [[s] (run [[(id :color [0 3]) {:alpha 0.5}]] [25])]
      (is (close? (mapv #(* 0.5 %) (colors/rgb :red)) (value s :moving-2 :emitted-color)) ":alpha fades it"))))

(deftest every-cue-launches-without-faults
  (doseq [page [:color :color-units :modulator :channels-color :channels-global]
          [_ {:keys [cue-id]}] (cells-of page) :when cue-id
          :let [snapshots (run [[:test-base] [cue-id]] (map #(* % beat-ms) [0 1 2 3]))]]
    (is (empty? (faults snapshots)) (str cue-id))))

(deftest modulator-cues-grade-the-colour-beneath
  (let [base (fn [s] (value s :wash-1 :emitted-color))]
    (testing "the hue sine turns the hue, starting at :min (-30 degrees)"
      (let [[start quarter] (run [[:test-base] [:modulator-hue-sine]] [0 (Math/round beat-ms)])]
        (is (not (close? base-color (base start))) "-30 degrees at the start of the cycle")
        (is (< (Math/abs (- (apply max (base start)) (apply max base-color))) 1.0e-3) "keeping the value")
        (is (not= (base start) (base quarter)))))
    (testing "the saturation saw saturates the colour more as it rises"
      (let [[start late] (run [[:test-base] [:modulator-saturation-saw]] [0 (Math/round (* 3.5 beat-ms))])
            saturation (fn [c] (let [hi (apply max c)] (/ (- hi (apply min c)) hi)))]
        (is (close? base-color (base start)) "The saw starts at :min 0")
        (is (< (saturation base-color) (saturation (base late))))))
    (testing "the saturation square saturates for :width of the cycle, then turns grey"
      (let [[on off] (run [[:test-base] [:modulator-saturation-square]] [25 (Math/round (* 2 beat-ms))])]
        (is (< (second (base on)) 0.2) "Saturation rises toward the floor of 1")
        (is (close? [0.8] [(first (base on))]) "keeping the value")
        (is (apply = (map #(/ (Math/round (* 1000.0 %)) 1000.0) (base off))) "grey")))
    (testing "HSL takes away lightness where it is negative and turns hue"
      (let [[s] (run [[:test-base] [:modulator-hsl {:lightness -0.5}]] [25])]
        (is (close? (mapv #(* 0.5 %) base-color) (base s))))
      (let [[s] (run [[:test-base] [:modulator-hsl {:hue 1.0}]] [25])]
        (is (close? [0.8 0.77296 0.2] (base s)) "One radian (57.3 degrees) turns red toward yellow")))))

(deftest channel-cues-write-raw-channels
  (let [id (fn [page at] (:cue-id ((cells-of page) at)))]
    (testing "the global pan column's level row sets every moving head's pan"
      (let [[s] (run [[(id :channels-global [2 1]) {:level 0.25}]] [25])]
        (is (close? [0.25] [(value s :moving-1 :pan)]))
        (is (close? [0.25] [(value s :moving-mini-3 :pan)]))
        (is (nil? (value s :wash-1 :pan)))))
    (testing "the red column's sine swings each head's red emitter between :min and :max"
      (let [snapshots (run [[(id :channels-color [0 5]) {:min 0.2 :max 0.6}]] (map #(* % beat-ms) [0 1 2 3]))
            values (map #(first (value % :wash-1 :emitted-color)) snapshots)]
        (is (close? [0.2 0.4 0.6 0.4] values) (pr-str (get-in (first snapshots) [:output :values :wash-1])))))
    (testing "the strobe column reaches only heads with a strobe channel"
      (let [[s] (run [[(id :channels-global [5 1]) {:level 0.5}]] [25])]
        (is (close? [0.5] [(value s :wash-1 :strobe)]))
        (is (nil? (value s :moving-2 :strobe)) "The beam strobes on its shutter channel")))))
