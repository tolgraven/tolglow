(ns tolglow.automation.palette-fit-test
  "Palette fit by OKLCH hue (#827): reference hues, neutral handling, wrap-around
  and the palette shapes auto mode and personalities use."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.automation.palette-fit :as fit]))

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 0.05))

(deftest oklch-matches-the-reference-primaries
  ;; Björn Ottosson's published OKLCH hues for the sRGB primaries.
  (is (near? 29.23 (nth (fit/oklch [1 0 0]) 2)))
  (is (near? 142.50 (nth (fit/oklch [0 1 0]) 2)))
  (is (near? 264.05 (nth (fit/oklch [0 0 1]) 2)))
  (is (near? 1.0 (first (fit/oklch [1 1 1]))))
  (is (< (second (fit/oklch [0.5 0.5 0.5])) 1e-6)))

(deftest neutrals-and-tints
  (is (fit/neutral? [1 1 1]))
  (is (fit/neutral? [0.96 0.96 0.92]) "a warm white has no usable hue")
  (is (not (fit/neutral? [1.0 0.8 0.8])) "a pale pink still has one"))

(deftest hue-distance-wraps
  (is (= 20.0 (fit/hue-distance 350 10)))
  (is (= 180.0 (fit/hue-distance 0 180)))
  (is (= 0.0 (fit/hue-distance 720 0))))

(def ^:private festival
  [[1.0 0.2 0.15] {:split [[1.0 0.82 0.1] [0.1 0.3 0.9]]} [0.96 0.96 0.92]])

(deftest palettes-in-every-shape-read-as-colours
  (is (= 4 (count (fit/palette-colors festival))))
  (is (= [[0.2 0.9 0.8] [0.3 0.4 1.0]]
         (fit/palette-colors [{:gradient [{:position 0.0 :color [0.2 0.9 0.8]} {:position 1.0 :color [0.3 0.4 1.0]}]}])))
  (is (= [[1 0 0]] (fit/palette-colors [{:color [1 0 0] :weight 2} {:color "red"}])) "unreadable entries are left out"))

(deftest colours-fit-by-hue-within-the-tolerance
  (let [p (fit/palette-colors festival)]
    (is (fit/fits? p [1 0.1 0.05]) "a deeper red is near the palette red")
    (is (not (fit/fits? p [0 1 0])) "green is about 42 degrees from the nearest entry")
    (is (fit/fits? p [0 1 0] 45.0) "a wider tolerance takes it")
    (is (fit/fits? p [1 1 1]) "white fits a palette with a neutral entry")
    (is (= 0.5 (fit/fit-score p [[1 0 0] [0 1 0]])))
    (is (= 1.0 (fit/fit-score p [])) "nothing to judge")
    (testing "a palette with no neutral refuses white, and an all-neutral one refuses colour"
      (is (= 180.0 (fit/distance [[1 0 0]] [1 1 1])))
      (is (= 180.0 (fit/distance [[1 1 1]] [1 0 0]))))
    (is (nil? (fit/distance [] [1 0 0])) "an empty palette constrains nothing")
    (is (fit/fits? [] [0 1 0]))))
