(ns tolglow.studio.ui.glass-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [tolglow.studio.ui.glass :as glass]))

(deftest squircle-rises-from-the-edge-to-the-flat-top
  (is (= 0 (glass/squircle 0)))
  (is (= 1 (glass/squircle 1)))
  (is (apply < (map glass/squircle [0 0.1 0.3 0.6 0.9 1]))))

(deftest refraction-shifts-inward-and-vanishes-at-both-ends
  (let [p (glass/displacement-profile {:bezel 15 :depth 28 :ior 1.5})
        peak (reduce max p)]
    (is (= 128 (count p)))
    (is (every? #(>= % 0) p) "a convex bezel bends rays inward only")
    (is (< (.indexOf (clj->js p) peak) 32) "strongest in the outer quarter, where the bezel is steep")
    (is (< (first p) peak) "rises from the thin outer edge")
    (is (< (last p) (* 0.05 peak)) "the flat top doesn't refract")
    (testing "a denser glass bends more"
      (is (< peak (reduce max (glass/displacement-profile {:bezel 15 :depth 28 :ior 2.0})))))
    (testing "air bends nothing"
      (is (every? #(< (js/Math.abs %) 1.0e-9) (glass/displacement-profile {:bezel 15 :depth 28 :ior 1}))))))

(defn- pixel [data w x y]
  (let [i (* 4 (+ x (* y w)))]
    [(aget data i) (aget data (+ i 1)) (aget data (+ i 2)) (aget data (+ i 3))]))

(deftest map-points-inward-from-each-edge-and-is-neutral-inside
  (let [w 40 h 30
        data (js/Uint8ClampedArray. (* 4 w h))
        profile (glass/displacement-profile {:bezel 8 :depth 12 :ior 1.5})
        peak (glass/fill-map! data w h {:radius 1 :bezel 8 :profile profile})
        [lr lg] (pixel data w 3 15)
        [rr rg] (pixel data w 36 15)
        [tr tg] (pixel data w 20 3)
        [br bg] (pixel data w 20 26)]
    (is (= peak (reduce max profile)))
    (is (= [128 128 128 255] (pixel data w 20 15)) "flat interior")
    (is (and (> lr 128) (= 128 lg)) "left edge samples to the right")
    (is (and (< rr 128) (= 128 rg)) "right edge samples to the left")
    (is (and (= 128 tr) (> tg 128)) "top edge samples downward")
    (is (and (= 128 br) (< bg 128)) "bottom edge samples upward")
    (is (= (- lr 128) (- 128 rr)) "left and right mirror")))

(deftest lengths-convert-from-rem-em-and-px
  (is (= 28 (glass/length->px "2rem" 14 16)))
  (is (= 32 (glass/length->px " 2em" 14 16)))
  (is (= 3 (glass/length->px "3px" 14 16)))
  (is (= 1.5 (glass/length->px "1.5" 14 16)))
  (is (= 0 (glass/length->px "" 14 16))))

(deftest round-corners-refract-along-the-curve
  (let [w 40 h 30
        data (js/Uint8ClampedArray. (* 4 w h))
        profile (glass/displacement-profile {:bezel 4 :depth 6 :ior 1.5})
        _ (glass/fill-map! data w h {:radius 10 :bezel 4 :profile profile})
        [r g] (pixel data w 4 4)]
    (is (and (> r 128) (> g 128)) "the curve sits further than the bezel from both straight edges")))
