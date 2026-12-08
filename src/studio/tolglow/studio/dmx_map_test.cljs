(ns tolglow.studio.dmx-map-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.dmx-map :as dmx-map]))

(def fixtures
  [{:id "par-1" :universe 0 :address 1 :channels {:red 1 :green 2 :blue 3 :white 4 :dimmer 5}}
   {:id :spot :name "Spot left" :universe 0 :address 7 :footprint 8
    :channels {:pan [1 2] :tilt {:offset 3 :fine-offset 4 :inverted-from 255} :strobe 6}}
   {:id "wrap" :universe 0 :address 511 :channels {:red 1 :green 2 :blue 3 :uv 4}}
   {:id "other" :universe 3 :address 1 :channels {:dimmer 1}}
   {:id "broken" :address 20 :channels {:dimmer 1}}])

(deftest slots-follow-the-patch-compiler-addressing
  (let [u0 (dmx-map/universe-slots fixtures 0)
        u1 (dmx-map/universe-slots fixtures 1)]
    (is (= 512 (count u0)))
    (is (= {:fixture 0 :id "par-1" :name nil :attribute :red :part :coarse} (nth u0 0)))
    (is (= [:dimmer :coarse] ((juxt :attribute :part) (nth u0 4))))
    (is (nil? (nth u0 5)) "gap between fixtures stays empty")
    (is (= [:pan :coarse] ((juxt :attribute :part) (nth u0 6))))
    (is (= [:pan :fine] ((juxt :attribute :part) (nth u0 7))))
    (is (= [:tilt :fine] ((juxt :attribute :part) (nth u0 9))))
    (is (= [nil :reserved] ((juxt :attribute :part) (nth u0 10))) "footprint channel without an attribute")
    (is (= [:strobe :coarse] ((juxt :attribute :part) (nth u0 11))))
    (is (= [nil :reserved] ((juxt :attribute :part) (nth u0 13))))
    (is (nil? (nth u0 14)) "footprint ends at its span")
    (is (= "Spot left" (:name (nth u0 6))))
    (is (= [:red :green] (map :attribute (subvec u0 510 512))))
    (is (= [:blue :uv] (map :attribute (subvec u1 0 2))) "a span crossing 512 continues in the next universe")
    (is (every? nil? (subvec u1 2)))
    (is (not-any? #(= "broken" (:id %)) u0) "fixtures without a universe are skipped")))

(deftest runs-cut-at-row-ends-and-mark-continuations
  (let [u0 (dmx-map/universe-slots fixtures 0)
        runs (dmx-map/bank-runs u0 0)
        last-bank (dmx-map/bank-runs u0 448)]
    (is (= [{:fixture 0 :id "par-1" :name nil :row 0 :column 0 :span 5 :continued? false :continues? false}
            {:fixture 1 :id :spot :name "Spot left" :row 0 :column 6 :span 2 :continued? false :continues? true}
            {:fixture 1 :id :spot :name "Spot left" :row 1 :column 0 :span 6 :continued? true :continues? false}]
           runs))
    (is (= [{:fixture 2 :id "wrap" :name nil :row 7 :column 6 :span 2 :continued? false :continues? false}]
           last-bank) "the next universe is out of view, so the run does not claim to continue")
    (is (= "1–64: par-1, Spot left" (dmx-map/bank-label u0 0)))
    (is (= "65–128" (dmx-map/bank-label u0 1)))))

(deftest channel-styles-separate-colour-from-function
  (is (= {:kind :emitter :label "UV" :tint "oklch(.6 .14 300)"} (dmx-map/channel-style :uv)))
  (is (= :intensity (:kind (dmx-map/channel-style :dimmer))))
  (is (= [:position :x] ((juxt :kind :axis) (dmx-map/channel-style :pan))))
  (is (= [:position :y] ((juxt :kind :axis) (dmx-map/channel-style :tilt))))
  (is (= :control (:kind (dmx-map/channel-style :pan-tilt-speed))))
  (is (= :control (:kind (dmx-map/channel-style :movement-speed))))
  (is (= [:strobe "Shutter"] ((juxt :kind :label) (dmx-map/channel-style :shutter))))
  (is (= [:beam "Focus"] ((juxt :kind :label) (dmx-map/channel-style :focus))))
  (is (= [:color "Sat"] ((juxt :kind :label) (dmx-map/channel-style :saturation))))
  (is (= [:beam "Gobo"] ((juxt :kind :label) (dmx-map/channel-style :gobo))))
  (is (= [:beam "GR"] ((juxt :kind :label) (dmx-map/channel-style :gobo-rotation))))
  (is (= :hue (:kind (dmx-map/channel-style :hue))))
  (is (= :color (:kind (dmx-map/channel-style :color-wheel-hue))))
  (is (= [:control "Func" "settings-2"] ((juxt :kind :label :icon) (dmx-map/channel-style :functions))))
  (is (= "Warm white" (dmx-map/label :warm-white))))
