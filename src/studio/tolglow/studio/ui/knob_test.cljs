(ns tolglow.studio.ui.knob-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.ui.knob :as knob]))

(def bars [1 2 4 6 8 12 16])

(deftest position-interpolates-between-steps-and-clamps
  (is (= 0 (knob/position bars 1)))
  (is (= 2 (knob/position bars 4)))
  (is (= 3.5 (knob/position bars 7)))
  (is (= 0 (knob/position bars 0.5)))
  (is (= 6 (knob/position bars 99)))
  (is (= 0 (knob/position bars nil))))

(deftest value-at-snaps-to-steps-or-fine-units
  (is (= 1 (knob/value-at bars 0 nil)))
  (is (= 16 (knob/value-at bars 1 nil)))
  (is (= 6 (knob/value-at bars 0.5 nil)) "halfway is the fourth of seven steps")
  (is (= 7 (knob/value-at bars (/ 3.5 6) 1)) "Shift lands between steps on a whole unit")
  (is (= 4 (knob/value-at bars (/ 2.2 6) 1))))

(deftest keys-move-by-step-and-shift-by-fine
  (is (= 8 (knob/key-value bars 6 "ArrowUp" false {:fine 1})))
  (is (= 4 (knob/key-value bars 6 "ArrowDown" false {:fine 1})))
  (is (= 7 (knob/key-value bars 6 "ArrowUp" true {:fine 1})))
  (is (= 8 (knob/key-value bars 7 "ArrowUp" false {:fine 1})) "an odd value steps to its neighbour")
  (is (= 6 (knob/key-value bars 7 "ArrowDown" false {:fine 1})))
  (is (= 16 (knob/key-value bars 16 "ArrowUp" false {:fine 1})) "the top step stays")
  (is (= 20 (knob/key-value bars 19 "ArrowUp" true {:fine 1 :max 64})) "Shift goes past the last step up to max")
  (is (= 1 (knob/key-value bars 1 "ArrowDown" true {:fine 1})))
  (is (= 1 (knob/key-value bars nil "Home" false {})))
  (is (nil? (knob/key-value bars 4 "a" false {})))
  (is (= 1500 (knob/key-value bars 1500 "ArrowUp" false {:fine 1})) "a value past the top does not turn down")
  (is (= 16 (knob/key-value bars 1500 "ArrowDown" false {:fine 1})))
  (is (= 1500 (knob/key-value bars 1500 "ArrowUp" true {:fine 1})) "nor past it without :max")
  (is (= 0.25 (knob/key-value bars 0.25 "ArrowDown" false {:fine 1})) "a value below the bottom does not turn up")
  (is (= 1 (knob/key-value bars 0.25 "ArrowUp" false {:fine 1}))))

(deftest labels-show-quarters-as-fractions
  (is (= "¼" (knob/value-label 0.25)))
  (is (= "½" (knob/value-label 0.5)))
  (is (= "⅓" (knob/value-label (/ 1 3))))
  (is (= "" (knob/value-label nil))))

(deftest readout-text-keeps-triplets-and-small-fractions-exact
  (is (= "1/3" (knob/amount-text (/ 1 3))))
  (is (= "4/3" (knob/amount-text (/ 4 3))))
  (is (= "1/8" (knob/amount-text 0.125)))
  (is (= "1.5" (knob/amount-text 1.5)))
  (is (= "2" (knob/amount-text 2)))
  (is (= "250" (knob/amount-text 250)))
  (is (= "0" (knob/amount-text 0)))
  (is (= "1.1" (knob/amount-text 1.1)))
  (is (= "0.1" (knob/amount-text 0.1)))
  (is (= "0.5" (knob/amount-text 0.5 "ms"))))

(deftest typed-amounts-accept-decimals-and-fractions
  (is (= 0.5 (knob/parse-amount " .5 ")))
  (is (= 0.25 (knob/parse-amount "1/4")))
  (is (= 1.5 (knob/parse-amount "3 / 2")))
  (is (nil? (knob/parse-amount "1/0")))
  (is (nil? (knob/parse-amount "1/")))
  (is (nil? (knob/parse-amount "-2")))
  (is (nil? (knob/parse-amount "1/0.0")))
  (is (nil? (knob/parse-amount (apply str (repeat 400 "9")))))
  (is (= 0.125 (knob/number-value {:numerator "1" :denominator "8"})))
  (is (= 2 (knob/number-value "2")))
  (is (nil? (knob/number-value {:beats 1}))))

(deftest a-second-readout-tap-resets-to-the-given-default-or-a-neutral-step
  (is (= 2 (knob/default-value [1 2 4] 2)))
  (is (= 0 (knob/default-value [0 0.25 1 4] nil)))
  (is (= 1 (knob/default-value [0.25 0.5 1 2] nil)))
  (is (= 4 (knob/default-value [4 8 16] nil))))
