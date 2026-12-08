(ns tolglow.studio.ui.dropdown-test
  (:require [cljs.test :refer [deftest is testing]]
            [tolglow.studio.ui.dropdown :as dropdown]))

(def items
  [{:kind :group :label "Warm"}
   {:kind :option :label "Amber" :index 0}
   {:kind :option :label "Apricot" :index 1 :disabled? true}
   {:kind :option :label "Blush" :index 2}
   {:kind :group :label "Cold"}
   {:kind :option :label "Azure" :index 3}
   {:kind :option :label "blue hour" :index 4}])

(deftest stepping-skips-labels-and-disabled-options
  (is (= 3 (dropdown/step items 1 1)) "over the disabled option")
  (is (= 5 (dropdown/step items 3 1)) "over the group label")
  (is (= 1 (dropdown/step items 3 -1)))
  (is (= 6 (dropdown/step items 6 1)) "stops at the last option")
  (is (= 1 (dropdown/step items 1 -1)) "stops at the first option")
  (is (= 6 (dropdown/step items 1 10)) "a page lands on the end, not past it")
  (is (= 1 (dropdown/step items nil 1)) "from nothing, down is the first option")
  (is (= 6 (dropdown/step items nil -1)) "from nothing, up is the last option")
  (is (nil? (dropdown/step [{:kind :group :label "Empty"}] nil 1))))

(deftest the-ends-are-choosable-options
  (is (= 1 (dropdown/edge items :first)))
  (is (= 6 (dropdown/edge items :last))))

(deftest typing-finds-the-next-option-by-its-start
  (is (= 5 (dropdown/typeahead items 1 "a")) "one letter moves to the next match, skipping the disabled one")
  (is (= 1 (dropdown/typeahead items 5 "a")) "and wraps round")
  (is (= 5 (dropdown/typeahead items 1 "aa")) "a repeated letter keeps cycling")
  (is (= 5 (dropdown/typeahead items 1 "az")) "more letters narrow the match")
  (is (= 3 (dropdown/typeahead items 3 "bl")) "and stay on the current option while it still matches")
  (is (= 6 (dropdown/typeahead items 3 "blue")))
  (is (= 6 (dropdown/typeahead items nil "BLUE")) "case does not matter")
  (is (nil? (dropdown/typeahead items 1 "z")))
  (is (nil? (dropdown/typeahead items 1 ""))))

(deftest the-list-goes-where-there-is-room
  (let [view {:vw 1000 :vh 800}
        list {:natural 300 :width 200 :margin 8}]
    (testing "below, flush with the control"
      (is (= {:side :below :max-height 300 :left 100 :top 240 :bottom nil}
             (dropdown/placement {:top 200 :bottom 240 :left 100} view list))))
    (testing "above when it does not fit below and there is more room above"
      (is (= {:side :above :max-height 300 :left 100 :top nil :bottom 200}
             (dropdown/placement {:top 600 :bottom 640 :left 100} view list))))
    (testing "the taller side, and only as tall as the room there"
      (is (= {:side :below :max-height 452 :left 100 :top 340 :bottom nil}
             (dropdown/placement {:top 300 :bottom 340 :left 100} view (assoc list :natural 900))))
      (is (= {:side :above :max-height 392 :left 100 :top nil :bottom 400}
             (dropdown/placement {:top 400 :bottom 440 :left 100} view (assoc list :natural 900)))))
    (testing "never past the right edge, never past the left margin"
      (is (= 792 (:left (dropdown/placement {:top 0 :bottom 40 :left 950} view list))))
      (is (= 8 (:left (dropdown/placement {:top 0 :bottom 40 :left -20} view list)))))))
