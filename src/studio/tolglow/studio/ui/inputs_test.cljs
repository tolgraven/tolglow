(ns tolglow.studio.ui.inputs-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.ui.inputs :as inputs]))

(deftest field-keeps-title-and-control-and-merges-props-last
  (let [control [:input {:id "x"}]]
    (is (= [:label.field {:for "x" :style {"--field-title-ch" 7}} [:span.field__title "Session"] control]
           (inputs/<field> {:title "Session" :for "x"} control)))
    (is (= [:label.field {:for "x" :class "wide" :data-k "v" :style {"--field-title-ch" 1}} [:span.field__title "S"] control]
           (inputs/<field> {:title "S" :for "x" :class "wide" :props {:data-k "v"}} control)))))

(deftest field-hands-its-title-length-to-css
  (is (= 0 (get-in (inputs/<field> {:title nil} [:input]) [1 :style "--field-title-ch"]))))

(deftest field-keeps-caller-style-beside-title-length
  (is (= {"--x" 1 "--field-title-ch" 2}
         (get-in (inputs/<field> {:title "ab" :props {:style {"--x" 1}}} [:input]) [1 :style]))))
