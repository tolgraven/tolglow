(ns tolglow.studio.ui.inputs-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.ui.inputs :as inputs]))

(deftest field-keeps-title-and-control-and-merges-props-last
  (let [control [:input {:id "x"}]]
    (is (= [:label.field {:for "x" :style {"--field-title-ch" 7}} [:span.field__title "Session"] control]
           (inputs/<field> {:title "Session" :for "x"} control)))
    (is (= [:label.field {:for "x" :class "wide" :style {"--field-title-ch" 1} :data-k "v"} [:span.field__title "S"] control]
           (inputs/<field> {:title "S" :for "x" :class "wide" :props {:data-k "v"}} control)))))

(deftest field-hands-its-title-length-to-css
  (is (= 0 (get-in (inputs/<field> {:title nil} [:input]) [1 :style "--field-title-ch"]))))
