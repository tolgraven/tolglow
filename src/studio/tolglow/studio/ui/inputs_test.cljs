(ns tolglow.studio.ui.inputs-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.ui.inputs :as inputs]))

(deftest field-keeps-title-and-control-and-merges-props-last
  (let [control [:input {:id "x"}]]
    (is (= [:label.field {:for "x"} [:span.field__title "Session"] control]
           (inputs/<field> {:title "Session" :for "x"} control)))
    (is (= [:label.field {:for "x" :class "wide" :data-k "v"} [:span.field__title "S"] control]
           (inputs/<field> {:title "S" :for "x" :class "wide" :props {:data-k "v"}} control)))))
