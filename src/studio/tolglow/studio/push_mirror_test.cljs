(ns tolglow.studio.push-mirror-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.push-mirror :as push-mirror]))

(deftest the-panel-lists-each-push-3-with-its-button-colours
  (let [db {:server-projection {:view {:status {:controller-sessions {"p3" :push-3 "p2" :push-2 "m" :midi}
                                                :push-buttons {"p3" {"lock" "#ff0000" :new "#14191e"}}
                                                :push-modes {"p3" :push/cue-grid}}}}}]
    (is (= [["p3" {:lock "#ff0000" :new "#14191e"} "Cue grid"]] (push-mirror/sessions db))
        "Only Push 3s, with keyword button IDs")
    (is (= [["p3" {} "Cue grid"]] (push-mirror/sessions (update-in db [:server-projection :view :status] dissoc :push-buttons)))
        "A Push 3 with every button dark")
    (is (= [] (push-mirror/sessions {})))))

(deftest buttons-read-as-the-operator-names-them
  (is (= "Lock" (push-mirror/label :lock)))
  (is (= "Tap tempo" (push-mirror/label :tap-tempo)))
  (is (= "Upper 3" (push-mirror/label :upper-3)))
  (is (= "Pan & send" (push-mirror/label :pan-send))))
