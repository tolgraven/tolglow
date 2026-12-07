(ns tolglow.studio.ui.status-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.ui.status :as status]))

(deftest status-class-names-known-statuses-only
  (is (= "status--error" (status/status-class :error)))
  (is (nil? (status/status-class nil)))
  (let [warn (.-warn js/console)]
    (set! (.-warn js/console) (fn [& _]))
    (try
      (is (nil? (status/status-class :bogus)))
      (finally (set! (.-warn js/console) warn)))))

(deftest with-status-appends-to-existing-classes
  (is (= {:class "a status--success"} (status/with-status {:class "a"} :success)))
  (is (= {:class "status--info"} (status/with-status {} :info)))
  (is (= {:id "x"} (status/with-status {:id "x"} nil))))

(deftest status-badge-takes-optional-options-then-children
  (is (= [:span {:class "status-badge"} "Idle"]
         (status/<status-badge> "Idle")))
  (is (= [:span {:class "status-badge lfo status--warning" :data-status "silent"} "Silent" "!"]
         (status/<status-badge> {:status :warning :class "lfo" :props {:data-status "silent"}}
                                "Silent" "!"))))
