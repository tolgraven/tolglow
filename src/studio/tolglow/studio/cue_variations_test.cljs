(ns tolglow.studio.cue-variations-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [reagent.core :as r]
            [tolglow.studio.cue-variations :as variations]))

(deftest recent-edits-restore-or-keep-each-state-in-its-colour
  (let [definition {:params {:level {:type :number} :tint {:type :color}}}
        recent [{:slot 0 :digest "a" :params {:level 0.6 :tint [1 0 0]}}
                {:slot 1 :digest "b" :params {:level 0.4 :tint [0 0 1]}}
                {:slot 2 :digest "c" :params {:level 0.2} :stale? true}]
        commits (atom [])
        html (renderToStaticMarkup
              (r/as-element [variations/recent-row definition recent false #(swap! commits conj [%1 %2])]))
        empty-html (renderToStaticMarkup (r/as-element [variations/recent-row definition [] false identity]))]
    (is (str/includes? html "Recent edits"))
    (is (str/includes? html "--state-color:rgb(255,0,0)"))
    (is (str/includes? html "--state-color:rgb(0,0,255)"))
    (is (= 3 (count (re-seq #"Restore recent state" html))))
    (is (= 3 (count (re-seq #"Keep recent state" html))))
    (is (str/includes? html "class=\"stale\""))
    (is (str/includes? html "This state needs the earlier cue schema"))
    (is (str/includes? empty-html "Each finished edit of this cue is kept here"))
    (is (not (str/includes? empty-html "Restore recent state")))))

(deftest an-open-panel-reloads-when-the-cue-parameters-change
  (let [identity {:epoch 0 :runtime-id "r"}
        db {:show identity
            ::variations/controls {"i" {:identity identity :view {:layout :rows :row-page 1}}}}
        first-watch (variations/watch-effects db "i" {:level 0.2})
        settled (:db first-watch)]
    (is (nil? (:dispatch first-watch)) "opening only records the loaded parameters")
    (is (nil? (:dispatch (variations/watch-effects settled "i" {:level 0.2}))))
    (is (= [::variations/load "i" :rows 1] (:dispatch (variations/watch-effects settled "i" {:level 0.4}))))
    (is (nil? (:dispatch (variations/watch-effects (assoc-in settled [::variations/controls "i" :pending?] true) "i" {:level 0.4})))
        "a load in flight is not doubled")
    (is (nil? (:dispatch (variations/watch-effects {:show identity} "i" {:level 0.4}))) "a closed panel never loads")))
