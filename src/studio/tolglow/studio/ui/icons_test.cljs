(ns tolglow.studio.ui.icons-test
  (:require [cljs.test :refer [deftest is]]
            [tolglow.studio.ui.icons :as icons]))

(deftest label-icon-matches-phrases-before-words
  (is (= "terminal" (icons/label-icon "Open shell")))
  (is (= "save" (icons/label-icon " Save composition")))
  (is (= "trash-2" (icons/label-icon "Remove binding")))
  (is (nil? (icons/label-icon "Ember")))
  (is (nil? (icons/label-icon nil))))

(deftest every-icon-has-an-svg
  ;; icons.css is generated from the SVG folder, so a name without a file
  ;; would render an empty mask.
  (let [fs (js/require "fs")
        have (set (map #(subs % 0 (- (count %) 4))
                       (filter #(.endsWith % ".svg") (.readdirSync fs "resources/studio/icons/lucide"))))]
    (doseq [icon (distinct (concat (vals icons/phrases) (vals icons/words)))]
      (is (contains? have icon) icon))))
