(ns tolglow.studio.ui.help-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.ui.help :as help]))

(deftest help-shows-the-lead-and-folds-the-rest
  (is (= [:div.panel-help [:p.small.muted.panel-help__lead "One line."] nil]
         (help/<help> "One line.")))
  (is (= [:div.panel-help [:p.small.muted.panel-help__lead "One line."]
          [:details.panel-help__more [:summary "More"] [:p.small.muted "The rest."]]]
         (help/<help> "One line." "The rest."))))
