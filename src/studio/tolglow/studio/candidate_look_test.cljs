(ns tolglow.studio.candidate-look-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.candidate-look :as look]))

(deftest compares-measurements-even-when-the-wire-replaces-the-whole-look
  (let [legend ["n" "lit" "level" "rgb" "aim" "spread" "zoom" "strobe" "motion" "global_level"]
        baseline {"meters" {"lit" 0.014 "level" 0.01 "brightness" 0.037 "global_level" 0.01}
                  "groups" {"legend" legend
                            "rows" {"wash" [1 0 0 [0 0 0] nil nil nil 0 nil 0]}}}
        candidate {"meters" {"lit" 0.021 "level" 0.011 "brightness" 0.04 "global_level" 0.01}
                   "groups" {"legend" legend
                             "rows" {"wash" [1 1 0.161 [0 0.251 1] nil nil nil 0 nil 0.081]}}}
        preview {"baseline" baseline "candidate" candidate "changes" [["set" ["look"] candidate]]}]
    (is (= [[nil "brightness" 0.037 0.04]
            [nil "level" 0.01 0.011]
            [nil "lit" 0.014 0.021]
            ["wash" "lit" 0 1]
            ["wash" "level" 0 0.161]
            ["wash" "rgb" [0 0 0] [0 0.251 1]]
            ["wash" "global_level" 0 0.081]]
           (mapv (juxt :group :field :before :after) (look/measurement-changes preview))))
    (is (empty? (look/measurement-changes (assoc preview "candidate" (assoc baseline "frame" 42)))))))

(deftest uses-each-legend-and-distinguishes-absent-and-unavailable-values
  (let [before {"meters" {"removed_reading" 0 "stable" 1}
                "groups" {"legend" ["zoom" "level" "gobo_index"]
                          "rows" {"wash" [0.2 0.6 3 "old"] "gone" [0]}}}
        after {"meters" {"new_reading" nil "stable" 1}
               "groups" {"legend" ["level" "gobo_index" "zoom"]
                         "rows" {"wash" [0.6 5 nil "new"] "new" [nil 0]}}}
        rows (look/measurement-changes {"baseline" before "candidate" after})
        show-values (fn [{:keys [group field before after]}]
                      [group field (:text (look/measurement-value nil before))
                       (:text (look/measurement-value nil after))])]
    (is (= [[nil "new_reading" "Absent" "Unavailable"]
            [nil "removed_reading" "0" "Absent"]
            ["gone" "zoom" "0" "Absent"]
            ["new" "level" "Absent" "Unavailable"]
            ["new" "gobo_index" "Absent" "0"]
            ["wash" "zoom" "0.2" "Unavailable"]
            ["wash" "gobo_index" "3" "5"]
            ["wash" 3 "old" "new"]]
           (mapv show-values rows)))
    (is (= [[nil "removed_reading" "0" "Unavailable"]
            [nil "stable" "1" "Unavailable"]
            ["gone" "zoom" "0" "Unavailable"]
            ["wash" "zoom" "0.2" "Unavailable"]
            ["wash" "level" "0.6" "Unavailable"]
            ["wash" "gobo_index" "3" "Unavailable"]
            ["wash" 3 "old" "Unavailable"]]
           (mapv show-values (look/measurement-changes {"baseline" before
                                                       "candidate" {"status" "unavailable"}}))))))

(deftest readouts-retain-measured-precision-and-only-show-color-for-rgb
  (is (= "16.1%" (:text (look/measurement-value :percent 0.161))))
  (is (= "125.327 W" (:text (look/measurement-value :watts 125.327))))
  (is (= {:text "(0.63, 0, -0.321)"} (look/measurement-value :vector [0.63 0 -0.321])))
  (is (= {:text "(0, 0.251, 1)" :swatch "rgb(0%, 25.1%, 100%)"}
         (look/measurement-value :rgb [0 0.251 1])))
  (is (not= (:text (look/measurement-value :rgb [0 0.500 1]))
            (:text (look/measurement-value :rgb [0 0.501 1])))))
