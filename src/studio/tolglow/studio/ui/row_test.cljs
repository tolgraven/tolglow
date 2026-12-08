(ns tolglow.studio.ui.row-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [tolglow.studio.events :as events]
            [tolglow.studio.ui.row :as row]))

(deftest filter-matches-every-word-in-any-case
  (is (row/matches? "" "anything"))
  (is (row/matches? "   " "anything"))
  (is (row/matches? "midi" "MIDI Input port"))
  (is (row/matches? "port midi" "MIDI Input port") "word order doesn't matter")
  (is (not (row/matches? "midi fog" "MIDI Input port")) "every word must occur")
  (is (not (row/matches? "link" nil))))

(deftest pinned-state-prefers-the-session-then-the-browser-then-the-default
  (testing "this session's choice wins"
    (is (false? (row/open-state false {"a" true} "a" true)))
    (is (true? (row/open-state true {"a" false} "a" false))))
  (testing "then what this browser stored for the row"
    (is (true? (row/open-state nil {"a" true} "a" false)))
    (is (false? (row/open-state nil {"a" false "*" true} "a" true))))
  (testing "then the stored default for every row"
    (is (true? (row/open-state nil {"*" true} "a" false))))
  (testing "then the row's own default"
    (is (false? (row/open-state nil {} "a" nil)))
    (is (true? (row/open-state nil {} "a" true)))))

(deftest an-event-reads-the-pin-from-the-db
  (is (false? (row/pinned? {} "a" false)))
  (is (true? (row/pinned? {} "a" true)) "the row's default")
  (is (true? (row/pinned? {:ui {:rows {"a" true}}} "a" false)) "this session's pin")
  (is (true? (row/pinned? {:ui {:rows-stored {"a" true}}} "a" false)) "the pin this browser stored")
  (is (true? (row/pinned? {:ui {:rows-stored {"*" true}}} "a" false)) "the stored default for every row")
  (is (false? (row/pinned? {:ui {:rows {"a" false} :rows-stored {"*" true}}} "a" true)) "the session's choice wins"))

(deftest stored-pins-survive-bad-text
  (is (= {"connections/midi" true "*" false} (row/parse-stored "{\"connections/midi\":true,\"*\":false}")))
  (is (= {} (row/parse-stored nil)))
  (is (= {} (row/parse-stored "not json")))
  (is (= {} (row/parse-stored "[1,2]")))
  (is (= {"a" true} (row/parse-stored "{\"a\":true,\"b\":\"yes\"}")) "only booleans are kept"))

(deftest values-drop-missing-readings
  (let [[tag & cells] (row/values [["from" "Link"] ["conf" nil] ["" "124 BPM"]])]
    (is (= :span.row__values tag))
    (is (= 2 (count cells)))
    (is (= [["from" "Link"] ["" "124 BPM"]] (map second cells)))))

(deftest dom-ids-are-selector-safe
  (is (= "row-connections-midi" (row/dom-id "connections/midi")))
  (is (= "row-a-b" (row/dom-id "a b"))))

(deftest a-group-heading-ends-with-its-action
  (let [head #(nth % 2)]
    (is (= [:span.row-group__action [:button "Add truss"]]
           (last (head (row/group {:id "rig/room" :title "Room" :action [:button "Add truss"]} :a)))))
    (is (nil? (last (head (row/group {:id "rig/room" :title "Room"} :a)))) "no action, no slot")
    (is (= :a (last (row/group {:id "rig/room" :title "Room"} :a))) "rows follow the heading")))

(deftest columns-stack-their-groups
  (is (= [:div.row-columns [:div.row-column :a :b] [:div.row-column :c]]
         (row/columns [:a :b] [:c]))))

(deftest an-agent-configured-row-names-the-agent-and-what-it-means
  (is (= "agent s-12" (events/agent-label {:adapter :agent :session-id "s-12"})))
  (is (= "agent http-agent/claude" (events/agent-label {:adapter :agent :session-id "http-agent/claude"})))
  (is (= "agent" (events/agent-label {:adapter :agent})) "no session, bare tag")
  (is (nil? (events/auto-agent {:enabled? false :configured-by {:adapter :agent :session-id "s-12"}}))
      "a stopped auto keeps its mark but gets no tag")
  (is (= "agent s-12" (events/auto-agent {:enabled? true :configured-by {:adapter :agent :session-id "s-12"}})))
  (is (nil? (events/agent-label nil)) "nothing marked, no tag")
  (is (= "Set up by agent s-12. What it launches can't raise your lighting limits."
         (row/agent-note "agent s-12"))))

(deftest a-row-id-part-keeps-different-values-apart
  (is (= "evening-drift-2" (row/id-part "evening-drift-2")) "letters, digits and - stay as they are")
  (is (= "dot_2ex" (row/id-part "dot.x")))
  (is (= 4 (count (distinct (map (comp row/dom-id #(str "compose/composition/" %) row/id-part)
                                 ["dot.x" "dot/x" "dot-x" "dot_x"]))))
      "values that differ only in punctuation are different elements")
  (is (re-matches #"[A-Za-z0-9_-]+" (row/id-part "Blå timme / ✦")) "and any value is a plain id"))
