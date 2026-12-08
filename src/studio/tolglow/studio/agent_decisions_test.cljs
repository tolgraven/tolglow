(ns tolglow.studio.agent-decisions-test
  (:require [cljs.test :refer [deftest is testing]]
            [tolglow.studio.agent-decisions :as decisions]))

(deftest a-decision-reads-as-what-it-did-and-what-became-of-it
  (is (= "2 events, 1 look, 1 cancellation" (decisions/parts-text {:post 2 :author 1 :cancel 1})))
  (is (= "inspect only" (decisions/parts-text {})))
  (is (= [:success :error :warning] (mapv #(decisions/status-of {:status %}) [:accepted "rejected" :pending])))
  (testing "a refusal names the part, counted from one, and the owner's reason"
    (is (= "Refused at event 1: Decisions use musical time"
           (decisions/outcome-text {:status :rejected :path [:events 0] :message "Decisions use musical time"})))
    (is (= "Refused at setting 2: no lights" (decisions/outcome-text {:status :rejected :path [:configure 1] :message "no lights"})))
    (is (= "Refused: stale-basis" (decisions/outcome-text {:status :rejected :code :stale-basis})))))
