(ns tolglow.studio.translation-review-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [reagent.core :as r]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [tolglow.studio.translation-review :as review]))

(def ^:private db
  {:server-projection {:view {:runtime-id "rt" :show-id "s" :epoch 0}} :connection {:connected? true}})

(def ^:private projection
  {:status :ready :review-id "r1" :digest "abcdef0123"
   :groups [["cue" "pair"] ["role" "back.pixel"]]
   :counts {:open 1 :blocked 1 :lost 1 :stretched 1 :edited 1}
   :lost [{"kind" "cue" "id" "strip" "reason" "no-target-heads"}]
   :items [{:key "d-cue-pair" :group ["cue" "pair"] :subject ["cue" "pair"] :rule "XR13" :class "deterministic"
            :reason "solved-on-target" :actor {:type :rules} :alternatives [] :flags #{:stretched}}
           {:key "d-role-back.pixel" :group ["role" "back.pixel"] :subject ["role" "back.pixel"] :rule "XR3"
            :class "operator" :reason "no-role" :choice "to:back.wash" :alternatives ["to:back.beam"]
            :actor {:type :human :adapter :studio} :flags #{}
            :edit {:choice :candidate :value "to:back.wash"}
            :replaced {:reason "no-role" :by "rule"}}]})

(deftest a-plan-polls-until-the-review-is-ready-and-ignores-stale-replies
  (let [{planned :db http :studio/http} (review/plan db :movers-pars "t1")]
    (is (= {:op :translation/plan :target :movers-pars} (:body http)))
    (is (= "/api/translation/review" (:path http)))
    (is (true? (:typed? http)))
    (let [{db :db dispatch :dispatch} (review/planned planned "t1" {:status :accepted :review-id "r1"})]
      (is (= [::review/poll "t1"] dispatch))
      (is (= {:op :translation/projection :review-id "r1"} (get-in (review/poll db "t1") [:studio/http :body])))
      (is (= [{:ms 500 :dispatch [::review/poll "t1"]}]
             (:dispatch-later (review/received db "t1" {:status :planning}))))
      (let [ready (:db (review/received db "t1" projection))]
        (is (= :ready (:phase (review/review ready))))
        (is (nil? (:dispatch-later (review/received db "t1" projection))))
        (is (nil? (review/received ready "old" {:status :planning})) "a reply to an earlier plan is ignored")
        (testing "an edit sends the shared decide map and re-reads the review"
          (let [{edit-db :db http :studio/http} (review/decide ready "d-cue-pair" {:choice :pin})]
            (is (= {:op :translation/decide :review-id "r1" :decision "d-cue-pair" :edit {:choice :pin}} (:body http)))
            (is (= [::review/poll "t1"] (:dispatch (review/decided edit-db "t1" {:status :accepted}))))
            (is (= "Pick one" (:error (review/review (:db (review/decided edit-db "t1" {:status :rejected :message "Pick one"})))))))))
      (is (nil? (review/review (assoc-in planned [:server-projection :view :epoch] 1))) "a new show epoch drops the review"))))

(deftest the-review-shows-classes-actors-flags-lost-items-and-edits
  (let [state {:phase :ready :projection projection}
        markup (renderToStaticMarkup (r/as-element [#'review/results state]))]
    (is (re-find #"2 decisions · 1 need you · 1 judgement · 1 lost · 1 stretched · 1 edited" markup))
    (is (re-find #"stretched move" markup))
    (is (re-find #"cue strip: no target heads" markup))
    (is (re-find #"by operator · studio" markup))
    (is (re-find #"chose to:back.wash; replaced no role by rule" markup))
    (is (re-find #"<option value=\"to:back.beam\">to:back.beam</option>" markup))
    (is (re-find #"by rules" markup))))
