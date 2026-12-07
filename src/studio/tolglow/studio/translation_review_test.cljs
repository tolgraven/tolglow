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
          (let [{edit-db :db http :studio/http} (review/decide ready "d-cue-pair" {:choice :pin})
                {two :db} (review/decide edit-db "d-role-back.pixel" {:choice :lost})]
            (is (= {:op :translation/decide :review-id "r1" :decision "d-cue-pair" :edit {:choice :pin}} (:body http)))
            (is (= #{"d-cue-pair" "d-role-back.pixel"} (:pending (review/review two))) "each row tracks its own request")
            (let [{after :db dispatch :dispatch} (review/decided two "d-cue-pair" "t1" {:status :accepted})]
              (is (= [::review/poll "t1"] dispatch))
              (is (= #{"d-role-back.pixel"} (:pending (review/review after))) "the other row stays busy"))
            (let [refused (:db (review/failed edit-db "t1" "Pick one" "d-cue-pair"))]
              (is (= "Pick one" (:error (review/review refused))))
              (is (= :ready (:phase (review/review refused))) "a refused edit keeps the review")
              (is (empty? (:pending (review/review refused)))))
            (testing "a queued edit keeps reading until the log shows it"
              (let [queued (:db (review/decided edit-db "d-cue-pair" "t1" {:status :queued}))]
                (is (= [{:ms 500 :dispatch [::review/poll "t1"]}]
                       (:dispatch-later (review/received queued "t1" projection))))
                (let [{db :db later :dispatch-later}
                      (review/received queued "t1" (assoc projection :log [{:replaces "d-cue-pair"}]))]
                  (is (nil? later))
                  (is (empty? (:queued (review/review db))))))))))
      (testing "a failed read while planning retries with backoff, then gives up"
        (let [{db1 :db later :dispatch-later} (review/poll-failed db "t1" "timeout")]
          (is (= [{:ms 1000 :dispatch [::review/poll "t1"]}] later))
          (is (= :planning (:phase (review/review db1))))
          (let [spent (assoc-in db1 [::review/review :poll-failures] 4)
                {gave-up :db} (review/poll-failed spent "t1" "timeout")]
            (is (= :failed (:phase (review/review gave-up))))
            (is (= "timeout" (:error (review/review gave-up)))))))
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

(deftest audition-and-apply-send-the-shared-maps-and-show-their-outcome
  (let [ready (-> db (assoc ::review/review {:owner {:runtime-id "rt" :show-id "s" :epoch 0} :token "t1" :review-id "r1"
                                             :phase :ready :projection projection}))
        ready (assoc-in ready [::review/review :owner] (:owner (review/review (:db (review/plan db :pars "t1")))))
        {busy :db http :studio/http} (review/act ready :audition)]
    (is (= {:op :translation/audition :review-id "r1"} (:body http)))
    (is (nil? (review/act busy :apply)) "one outcome request at a time")
    (is (= [::review/poll "t1"] (:dispatch (review/acted busy "t1" {:status :accepted}))))
    (is (= "No room" (:error (review/review (:db (review/act-failed busy "t1" "No room"))))))
    (is (= {:op :translation/audition :review-id "r1" :discard? true} (get-in (review/act ready :end-audition) [:studio/http :body])))
    (is (= {:op :translation/apply :review-id "r1"} (get-in (review/act ready :apply) [:studio/http :body])))
    (is (= "/api/translation/review/document?review-id=r%2F1" (review/document-href "r/1"))))
  (let [state {:phase :ready :projection (assoc projection :target :movers-pars
                                                :audition {:cue-ids [:wave] :status :auditioning}
                                                :applied {:digest "0123456789"})}
        markup (renderToStaticMarkup (r/as-element [#'review/results state]))]
    (is (re-find #"End audition" markup))
    (is (re-find #"Auditioning wave on movers pars. Live output is unchanged." markup))
    (is (re-find #"Download translated show" markup))
    (is (re-find #"result 01234567" markup))))

(deftest a-recorded-passage-is-the-same-map-and-reads-back-in-words
  (let [ready (-> db (assoc ::review/review {:token "t1" :review-id "r1" :phase :ready :projection projection}))
        ready (assoc-in ready [::review/review :owner] (:owner (review/review (:db (review/plan db :pars "t1")))))]
    (is (= {:op :translation/audition :review-id "r1" :passage {:from-beat 16 :to-beat 48}}
           (get-in (review/act ready :audition-passage {:from-beat 16 :to-beat 48 :extra 1}) [:studio/http :body]))))
  (is (= {:from-beat 4.5 :to-beat 12} (review/passage-range "4.5" "12")))
  (is (nil? (review/passage-range "12" "4")))
  (is (nil? (review/passage-range "" "4")))
  (is (nil? (review/passage-range "0" "0.5")) "at least a beat, as the server checks")
  (is (nil? (review/passage-range "0" "2000")) "at most 1024 beats")
  (is (= "Auditioning beats 16–48 of the run record (2 takes, looping) on movers pars. Live output is unchanged."
         (review/audition-text {:cue-ids [] :passage {:from-beat 16 :to-beat 48 :take-ids ["r.1" "r.2"]}} :movers-pars)))
  (let [markup (renderToStaticMarkup (r/as-element [#'review/results {:phase :ready :projection projection}]))]
    (is (re-find #"Audition passage" markup) "a passage can be auditioned when nothing is")
    (is (not (re-find #"disabled" (re-find #"<button[^>]*>Audition passage" markup)))))
  (let [markup (renderToStaticMarkup
                (r/as-element [#'review/results {:phase :ready
                                                 :projection (assoc projection :target :movers-pars
                                                                    :audition {:cue-ids [] :status :auditioning
                                                                               :passage {:from-beat 4 :to-beat 12 :take-ids ["r.1"]
                                                                                         :lost-takes [{:kind :take :id "r.2" :cue-id :strip :reason :cue-lost}]}})}]))]
    (is (re-find #"beats 4–12 of the run record \(1 take, looping\)" markup))
    (is (re-find #"Left out: a take of strip \(cue lost\)" markup))
    (is (re-find #"disabled[^>]*>Audition passage" markup) "the range stays, disabled while an audition runs")))

(deftest a-look-snapshot-reaches-the-renderer-as-the-room-takes-a-show
  (let [js-snapshot (review/snapshot->js {:show-id :s :frame-number 4
                                          :rig {:room {:width 8 :height 4 :depth 6}
                                                :fixtures [{:id :back-mover-1 :position [0 3 0]}]}
                                          :output {:values {:back-mover-1 {:intensity 0.5 :mode :beam}}}})]
    (is (= "s" (unchecked-get js-snapshot "show-id")))
    (is (= 4 (unchecked-get js-snapshot "frame-number")))
    (is (= "back-mover-1" (unchecked-get (aget (unchecked-get (unchecked-get js-snapshot "rig") "fixtures") 0) "id")))
    (is (= 8 (unchecked-get (unchecked-get (unchecked-get js-snapshot "rig") "room") "width")))
    (is (= 0.5 (unchecked-get (unchecked-get (.. js-snapshot -output -values) "back-mover-1") "intensity")))))
