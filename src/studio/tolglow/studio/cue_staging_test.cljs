(ns tolglow.studio.cue-staging-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as r]
            [tolglow.studio.cue-staging :as staging]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.views :as views]))

(def ^:private history
  {:identity ["runtime" "show" 0] :current-id 2 :position 3
   :nodes [{:id 0 :parent-id nil}
           {:id 1 :parent-id 0 :stage-id "s" :parameter :level}
           {:id 2 :parent-id 1 :stage-id "s" :parameter :level}
           {:id 3 :parent-id 2 :stage-id "other" :parameter :level}
           {:id 4 :parent-id 2 :stage-id "s" :parameter :level}
           {:id 5 :parent-id 2 :stage-id "s" :parameter :level}]})

(def ^:private owner {:epoch 0 :runtime-id "runtime" :show-id "show"})

(def ^:private stage
  {:stage-id "s" :sequence 7 :cue-version 3 :effect-version 5 :cue-id "ember" :cue-label "Ember" :effect-label "Ember" :status "staged"
   :params {:level 0.6 :mode "soft"}
   :schema {:level {:type "number" :bounds [0 1]} :mode {:type "enum"}}})

(def ^:private stage-ref [owner "s" 7])

(def ^:private stage-versions {:expected-cue-version 3 :expected-effect-version 5})

(defn- effects [event]
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %))
                                               (registrar/get-handler :event (first event))))))

(deftest stage-undo-and-redo-stay-on-the-stage-steps
  (is (= {:history/undo {:identity ["runtime" "show" 0] :expected-cursor 2 :expected-history-position 3 :target-id 1}
          :history/redo {:identity ["runtime" "show" 0] :expected-cursor 2 :expected-history-position 3 :target-id 5}}
         (staging/history-commands history "s")))
  (testing "another stage's step is not this stage's undo"
    (is (= {:history/undo nil :history/redo {:identity ["runtime" "show" 0] :expected-cursor 2
                                             :expected-history-position 3 :target-id 3}}
           (staging/history-commands history "other"))))
  (testing "a step across a dead edge is never offered"
    (is (nil? (:history/redo (staging/history-commands
                              (update history :nodes (fn [nodes] (mapv #(cond-> % (#{4 5} (:id %))
                                                                          (assoc :unavailable-reason "gone"))
                                                                       nodes)))
                              "s"))))))

(deftest numeric-sliders-use-schema-bounds
  (is (= [0 1 (/ 1 200)] (staging/numeric-schema {:type "number" :bounds [0 1]})))
  (is (= [1 8 1] (staging/numeric-schema {:type :integer :bounds [1 8]})))
  (is (nil? (staging/numeric-schema {:type "enum"})))
  (is (nil? (staging/numeric-schema {:type "number"}))))

(deftest the-panel-shows-staged-values-and-sends-owner-commands
  (let [db {:show (assoc owner :staged-cues [stage])
            :server-projection {:view {:operator-history history}}
            :connection {:connected? true}
            :ui {:launch-grid "bar"}}
        html (renderToStaticMarkup (r/as-element [staging/panel db]))]
    (is (str/includes? html "data-stage-id=\"s\""))
    (is (str/includes? html "aria-label=\"level for the staged cue\""))
    (is (str/includes? html "Launch on bar"))
    (is (str/includes? html ">soft<") "a non-numeric parameter is shown, not edited")
    (is (= "" (renderToStaticMarkup (r/as-element [staging/panel (assoc-in db [:show :staged-cues] [])]))))
    (reset! rf-db/app-db db)
    (let [[effect request] (first (:fx (effects [::staging/launch stage-ref {:bars 1} stage-versions])))]
      (is (= :studio/send-command effect))
      (is (= ["cue-stage/launch" "s" {:bars 1}]
             [(:op request) (get-in request [:fields :stage-id]) (get-in request [:fields :grid])])))
    (let [{:keys [db fx]} (effects [::staging/edit stage-ref :level 0.25])
          [_ request] (first fx)]
      (is (= {:value 0.25} (get-in db [:ui :cue-staging :stages stage-ref :drafts "level"])))
      (is (= {:stage-id "s" :param "level" :value 0.25}
             (select-keys (:fields request) [:stage-id :param :value])))
      (is (= "cue-stage/edit" (:op request))))
    (let [[_ request] (first (:fx (effects [::staging/history :history/redo stage-ref])))]
      (is (= [:history/redo 5 2 3]
             [(:op request) (get-in request [:fields :node-id])
              (get-in request [:fields :expected-cursor]) (get-in request [:fields :expected-history-position])])))))

(deftest drafts-hold-until-the-acknowledged-revision-arrives
  (let [db {:show (assoc owner :revision 4)
            :ui {:cue-staging {:owner owner :stages {stage-ref {:drafts {"level" {:value 0.3}}}}}}}]
    (is (= 0.3 (staging/shown-value db stage-ref :level 0.7)) "unacknowledged")
    (let [acked (assoc-in db [:ui :cue-staging :stages stage-ref :drafts "level" :revision] 6)]
      (is (= 0.3 (staging/shown-value acked stage-ref :level 0.7)) "the frame before the acknowledged revision")
      (is (= 0.7 (staging/shown-value (assoc-in acked [:show :revision] 6) stage-ref :level 0.7)) "the committed value after it"))
    (is (= 0.7 (staging/shown-value {:show {:revision 1}} stage-ref :level 0.7)))))

(deftest shared-controls-coalesce-into-one-edit-per-flush
  (reset! rf-db/app-db {:show (assoc owner :revision 1 :staged-cues [stage])
                         :connection {:connected? true}})
  (let [{:keys [db dispatch-later]} (effects [::staging/set stage-ref :color [1 0 0]])]
    (is (= [{:ms 80 :dispatch [::staging/flush stage-ref "color"]}] dispatch-later))
    (reset! rf-db/app-db db)
    (let [second (effects [::staging/set stage-ref :color [0 1 0]])]
      (is (nil? (:dispatch-later second)) "one flush per queued parameter")
      (reset! rf-db/app-db (:db second))
      (let [[_ request] (first (:fx (effects [::staging/flush stage-ref "color"])))]
        (is (= ["cue-stage/edit" [0 1 0]] [(:op request) (get-in request [:fields :value])]))))))

(deftest a-revision-note-names-old-and-new-values
  (let [[revised launched] (staging/notes {:schema {:level {:type "number" :bounds [0 1]}}
                                           :revised {:effect-version 2 :adjusted {:level [0.6 0.5]}}
                                           :last-launch {:status "cancelled" :reason "stage-revised"}})]
    (is (re-find #"^The effect was revised: level 0\.60* → 0\.50*\. Check it before launching\.$" revised))
    (is (= "The last launch cancelled: stage revised." launched))))

(defn- stage-db []
  {:show (assoc owner :revision 1 :staged-cues [(update stage :params assoc :position [0 0 0])])
   :connection {:connected? true}})

(deftest the-stage-card-keeps-parameter-keys-across-control-modes
  (doseq [[status control] [[:staged @#'views/parameter-control] [:staged nil] [:scheduled nil]]]
    (let [card (@#'staging/stage-card (stage-db) (assoc stage :status status) nil control)
          rows (some (fn [child] (when (and (vector? child) (= :div.cue-stage-params (first child)))
                                   (second child)))
                     card)]
      (is (= ["level" "mode"] (mapv (comp :key meta) rows))))))

(defn- step! [event]
  (let [result (effects event)]
    (when (:db result) (reset! rf-db/app-db (:db result)))
    result))

(defn- request [effects]
  (second (first (:fx effects))))

(deftest shared-vector-components-build-on-the-current-draft
  (reset! rf-db/app-db (stage-db))
  (let [first-axis (step! [::staging/set-component stage-ref :position 0 0.4])
        last-axis (step! [::staging/set-component stage-ref :position 1 0.7])]
    (is (some? (:dispatch-later first-axis)))
    (is (nil? (:dispatch-later last-axis)))
    (is (= [0.4 0.7 0] (staging/shown-value @rf-db/app-db stage-ref :position [0 0 0])))
    (is (= [0.4 0.7 0] (get-in (request (step! [::staging/flush stage-ref "position"])) [:fields :value])))))

(deftest a-launch-waits-for-the-latest-shared-control-edit
  (doseq [grid [nil {:bars 1}]]
    (reset! rf-db/app-db (stage-db))
    (step! [::staging/set stage-ref :mode "new"])
    (let [click (step! [::staging/launch stage-ref grid stage-versions])]
      (is (nil? (request click)) "the launch stays local until the owner acknowledges")
      (when-let [flush-event (first (:dispatch-n click))]
        (let [edit (request (step! flush-event))]
          (is (= "cue-stage/edit" (:op edit)))
          (is (= "new" (get-in edit [:fields :value])))
          (is (nil? (request (step! [::staging/flush stage-ref "mode"]))) "stale timer is harmless")
          (let [launch (request (step! (conj (:on-success edit) {:status "accepted" :revision 2})))]
            (is (= "cue-stage/launch" (:op launch)))
            (is (= grid (get-in launch [:fields :grid])))))))))

(defn- acknowledge! [req revision]
  (step! (conj (:on-success req) {:status "accepted" :revision revision})))

(deftest a-launch-remains-local-while-an-older-edit-is-in-flight
  (reset! rf-db/app-db (stage-db))
  (step! [::staging/set stage-ref :mode "first"])
  (let [first-edit (request (step! [::staging/flush stage-ref "mode"]))]
    (step! [::staging/set stage-ref :mode "latest"])
    (let [click (step! [::staging/launch stage-ref {:bars 1} stage-versions])]
      (is (nil? (request click)))
      (is (nil? (request (step! (first (:dispatch-n click))))))
      (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))) "a second click cannot replace the grid")
      (let [acked (acknowledge! first-edit 2)
            latest-edit (request (step! (:dispatch acked)))]
        (is (= "latest" (get-in latest-edit [:fields :value])))
        (is (nil? (request (acknowledge! first-edit 2))) "an old reply cannot settle the new request")
        (let [launch (request (acknowledge! latest-edit 3))]
          (is (= ["cue-stage/launch" {:bars 1}] [(:op launch) (get-in launch [:fields :grid])])))))))

(deftest a-launch-waits-for-each-parameter
  (reset! rf-db/app-db (stage-db))
  (step! [::staging/set stage-ref :mode "new"])
  (step! [::staging/set stage-ref :position [1 2 3]])
  (let [click (step! [::staging/launch stage-ref nil stage-versions])
        [a b] (mapv #(request (step! %)) (:dispatch-n click))]
    (is (= #{"mode" "position"} (set (map #(get-in % [:fields :param]) [a b]))))
    (is (nil? (request (acknowledge! b 2))))
    (is (= "cue-stage/launch" (:op (request (acknowledge! a 3)))))))

(deftest a-failed-edit-aborts-the-launch-and-returns-to-the-owner-value
  (reset! rf-db/app-db (stage-db))
  (step! [::staging/set stage-ref :mode "rejected"])
  (let [click (step! [::staging/launch stage-ref nil stage-versions])
        edit (request (step! (first (:dispatch-n click))))
        failed (step! (conj (:on-failure edit) "Value was rejected"))]
    (is (nil? (request failed)))
    (is (= "Value was rejected" (get-in @rf-db/app-db [:ui :cue-staging :error])))
    (is (= "soft" (staging/shown-value @rf-db/app-db stage-ref :mode "soft")))
    (is (nil? (request (acknowledge! edit 2))) "a late response cannot start the aborted launch")))

(deftest an-edit-from-the-previous-show-cannot-launch-a-reused-stage-id
  (reset! rf-db/app-db (stage-db))
  (let [edit (request (step! [::staging/edit stage-ref :level 0.25]))]
    (step! [::staging/launch stage-ref {:bars 1} stage-versions])
    (swap! rf-db/app-db assoc-in [:show :epoch] 1)
    (is (nil? (request (acknowledge! edit 2))))
    (is (= 0.6 (staging/shown-value @rf-db/app-db [(assoc owner :epoch 1) "s" 7] :level 0.6)))))

(deftest cancel-discards-an-unsent-launch-and-late-edit-replies
  (reset! rf-db/app-db (stage-db))
  (let [edit (request (step! [::staging/edit stage-ref :level 0.25]))]
    (step! [::staging/launch stage-ref nil stage-versions])
    (is (= "cue-stage/cancel" (:op (request (step! [::staging/cancel stage-ref])))))
    (is (nil? (request (acknowledge! edit 2))))))

(deftest slider-releases-each-supply-an-edit-before-launch
  (reset! rf-db/app-db (stage-db))
  (let [one (request (step! [::staging/edit stage-ref :level 0.2]))]
    (is (nil? (request (step! [::staging/edit stage-ref :level 0.3]))))
    (is (nil? (request (step! [::staging/edit stage-ref :level 0.4]))))
    (step! [::staging/launch stage-ref nil stage-versions])
    (let [two (request (step! (:dispatch (acknowledge! one 2))))
          three (request (step! (:dispatch (acknowledge! two 3))))]
      (is (= [0.2 0.3 0.4] (mapv #(get-in % [:fields :value]) [one two three])))
      (is (= "cue-stage/launch" (:op (request (acknowledge! three 4))))))))

(deftest the-mounted-panel-holds-the-draft-and-pending-launch
  (reset! rf-db/app-db (stage-db))
  (step! [::staging/set stage-ref :mode "brighter"])
  (step! [::staging/launch stage-ref nil stage-versions])
  (let [markup (fn []
                 (renderToStaticMarkup
                  (r/as-element [db-slice/view @#'views/cue-staging-paths staging/panel @#'views/parameter-control])))]
    (is (str/includes? (markup) "Applying edits…"))
    (is (str/includes? (markup) ">brighter<"))
    (swap! rf-db/app-db assoc-in [:show :epoch] 1)
    (is (not (str/includes? (markup) "Applying edits…")))
    (is (not (str/includes? (markup) ">brighter<")))))

(deftest cancellation-blocks-new-actions-until-the-projection-removes-the-stage
  (reset! rf-db/app-db (stage-db))
  (let [cancel (request (step! [::staging/cancel stage-ref]))]
    (is (= 7 (get-in cancel [:fields :stage-sequence])))
    (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))))
    (is (nil? (request (step! [::staging/cancel stage-ref]))))
    (acknowledge! cancel 2)
    (is (nil? (request (step! [::staging/launch stage-ref {:bars 1} stage-versions]))))
    (swap! rf-db/app-db assoc :show (assoc owner :revision 2 :staged-cues []))
    (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))))))

(deftest rejecting-a-cancel-reenables-launch
  (reset! rf-db/app-db (stage-db))
  (let [cancel (request (step! [::staging/cancel stage-ref]))]
    (step! (conj (:on-failure cancel) "Cancel refused"))
    (is (= "Cancel refused" (get-in @rf-db/app-db [:ui :cue-staging :error])))
    (is (= "cue-stage/launch" (:op (request (step! [::staging/launch stage-ref nil stage-versions])))))))

(deftest a-grid-launch-ack-cannot-unlock-the-old-stage-projection
  (reset! rf-db/app-db (stage-db))
  (let [launch (request (step! [::staging/launch stage-ref {:bars 1} stage-versions]))
        command-id (get-in launch [:fields :command-id])]
    (step! (conj (:on-success launch) {:status "pending" :command-id command-id}))
    (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))))
    (is (nil? (request (step! [::staging/cancel stage-ref]))))
    (swap! rf-db/app-db update-in [:show :staged-cues 0]
           assoc :status "scheduled" :launch-command-id command-id)
    (is (= "cue-stage/cancel" (:op (request (step! [::staging/cancel stage-ref])))))))

(deftest late-edit-acks-and-debounce-timers-cannot-use-a-replacement-stage
  (reset! rf-db/app-db (stage-db))
  (let [timer (get-in (step! [::staging/set stage-ref :mode "old"]) [:dispatch-later 0 :dispatch])
        edit (request (step! [::staging/edit stage-ref :level 0.25]))]
    (is (= 7 (get-in edit [:fields :stage-sequence])))
    (step! [::staging/launch stage-ref {:bars 1} stage-versions])
    (swap! rf-db/app-db assoc-in [:show :staged-cues 0 :sequence] 8)
    (is (nil? (request (step! timer))))
    (is (nil? (request (acknowledge! edit 2))))
    (is (nil? (request (step! [::staging/edit stage-ref :level 0.3]))))
    (let [replacement [owner "s" 8]
          launch (request (step! [::staging/launch replacement nil stage-versions]))]
      (is (= 8 (get-in launch [:fields :stage-sequence])))
      (is (nil? (get-in @rf-db/app-db [:ui :cue-staging :stages stage-ref]))))))

(deftest a-deferred-launch-sends-the-versions-the-operator-saw
  (reset! rf-db/app-db (stage-db))
  (let [edit (request (step! [::staging/edit stage-ref :level 0.25]))]
    (step! [::staging/launch stage-ref {:bars 1} stage-versions])
    (swap! rf-db/app-db update-in [:show :staged-cues 0] assoc :cue-version 4 :effect-version 6)
    (let [launch (request (acknowledge! edit 2))]
      (is (= {:stage-sequence 7 :expected-cue-version 3 :expected-effect-version 5}
             (select-keys (:fields launch) [:stage-sequence :expected-cue-version :expected-effect-version])))
      (step! (conj (:on-failure launch) "The staged cue changed. Review the revised cue before launching."))
      (is (str/includes? (get-in @rf-db/app-db [:ui :cue-staging :error]) "staged cue changed"))
      (let [revised-versions {:expected-cue-version 4 :expected-effect-version 6}
            fresh (request (step! [::staging/launch stage-ref nil revised-versions]))]
        (is (= revised-versions
               (select-keys (:fields fresh) [:expected-cue-version :expected-effect-version])))))))

(defn- stream-db []
  (assoc (stage-db) :session "browser" :stream-id "socket"))

(defn- install-pushed! [token view]
  (let [view (merge owner {:frame-number (:revision view)} view)
        frame (step! [:studio/stream-frame "browser" "socket"
                      {:protocol projection/protocol :kind :full :token token
                       :identity (projection/identity-of view) :view view}])]
    (some (fn [[kind event]]
            (when (and (= :dispatch kind) (= ::staging/receipts-pushed (first event)))
              (step! event)))
          (:fx frame))))

(defn- expire! [effects]
  (let [{:keys [ms dispatch]} (first (:dispatch-later effects))]
    (is (= 30000 ms))
    (step! dispatch)))

(defn- markup []
  (renderToStaticMarkup
   (r/as-element [db-slice/view @#'views/cue-staging-paths staging/panel @#'views/parameter-control])))

(defn- command-id [request] (get-in request [:fields :command-id]))

(deftest a-timed-out-launch-reconciles-a-late-owner-refusal
  (reset! rf-db/app-db (stream-db))
  (let [clicked (step! [::staging/launch stage-ref {:bars 1} stage-versions])
        launch (request clicked)
        outcome {:epoch 0 :op :cue-stage/launch :command-id (command-id launch) :stage-id "s" :stage-sequence 7
                 :status :rejected :code :stage-revised :message "Check the revised staged values."}
        view {:staged-cues [stage] :revision 2}]
    (step! (:on-uncertain launch))
    (is (str/includes? (markup) "Waiting for the show to confirm the launch…"))
    (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))))
    (expire! clicked)
    (is (str/includes? (markup) "Studio could not confirm the launch."))
    (is (str/includes? (markup) "Discard stage"))
    (let [check (step! [::staging/check-status])]
      (is (= ["socket" {:op :resync}] (:studio/stream-reply check)))
      (is (nil? (request check)))
      (is (true? (:awaiting-full? @rf-db/app-db))))
    (let [other (install-pushed! "other-outcome" (assoc view :staged-command-outcomes [(assoc outcome :stage-sequence 8)]))]
      (is (nil? (:dispatch-n other)))
      (is (str/includes? (markup) "Studio could not confirm the launch.")))
    (let [pushed (install-pushed! "launch-result" (assoc view :staged-command-outcomes [outcome]))]
      (is (= 1 (count (:dispatch-n pushed))))
      (is (nil? (request (step! (first (:dispatch-n pushed))))))
      (is (str/includes? (markup) "Check the revised staged values."))
      (is (not (str/includes? (markup) "Discard stage")))
      (is (nil? (request (step! (conj (:on-failure launch) "late response")))))
      (let [next-launch (request (step! [::staging/launch stage-ref nil stage-versions]))]
        (is (= "cue-stage/launch" (:op next-launch)))
        (is (not= (command-id launch) (command-id next-launch)))))))

(deftest a-pushed-edit-ack-launches-once-even-with-perform-hidden
  (reset! rf-db/app-db (stream-db))
  (let [edit (request (step! [::staging/edit stage-ref :level 0.25]))]
    (step! [::staging/launch stage-ref {:bars 1} stage-versions])
    (let [pending (step! (conj (:on-success edit) {:status "pending" :message "Command remains queued"}))]
      (step! (:dispatch pending)))
    (swap! rf-db/app-db assoc :connection {:connected? false} :awaiting-full? true :ui
           (assoc (:ui @rf-db/app-db) :view :connections))
    (let [view {:revision 2 :staged-cues [(assoc-in stage [:params :level] 0.25)]
                :history-command-outcomes [{:status :accepted :command-id (command-id edit) :epoch 0 :revision 2}]}
          pushed (install-pushed! "edit-ack" view)
          responses (mapv step! (:dispatch-n pushed))
          launched (keep request responses)]
      (is (= ["cue-stage/launch"] (mapv :op launched)))
      (is (= {:stage-id "s" :stage-sequence 7 :grid {:bars 1} :expected-cue-version 3 :expected-effect-version 5}
             (dissoc (:fields (first launched)) :command-id)))
      (is (nil? (request (acknowledge! edit 2))))
      (is (nil? (:dispatch-n (install-pushed! "repeat-edit-ack" (assoc view :frame-number 3))))))))

(deftest an-edit-confirmed-after-expiry-does-not-launch
  (reset! rf-db/app-db (stream-db))
  (let [sent (step! [::staging/edit stage-ref :level 0.29])
        edit (request sent)]
    (step! [::staging/launch stage-ref nil stage-versions])
    (step! (:on-uncertain edit))
    (is (str/includes? (markup) "Waiting for the show to confirm the edit…"))
    (expire! sent)
    (is (str/includes? (markup) "Studio could not confirm the edit."))
    (let [pushed (install-pushed! "very-late-edit"
                                  {:revision 2 :staged-cues [(assoc-in stage [:params :level] 0.29)]
                                   :history-command-outcomes [{:status :accepted :epoch 0 :revision 2
                                                               :command-id (command-id edit)}]})]
      (is (= 1 (count (:dispatch-n pushed))))
      (is (nil? (request (step! (first (:dispatch-n pushed))))))
      (is (not (str/includes? (markup) "Studio could not confirm")))
      (is (= "cue-stage/launch" (:op (request (step! [::staging/launch stage-ref nil stage-versions]))))))))

(deftest a-refused-recovery-discard-keeps-the-unconfirmed-launch
  (reset! rf-db/app-db (stream-db))
  (let [clicked (step! [::staging/launch stage-ref nil stage-versions])
        launch (request clicked)]
    (step! (:on-uncertain launch))
    (expire! clicked)
    (let [discard (request (step! [::staging/cancel stage-ref true]))]
      (is (= "cue-stage/cancel" (:op discard)))
      (is (= 7 (get-in discard [:fields :stage-sequence])))
      (is (nil? (request (step! [::staging/cancel stage-ref true]))))
      (step! (conj (:on-failure discard) "Discard refused."))
      (is (str/includes? (markup) "Discard refused."))
      (is (str/includes? (markup) "Studio could not confirm the launch."))
      (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions])))))))

(deftest changing-stage-opening-fences-out-old-pushed-results
  (reset! rf-db/app-db (stream-db))
  (let [clicked (step! [::staging/launch stage-ref nil stage-versions])
        launch (request clicked)]
    (step! (:on-uncertain launch))
    (let [pushed (install-pushed! "reopened"
                                  {:revision 2 :staged-cues [(assoc stage :sequence 8)]
                                   :staged-command-outcomes [{:status :rejected :command-id (command-id launch)
                                                              :stage-id "s" :stage-sequence 7 :epoch 0
                                                              :op :cue-stage/launch :message "Old opening"}]})]
      (is (nil? (:dispatch-n pushed)))
      (is (not (str/includes? (markup) "Old opening")))
      (is (not (str/includes? (markup) "Waiting for the show")))
      (is (= 8 (get-in (request (step! [::staging/launch [owner "s" 8] nil stage-versions]))
                       [:fields :stage-sequence]))))))

(deftest an-opening-cue-stays-once-only-until-the-show-replies
  (reset! rf-db/app-db (assoc-in (stream-db) [:show :staged-cues] []))
  (let [clicked (step! [::staging/open "ember"])
        open (request clicked)
        stage-id (get-in open [:fields :stage-id])]
    (step! (:on-uncertain open))
    (is (str/includes? (markup) "Waiting for the show to confirm the stage opening…"))
    (expire! clicked)
    (is (str/includes? (markup) "Studio could not confirm the stage opening."))
    (is (nil? (request (step! [::staging/open "ember"]))))
    (let [pushed (install-pushed! "opened"
                                  {:revision 2 :staged-cues [(assoc stage :stage-id stage-id :sequence 0)]
                                   :staged-command-outcomes [{:status :accepted :command-id (command-id open)
                                                              :stage-id stage-id :stage-sequence 0 :epoch 0
                                                              :revision 2 :op :cue-stage/open}]})]
      (is (= 1 (count (:dispatch-n pushed))))
      (is (nil? (request (step! (first (:dispatch-n pushed))))))
      (is (not (str/includes? (markup) "Studio could not confirm")))
      (is (str/includes? (markup) (str "data-stage-id=\"" stage-id "\""))))))

(deftest refusing-cancel-does-not-forget-an-unconfirmed-edit
  (reset! rf-db/app-db (stream-db))
  (let [edit (request (step! [::staging/edit stage-ref :level 0.3]))]
    (step! [::staging/launch stage-ref nil stage-versions])
    (step! (:on-uncertain edit))
    (let [cancel (request (step! [::staging/cancel stage-ref]))]
      (is (= "cue-stage/cancel" (:op cancel)))
      (step! (conj (:on-failure cancel) "Cancel refused."))
      (is (str/includes? (markup) "Waiting for the show to confirm the edit…"))
      (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))))
      (let [pushed (install-pushed! "after-cancel-refusal"
                                    {:revision 2 :staged-cues [(assoc-in stage [:params :level] 0.3)]
                                     :history-command-outcomes [{:status :accepted :epoch 0 :revision 2
                                                                 :command-id (command-id edit)}]})]
        (is (= 1 (count (:dispatch-n pushed))))
        (is (nil? (request (step! (first (:dispatch-n pushed))))))
        (is (= "cue-stage/launch" (:op (request (step! [::staging/launch stage-ref nil stage-versions])))))))))

(deftest an-unconfirmed-cancellation-can-retry-only-the-original-command
  (reset! rf-db/app-db (stream-db))
  (let [sent (step! [::staging/cancel stage-ref])
        cancel (request sent)
        cancel-id (command-id cancel)]
    (step! (:on-uncertain cancel))
    (is (nil? (request (step! [::staging/retry-cancel stage-ref cancel-id]))))
    (expire! sent)
    (is (str/includes? (markup) "Retry cancellation"))
    (let [retrying (step! [::staging/retry-cancel stage-ref cancel-id])
          retry (request retrying)]
      (is (= (:fields cancel) (:fields retry)))
      (is (= "cue-stage/cancel" (:op retry)))
      (is (not= (:on-uncertain cancel) (:on-uncertain retry)))
      (is (nil? (request (step! [::staging/retry-cancel stage-ref cancel-id]))))
      (step! (conj (:on-failure cancel) "Old attempt refused."))
      (step! (:on-uncertain cancel))
      (is (not (str/includes? (markup) "Old attempt refused.")))
      (is (str/includes? (markup) "Cancelling…"))
      (is (nil? (request (step! [::staging/launch stage-ref nil stage-versions]))))
      (let [pushed (install-pushed! "cancelled" {:revision 2 :staged-cues []})]
        (is (nil? (:dispatch-n pushed)))
        (is (= "" (markup)))
        (is (nil? (request (step! [::staging/retry-cancel stage-ref cancel-id]))))))))

(deftest an-unconfirmed-opening-can-be-dismissed-without-another-open
  (reset! rf-db/app-db (assoc-in (stream-db) [:show :staged-cues] []))
  (let [sent (step! [::staging/open "ember"])
        open (request sent)
        id (command-id open)]
    (step! (:on-uncertain open))
    (is (nil? (:db (step! [::staging/stop-waiting-for-open id]))))
    (expire! sent)
    (is (str/includes? (markup) "Stop waiting for stage opening"))
    (let [stopped (step! [::staging/stop-waiting-for-open id])]
      (is (nil? (request stopped)))
      (is (nil? (:studio/stream-reply stopped)))
      (is (str/includes? (second (:dispatch stopped)) "can still appear"))
      (is (= "" (markup))))
    (let [pushed (install-pushed! "first-open-appears-late"
                                  {:revision 2 :staged-cues [(assoc stage :stage-id id :sequence 0)]})]
      (is (nil? (:dispatch-n pushed)))
      (is (str/includes? (markup) (str "data-stage-id=\"" id "\""))))
    (let [another (request (step! [::staging/open "ember"]))]
      (is (= "cue-stage/open" (:op another)))
      (is (not= id (command-id another))))))

(deftest an-open-settles-from-its-exact-projected-stage-after-receipt-eviction
  (reset! rf-db/app-db (assoc-in (stream-db) [:show :staged-cues] []))
  (let [sent (step! [::staging/open "ember"])
        open (request sent)
        id (command-id open)]
    (step! (:on-uncertain open))
    (expire! sent)
    (let [wrong (install-pushed! "another-stage" {:revision 2 :staged-cues [(assoc stage :stage-id "someone-else")]})]
      (is (nil? (:dispatch-n wrong)))
      (is (str/includes? (markup) "Stop waiting for stage opening")))
    (let [matched (install-pushed! "opened-without-receipt"
                                   {:revision 3 :staged-cues [(assoc stage :stage-id id :sequence 0)]})]
      (is (= 1 (count (:dispatch-n matched))))
      (step! (first (:dispatch-n matched)))
      (is (not (str/includes? (markup) "Stop waiting for stage opening")))
      (is (str/includes? (markup) (str "data-stage-id=\"" id "\""))))))

(deftest a-refusal-arriving-before-replacement-stays-with-the-old-stage
  (reset! rf-db/app-db (stream-db))
  (let [launch (request (step! [::staging/launch stage-ref nil stage-versions]))]
    (step! (conj (:on-failure launch) "The staged cue was replaced."))
    (is (str/includes? (markup) "The staged cue was replaced."))
    (install-pushed! "replacement-after-http" {:revision 2 :staged-cues [(assoc stage :sequence 8)]})
    (is (not (str/includes? (markup) "The staged cue was replaced.")))
    (is (nil? (get-in @rf-db/app-db [:ui :cue-staging :error])))
    (is (= 8 (get-in (request (step! [::staging/launch [owner "s" 8] nil stage-versions]))
                     [:fields :stage-sequence])))))
