(ns tolglow.studio.studio-intent-test
  "The Studio end of a Push in Studio mode (#1415): which tab runs an
  intent, how it is run and acked, and what the report lists."
  (:require [cljs.test :refer-macros [deftest is testing]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.command-palette]
            [tolglow.studio.events]
            [tolglow.studio.studio-intent :as studio-intent]))

(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(defn- tab [intent]
  (cond-> {:show {:epoch 1 :runtime-id "rt"} :session "tab" :ui {:view :perform}}
    intent (assoc-in [:server-projection :view :status :studio-intent] intent)))

(defn- posts [fx]
  (keep (fn [[k v]] (when (= :studio/http k) [(:path v) (:body v)])) (:fx fx)))

(deftest only-the-claimant-runs-new-intents
  (is (studio-intent/claimant? (tab {:tab-id "tab"})))
  (is (not (studio-intent/claimant? (tab {:tab-id "other"}))))
  (is (not (studio-intent/claimant? (tab nil))))
  (let [intent {:tab-id "tab" :seq 4 :action :view/rig}]
    (is (= intent (studio-intent/new-intent (tab intent) 3)))
    (is (nil? (studio-intent/new-intent (tab intent) 4)) "A :seq already run")
    (is (nil? (studio-intent/new-intent (tab intent) nil)) "Before this tab knew it was claimant")
    (is (nil? (studio-intent/new-intent (tab (assoc intent :tab-id "other")) 3)))
    (is (nil? (studio-intent/new-intent (tab {:tab-id "tab"}) -1)) "A claim with no intent yet"))
  (testing "becoming claimant counts the previous claimant's last intent as run"
    (is (= 3 (studio-intent/ran-on-claim (tab {:tab-id "other" :seq 3 :action :view/rig}))))
    (is (= -1 (studio-intent/ran-on-claim (tab nil))))
    (is (some? (studio-intent/new-intent (tab {:tab-id "tab" :seq 4 :action :view/rig})
                                         (studio-intent/ran-on-claim (tab {:tab-id "other" :seq 3}))))
        "An intent published with the claim still runs")))

(deftest intents-run-from-the-push-surface-and-ack
  (testing "a Studio action runs through invoke from :push"
    (let [fx (transition (tab nil) [::studio-intent/run {:seq 7 :action "view/rig"}])]
      (is (= [:dispatch [:actions/invoke :view/rig :push nil [::studio-intent/ran 7 :view/rig]]] (first (:fx fx))))
      (is (= #{7} (get-in fx [:db :studio-intent :pending])))
      (testing "and is refused if it hasn't finished by the deadline"
        (let [[_ {:keys [dispatch]}] (second (:fx fx))]
          (is (= "refused" (:status (second (first (posts (transition (:db fx) dispatch)))))))
          (is (nil? (transition (assoc-in (:db fx) [:studio-intent :pending] #{}) dispatch)) "Not once it finished")))))
  (testing "a command missing its arguments is refused"
    (let [[[_ body]] (posts (transition (tab nil) [::studio-intent/run {:seq 10 :action :show/master-set}]))]
      (is (= "refused" (:status body)))
      (is (re-find #"Missing argument" (:message body)))))
  (testing "an action the Push can't run is refused at once"
    (let [[[path body]] (posts (transition (tab nil) [::studio-intent/run {:seq 8 :action :repl/eval}]))]
      (is (= "/api/studio/ack" path))
      (is (= {:tab-id "tab" :seq 8 :status "refused"} (dissoc body :message)))))
  (testing "an unavailable action is refused"
    (let [[[_ body]] (posts (transition (tab nil) [::studio-intent/run {:seq 9 :action :action-macro/stop}]))]
      (is (= "refused" (:status body)))))
  (testing "done: accepted, or refused when the owner refused its command"
    (let [pending (assoc-in (tab nil) [:studio-intent :pending] #{7})]
      (is (= [["/api/studio/ack" {:tab-id "tab" :seq 7 :status "accepted"}]]
             (posts (transition pending [::studio-intent/ran 7 :view/rig]))))
      (is (= "refused" (:status (second (first (posts (transition pending [::studio-intent/ran 7 :show/play {:status "rejected" :message "no"}])))))))
      (is (nil? (transition (tab nil) [::studio-intent/ran 7 :view/rig])) "Acked once")))
  (testing "the intent's view switch is recorded like any step"
    (let [db (assoc-in (tab nil) [:actions :recording] {:register "a" :steps []})
          fx (transition db [:actions/invoke :view/rig :push nil [::studio-intent/ran 7 :view/rig]])]
      (is (= [:view/rig] (map :id (get-in fx [:db :actions :recording :steps])))))))

(deftest the-report-lists-push-actions-current-view-first
  (let [{:keys [tab-id view actions]} (studio-intent/report (assoc-in (tab nil) [:ui :view] :perform))
        ids (map :id actions)]
    (is (= ["tab" :perform] [tab-id view]))
    (is (<= (count actions) actions/studio-report-limit))
    (is (= :perform/toggle-edit (first ids)) "The current view's own action ranks first")
    (is (some #{:view/rig} ids))
    (is (not-any? #{:repl/eval :action-macro/run :show/master-set :show/blackout-set} ids)
        "Macro-only and argument-taking actions stay off")
    (is (every? #(contains? % :command?) actions))
    (testing "recording marks Stop running and Record unavailable"
      (let [actions (:actions (studio-intent/report (assoc-in (tab nil) [:actions :recording] {:register "a" :steps []})))
            by-id (into {} (map (juxt :id identity)) actions)]
        (is (:running? (by-id :action-macro/stop)))
        (is (false? (:available? (by-id :action-macro/record))))))
    (testing "a recorded macro is listed and blinks while it replays"
      (let [db (-> (tab nil) (assoc-in [:actions :macros :a] {:steps [{:id :tabs/next}]})
                   (assoc-in [:actions :running] {:register "a" :run-id "r"}))
            macro (some #(when (= :action-macro/a (:id %)) %) (:actions (studio-intent/report db)))]
        (is (:running? macro))))))

(deftest a-push-learn-press-opens-the-palette-in-the-claimant
  (let [with-learned (fn [db learned] (assoc-in db [:server-projection :view :status :controller-learn :learned] learned))
        old (with-learned (tab {:tab-id "tab"}) {:device-kind :push-3 :control :note :at 3})
        learned {:device-kind :push-3 :control :lower-1 :at 7 :pick? true :tab-id "tab"}]
    (is (= learned (studio-intent/pick-for old (with-learned old learned) false)) "The claimant opens it, focused or not")
    (is (nil? (studio-intent/pick-for old (with-learned old (assoc learned :tab-id "other")) true)) "Another tab's pick")
    (is (= (dissoc learned :tab-id) (studio-intent/pick-for old (with-learned old (dissoc learned :tab-id)) true))
        "No claimant: the focused tab")
    (is (nil? (studio-intent/pick-for old (with-learned old (dissoc learned :tab-id)) false)))
    (is (nil? (studio-intent/pick-for old (with-learned old (dissoc learned :pick?)) true)) "Studio's own learn")
    (is (nil? (studio-intent/pick-for (with-learned old learned) (with-learned old learned) false)) "Seen already")
    (is (nil? (studio-intent/pick-for {} (with-learned old learned) false)) "Not on the first projection")
    (is (nil? (studio-intent/pick-for old (assoc-in (with-learned old learned) [:ui :palette :capturing] :show/play) false))
        "A row capturing a binding")))
