(ns tolglow.studio.studio-intent
  "The Studio end of a Push in Studio mode (#1415). The Push can't run
  Studio-only actions (views, tabs, action macros) itself, so it publishes
  each as an intent and the Studio tab you touched last runs it:

  - Claim: a pointer or key press posts POST /api/studio/claim {:tab-id}, at
    most once a second; the claimant renews ({:renew? true}, which only
    refreshes a claim it still holds) every `renew-ms`, so a Push-only
    session keeps its tab.
  - Intent: the owner publishes [:status :studio-intent] {:tab-id claimant
    :runtime-id :seq :action :args} (:seq restarts with the runtime). The claimant runs each new :seq through
    :actions/invoke from surface :push (so a recording macro records it) and
    answers POST /api/studio/ack {:tab-id :seq :status :message}.
  - Report: the claimant posts POST /api/studio/report {:tab-id :view
    :actions} (actions/studio-report) whenever it changes, debounced, so the
    Push display shows the current view's actions.

  A Push's Learn button (#1447) arms learn; the control it learns carries
  the claimant's :tab-id, and that tab opens the palette to pick the action
  the control runs (pick-for).

  The tab ID is Studio's per-load session. Calls fail quietly: an owner
  without these endpoints just has no Push Studio mode."
  (:require [re-frame.core :as rf]
            [re-frame.db :as rf-db]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.command-palette :as palette]))

(def claim-interval-ms 1000)

(def renew-ms 10000)

(def report-debounce-ms 100)

(def ack-deadline-ms
  "An intent not finished by then (its command failed, or invoke stopped
  without running it) is acked as refused."
  6000)

(defonce ^:private state
  ;; :claimed-at last claim post; :mine? this tab claimed and no other tab
  ;; has been seen to hold the claim since; :ran last intent :seq run;
  ;; :report last report the owner took; :report-timer pending debounce.
  (atom {:claimed-at 0 :mine? false :ran nil :report nil :report-timer nil}))

(defn- intent [db] (get-in db [:server-projection :view :status :studio-intent]))

(defn claimant?
  "Whether this tab (db's session) is the owner's Studio claimant."
  [db]
  (let [tab (:tab-id (intent db))]
    (and (some? tab) (= (str tab) (str (:session db))))))

(defn report
  "The report body this tab would post for db."
  [db]
  {:tab-id (:session db) :view (get-in db [:ui :view])
   :actions (actions/studio-report (palette/context db))})

(defn- report-inputs [db] [(get-in db [:ui :view]) (:actions db) (some? (:show db))])

(defn- post
  ([path body] (post path body [::answered] [::answered]))
  ([path body on-success on-failure]
   [:studio/http {:path path :body body :timeout-ms 3000 :on-success on-success :on-failure on-failure}]))

(rf/reg-event-fx ::answered (fn [_ _] {}))

(rf/reg-event-fx ::claim
  (fn [{:keys [db]} [_ renew?]]
    {:fx [(post "/api/studio/claim" (cond-> {:tab-id (:session db)} renew? (assoc :renew? true)))]}))

(rf/reg-event-fx ::report
  (fn [_ [_ body]] {:fx [(post "/api/studio/report" body [::reported body] [::answered])]}))

;; Only a report the owner took is remembered, so a lost one is sent again.
(rf/reg-event-fx ::reported (fn [_ [_ body]] (swap! state assoc :report body) {}))

(defn- ack-fx [db seq status message]
  (post "/api/studio/ack" (cond-> {:tab-id (:session db) :seq seq :status status} message (assoc :message message))))

(defn intent-fx
  "Effects that run intent {:seq :action :args} in db from surface :push and
  then ack it, or that refuse it at once when the action can't run here. A
  run not finished within `ack-deadline-ms` is refused then."
  [db {:keys [seq action args]}]
  (let [id (keyword action)
        context (palette/context db)
        definition (or (actions/by-id id) (some #(when (= id (:id %)) %) (:extra context)))
        title (or (:title definition) (str action))
        problem (cond
                  (not (actions/allowed? definition :push)) (str title " can't run from a Push.")
                  (and (:command definition) (:error (actions/command-for definition args)))
                  (str title ": " (:error (actions/command-for definition args)))
                  (not (actions/available? definition context)) (str title " can't run now."))]
    (if problem
      {:fx [(ack-fx db seq "refused" problem)]}
      {:db (update-in db [:studio-intent :pending] (fnil conj #{}) seq)
       :fx [[:dispatch [:actions/invoke id :push args [::ran seq id]]]
            [:dispatch-later {:ms ack-deadline-ms :dispatch [::deadline seq title]}]]})))

(rf/reg-event-fx ::run
  (fn [{:keys [db]} [_ intent]] (intent-fx db intent)))

(rf/reg-event-fx ::ran
  ;; An owner command's acknowledgement arrives appended.
  (fn [{:keys [db]} [_ seq id ack]]
    (when (contains? (get-in db [:studio-intent :pending]) seq)
      (let [refused? (#{"rejected" :rejected "refused" :refused} (:status ack))
            on-ack (:on-ack (actions/by-id id))]
        {:db (update-in db [:studio-intent :pending] disj seq)
         :fx (cond-> [(ack-fx db seq (if refused? "refused" "accepted")
                              (when refused? (or (:message ack) (:reason ack) "Refused.")))]
               ;; What the action shows when the owner answers (a preference's credit, #838).
               (and on-ack (map? ack) (not refused?)) (conj [:dispatch (conj on-ack ack)]))}))))

(rf/reg-event-fx ::deadline
  (fn [{:keys [db]} [_ seq title]]
    (when (contains? (get-in db [:studio-intent :pending]) seq)
      {:db (update-in db [:studio-intent :pending] disj seq)
       :fx [(ack-fx db seq "refused" (str title " did not finish."))]})))

(defn new-intent
  "The intent in db this tab should run, given the last :seq it ran, or nil."
  [db ran]
  (let [{:keys [seq action] :as current} (intent db)]
    (when (and (claimant? db) (number? seq) (some? action) (some? ran) (> seq ran))
      current)))

(defn ran-on-claim
  "The :seq to count as run when this tab becomes claimant between old and
  db: the previous claimant's last one, so a new intent published with the
  claim still runs."
  [old]
  (let [seq (:seq (intent old))] (if (number? seq) seq -1)))

(defn- schedule-report! []
  (when-not (:report-timer @state)
    (swap! state assoc :report-timer
           (js/setTimeout
            (fn []
              (swap! state assoc :report-timer nil)
              (let [db @rf-db/app-db]
                (when (claimant? db)
                  (let [body (report db)]
                    (when (not= body (:report @state))
                      (rf/dispatch [::report body]))))))
            report-debounce-ms))))

(defn- learned [db] (get-in db [:server-projection :view :status :controller-learn :learned]))

(defn pick-for
  "The control a Push's Learn button learned (#1447) that this tab should
  open the palette for, between old and db, or nil: a new :pick? press for
  this tab, or for the focused tab when no tab held the claim. focused? is
  whether this window has focus. A row capturing a binding takes no pick."
  [old db focused?]
  (let [{:keys [pick? tab-id at] :as current} (learned db)]
    (when (and pick? (some? at) (some? (get-in old [:server-projection :view]))
               (nil? (get-in db [:ui :palette :capturing]))
               (not= at (:at (learned old)))
               (if (some? tab-id) (= (str tab-id) (str (:session db))) focused?))
      current)))

(defn- on-db-change [_ _ old db]
  (when-let [control (pick-for old db (.hasFocus js/document))]
    (rf/dispatch [:palette/open-bind control]))
  (let [claimant (claimant? db)
        holder (:tab-id (intent db))]
    (when (and (some? holder) (not claimant))
      ;; Another tab holds the claim: stop renewing; a later claim starts afresh.
      (swap! state assoc :mine? false :ran nil :report nil))
    (when claimant
      (when (or (nil? (:ran @state)) (not (claimant? old))
                ;; :seq restarts at 1 with a new show runtime.
                (not= (:runtime-id (intent old)) (:runtime-id (intent db))))
        (swap! state assoc :ran (if (claimant? old) -1 (ran-on-claim old))))
      (when-let [next-intent (new-intent db (:ran @state))]
        (swap! state assoc :ran (:seq next-intent))
        (rf/dispatch [::run next-intent]))
      (when (or (not (claimant? old)) (not= (report-inputs old) (report-inputs db)))
        (schedule-report!)))))

(defn claim!
  "A pointer or key press in this tab: claim the Push's Studio, at most once
  per `claim-interval-ms`."
  [_]
  (let [now (.now js/Date)]
    (when (> (- now (:claimed-at @state)) claim-interval-ms)
      (swap! state assoc :claimed-at now :mine? true)
      (rf/dispatch [::claim false]))))

(defonce ^:private renewal (atom nil))

(defn- renew! []
  ;; From the tab that claimed last. The owner refreshes only a claim this
  ;; tab still holds, so a renewal never steals one.
  (when (:mine? @state)
    (rf/dispatch [::claim true])
    ;; And resend the report, in case the owner lost it.
    (swap! state assoc :report nil)
    (when (claimant? @rf-db/app-db) (schedule-report!))))

(defn install!
  "Watch for intents and report changes, and renew the claim."
  []
  (add-watch rf-db/app-db ::studio-intent on-db-change)
  (some-> @renewal js/clearInterval)
  (reset! renewal (js/setInterval renew! renew-ms)))
