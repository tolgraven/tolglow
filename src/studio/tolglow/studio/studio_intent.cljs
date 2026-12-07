(ns tolglow.studio.studio-intent
  "The Studio end of a Push in Studio mode (#1415). The Push can't run
  Studio-only actions (views, tabs, action macros) itself, so it publishes
  each as an intent and the Studio tab you touched last runs it:

  - Claim: a pointer or key press posts POST /api/studio/claim {:tab-id}, at
    most once a second; the claimant renews ({:renew? true}, which never
    steals) every `renew-ms` so a Push-only session keeps its tab.
  - Intent: the owner publishes [:status :studio-intent] {:tab-id claimant
    :seq :action :args}. The claimant runs each new :seq through
    :actions/invoke from surface :push (so a recording macro records it) and
    answers POST /api/studio/ack {:tab-id :seq :status :message}.
  - Report: the claimant posts POST /api/studio/report {:tab-id :view
    :actions} (actions/studio-report) whenever it changes, debounced, so the
    Push display shows the current view's actions.

  The tab ID is Studio's per-load session. Calls fail quietly: an owner
  without these endpoints just has no Push Studio mode."
  (:require [re-frame.core :as rf]
            [re-frame.db :as rf-db]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.command-palette :as palette]))

(def claim-interval-ms 1000)
(def renew-ms 10000)
(def report-debounce-ms 100)

(defonce ^:private state
  ;; :claimed-at last claim post; :ran last intent :seq run; :report last
  ;; report sent; :report-timer pending debounce.
  (atom {:claimed-at 0 :ran nil :report nil :report-timer nil}))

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

(defn- post [path body]
  [:studio/http {:path path :body body :timeout-ms 3000
                 :on-success [::answered] :on-failure [::answered]}])

(rf/reg-event-fx ::answered (fn [_ _] {}))

(rf/reg-event-fx ::claim
  (fn [{:keys [db]} [_ renew?]]
    {:fx [(post "/api/studio/claim" (cond-> {:tab-id (:session db)} renew? (assoc :renew? true)))]}))

(rf/reg-event-fx ::report
  (fn [_ [_ body]] {:fx [(post "/api/studio/report" body)]}))

(defn intent-fx
  "Effects that run intent {:seq :action :args} in db from surface :push and
  then ack it, or that refuse it at once when the action can't run here."
  [db {:keys [seq action args]}]
  (let [id (keyword action)
        ack (fn [status message] (post "/api/studio/ack" (cond-> {:tab-id (:session db) :seq seq :status status}
                                                           message (assoc :message message))))
        definition (or (actions/by-id id)
                       (some #(when (= id (:id %)) %) (:extra (palette/context db))))]
    (cond
      (not (actions/allowed? definition :push))
      {:fx [(ack "refused" (str (or (:title definition) (str action)) " can't run from a Push."))]}
      (not (actions/available? definition (palette/context db)))
      {:fx [(ack "refused" (str (:title definition) " can't run now."))]}
      :else
      {:fx [[:dispatch [:actions/invoke id :push args [::ran seq]]]]})))

(rf/reg-event-fx ::run
  (fn [{:keys [db]} [_ intent]] (intent-fx db intent)))

(rf/reg-event-fx ::ran
  ;; An owner command's acknowledgement arrives appended.
  (fn [{:keys [db]} [_ seq ack]]
    (let [refused? (#{"rejected" :rejected "refused" :refused} (:status ack))]
      {:fx [(post "/api/studio/ack" (cond-> {:tab-id (:session db) :seq seq :status (if refused? "refused" "accepted")}
                                      refused? (assoc :message (or (:message ack) (:reason ack) "Refused."))))]})))

(defn new-intent
  "The intent in db this tab should run, given the last :seq it ran, or nil.
  The first one seen after load is only remembered: an intent from before
  this tab claimed isn't its to replay."
  [db ran]
  (let [{:keys [seq action] :as current} (intent db)]
    (when (and (claimant? db) (number? seq) (some? action) (some? ran) (> seq ran))
      current)))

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
                      (swap! state assoc :report body)
                      (rf/dispatch [::report body]))))))
            report-debounce-ms))))

(defn- on-db-change [_ _ old db]
  (let [{:keys [ran]} @state
        seq (:seq (intent db))]
    (when (and (nil? ran) (claimant? db))
      ;; Becoming claimant: anything already published predates the claim.
      (swap! state assoc :ran (if (number? seq) seq -1)))
    (when-let [next-intent (new-intent db (:ran @state))]
      (swap! state assoc :ran (:seq next-intent))
      (rf/dispatch [::run next-intent]))
    (when (and (claimant? old) (not (claimant? db)))
      ;; Another tab took over; a later claim starts afresh.
      (swap! state assoc :ran nil :report nil))
    (when (claimant? db) (schedule-report!))))

(defn claim!
  "A pointer or key press in this tab: claim the Push's Studio, at most once
  per `claim-interval-ms`."
  [_]
  (let [now (.now js/Date)]
    (when (> (- now (:claimed-at @state)) claim-interval-ms)
      (swap! state assoc :claimed-at now)
      (rf/dispatch [::claim false]))))

(defonce ^:private renewal (atom nil))

(defn install!
  "Watch for intents and report changes, and renew the claim while claimant."
  []
  (add-watch rf-db/app-db ::studio-intent on-db-change)
  (some-> @renewal js/clearInterval)
  (reset! renewal (js/setInterval #(when (claimant? @rf-db/app-db) (rf/dispatch [::claim true])) renew-ms)))
