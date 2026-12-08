(ns tolglow.studio.agent-access
  "The listener's HTTP agent credential on the Connections page (#930): the
  agent sessions that used it, and a live Revoke. The REPL reads and revokes
  the same credential with `tolglow.studio/agent-credential` and
  `tolglow.studio/revoke-agent-credential!`."
  (:require [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.ui.row :as row]))

(def ^:private path [:ui :agent-credential])

(rf/reg-event-fx ::load
  (fn [{:keys [db]} _]
    {:db (assoc-in db (conj path :loading?) true)
     :studio/http {:path "/api/agent/credential" :raw-response? true
                   :on-success [::loaded] :on-failure [::failed]}}))

(rf/reg-event-db ::loaded
  (fn [db [_ status]]
    (update-in db path #(-> % (assoc :status status) (dissoc :loading? :error :pending :confirm?)))))

(rf/reg-event-db ::failed
  (fn [db [_ message]]
    (update-in db path #(-> % (assoc :error (str message)) (dissoc :loading? :pending)))))

(rf/reg-event-db ::confirm
  (fn [db [_ confirm?]]
    (assoc-in db (conj path :confirm?) (boolean confirm?))))

(rf/reg-event-fx ::revoke
  (fn [{:keys [db]} _]
    {:db (update-in db path #(-> % (assoc :pending true) (dissoc :error)))
     :studio/http {:path "/api/agent/credential/revoke" :body {} :typed? true :raw-response? true
                   :on-success [::loaded] :on-failure [::failed]}}))

(rf/reg-sub ::state (fn [db _] (get-in db path)))

(defn- clock-time [ms]
  (when (number? ms) (.toLocaleTimeString (js/Date. ms))))

(defn view
  "Pure markup for one credential `state` ({:status :error :pending :confirm?})."
  [{:keys [status error pending confirm? loading?]} connected?]
  (let [{:keys [configured? revoked? revoked-at-ms sessions]} status]
    [:section.agent-credential.panel {:aria-label "HTTP agent credential"}
     [:div.panel-top [:strong "HTTP agent credential"]
      [:span.small.muted {:data-credential (cond (nil? status) "unknown" (not configured?) "none"
                                                 revoked? "revoked" :else "active")}
       (cond (nil? status) (if loading? "Reading…" "Not read")
             (not configured?) "None configured"
             revoked? (str "Revoked" (some->> (clock-time revoked-at-ms) (str " at ")))
             :else "Active")]
      [:button.text-button {:data-icon "refresh-cw" :type "button" :disabled (boolean loading?) :on-click #(rf/dispatch [::load])} "Refresh"]]
     (when (and configured? (not revoked?))
       (if confirm?
         [:div.agent-credential-confirm
          [:span.small "Refuse this credential on every request from now on? Agents need a listener restart with a new token."]
          [:button.text-button {:data-icon "ban" :type "button" :disabled (or pending (not connected?))
                                :aria-label "Confirm revoking the agent credential"
                                :on-click #(rf/dispatch [::revoke])} "Revoke now"]
          [:button.text-button {:data-icon "check" :type "button" :on-click #(rf/dispatch [::confirm false])} "Keep"]]
         [:button.text-button {:data-icon "ban" :type "button" :disabled (not connected?)
                               :aria-label "Revoke the agent credential"
                               :on-click #(rf/dispatch [::confirm true])} "Revoke…"]))
     (when (and configured? (seq sessions))
       [:ul.agent-credential-sessions {:aria-label "HTTP agent sessions"}
        (for [{:keys [session-id calls last-ms]} sessions]
          ^{:key session-id}
          [:li {:data-session session-id}
           [:span session-id] [:span.small.muted (str calls (if (= 1 calls) " call" " calls")
                                                      (some->> (clock-time last-ms) (str " · last ")))]])])
     (when (and configured? (empty? sessions))
       [:p.small.muted "No HTTP agent has called the tool route with it yet."])
     (when (and status (not configured?))
       [:p.small.muted "Bind one with :auth {:agent-token-env …} on the listener."])
     (when error [:p.small {:role "alert"} error])]))

(defn panel
  "Reads the credential when the Connections page opens."
  []
  (r/create-class
   {:display-name "agent-credential"
    :component-did-mount (fn [_] (rf/dispatch [::load]))
    :reagent-render (fn []
                      [view @(rf/subscribe [::state]) @(rf/subscribe [::connected?])])}))

(rf/reg-sub ::connected? (fn [db _] (boolean (get-in db [:connection :connected?]))))

(defn row
  "The HTTP agent credential as a Connections row."
  []
  (let [{:keys [status loading?]} @(rf/subscribe [::state])
        {:keys [configured? revoked? sessions]} status]
    [row/row {:id "connections/agent-access" :title "Agent access"
              :status (cond (nil? status) :info (not configured?) :faint revoked? :warning :else :success)
              :values [["" (cond (nil? status) (if loading? "reading" "not read")
                                 (not configured?) "no credential"
                                 revoked? "revoked"
                                 :else "active")]
                       ["sessions" (when (and configured? (seq sessions)) (count sessions))]]}
     [panel]]))
