(ns tolglow.studio.device-retirement
  "Device sessions a restore, import or restart retired (#905, #907). Reads
  :status :device-retirement, the same map the REPL reads from show/snapshot:
  counters, the IDs still closing, the last close or reopen error and the
  last connect refused with :device/closing, from whichever surface asked,
  in the REPL's message and code.
  The status changes only when a session retires, closes, is refused or
  connects, never per frame, and this panel subscribes to that slice alone.
  Retired MIDI controller sessions can be reconnected from here (#928),
  through the same show/reconnect-device! request the REPL sends; Studio
  opens no other device.
  A connected session whose MIDI lease ends is disconnected and counted
  under :lease-lost (#1124, #1130)."
  (:require [re-frame.core :as rf]
            [tolglow.studio.events :as events]
            [tolglow.studio.ui.help :as help]
            [tolglow.studio.ui.row :as row]))

(def counters
  "Counter key, label and whether a non-zero value is a problem."
  [[:pending "Closing" false] [:retired "Closed" false] [:failed "Close failed" true]
   [:reopen-failed "Reopen failed" true] [:abandoned "Abandoned at stop" true]
   [:late "Closed after stop" false] [:refused "Refused connects" false]
   [:lease-lost "MIDI lease lost" true]])

(defn closing-ids
  "The session IDs still closing, sorted."
  [{:keys [closing]}]
  (vec (sort closing)))

(defn refusal
  "A projected refusal as {:message :code :session-id}."
  [data]
  (select-keys data [:message :code :session-id]))

(defn code-text
  "A :code as the REPL prints it, e.g. :device/closing."
  [code]
  (when (some? code) (str ":" (if (keyword? code) (subs (str code) 1) code))))

(rf/reg-sub ::status (fn [db _] (get-in db [:show :status :device-retirement])))

(rf/reg-sub ::reconnect (fn [db _] (get-in db [:show :status :device-reconnect])))

(rf/reg-sub ::requests (fn [db _] (:device-reconnect db)))

(def state-labels
  "Each projected session state as the panel reads it, and whether Reconnect is offered."
  {"reconnectable" ["Disconnected" true] "connecting" ["Connecting" false] "closing" ["Closing" false]
   "restoring" ["Reopening after restore" false] "repl-only" ["Reconnect at the REPL" false]})

(defn reconnect-request
  "The body Studio sends to /api/devices/reconnect: the session and the show
  session it was chosen in, as show/reconnect-device! requires."
  [db session-id]
  {:session-id session-id :runtime-id (get-in db [:show :runtime-id]) :expected-epoch (get-in db [:show :epoch])})

(rf/reg-event-fx ::reconnect
  (fn [{:keys [db]} [_ session-id]]
    {:db (-> db (assoc-in [:device-reconnect :pending session-id] true)
             (update-in [:device-reconnect :errors] dissoc session-id))
     :fx [[:studio/http {:path "/api/devices/reconnect" :body (reconnect-request db session-id)
                         :timeout-ms 6000
                         :on-success [::reconnect-sent session-id]
                         :on-failure [::reconnect-failed session-id]}]]}))

(rf/reg-event-db ::reconnect-sent
  (fn [db [_ session-id _]]
    (update-in db [:device-reconnect :pending] dissoc session-id)))

(rf/reg-event-db ::reconnect-failed
  (fn [db [_ session-id message]]
    (-> db (update-in [:device-reconnect :pending] dissoc session-id)
        (assoc-in [:device-reconnect :errors session-id] message))))

(defn- refusal-line [{:keys [message code session-id]}]
  [:span.retirement-refusal-text
   [:span message]
   (when code [:code.retirement-code (code-text code)])
   (when session-id [:span.retirement-id session-id])])

(defn- reconnect-list
  "Retired sessions that may come back: Reconnect for MIDI controllers whose
  options were plain data, the state otherwise, and the last result."
  []
  (let [{:keys [sessions last-result]} @(rf/subscribe [::reconnect])
        {:keys [pending errors]} @(rf/subscribe [::requests])]
    (when (or (seq sessions) last-result)
      [:div.device-reconnect
       (when (seq sessions)
         (into [:ul.retirement-sessions {:aria-label "Retired device sessions"}]
               (for [{:keys [session-id kind state]} sessions
                     :let [[label offered?] (get state-labels (events/wire-id state) [(events/wire-id state) false])
                           waiting? (get pending session-id)]]
                 ^{:key session-id}
                 [:li.retirement-session {:class (events/wire-id state)}
                  [:div.retirement-session-line
                   [:span.retirement-id session-id]
                   (when kind [:code.retirement-code (code-text kind)])
                   [:span.retirement-state label]
                   (when offered?
                     [:button.button {:type "button" :disabled (boolean waiting?)
                                      :on-click #(rf/dispatch [::reconnect session-id])}
                      (if waiting? "Reconnecting…" "Reconnect")])]
                  (when-let [error (get errors session-id)]
                    [:p.connection-error {:role "status"} error])])))
       (when last-result
         (let [{:keys [session-id status message code]} last-result]
           [:p.retirement-refusal {:role "status"} [:span.small.muted "Last reconnect · "]
            [:span.retirement-refusal-text
             [:span (if (= "accepted" (events/wire-id status)) "Connected" (or message "Failed"))]
             (when code [:code.retirement-code (code-text code)])
             [:span.retirement-id session-id]]]))])))

(defn panel
  "Connections panel for retired device sessions."
  []
  (let [status @(rf/subscribe [::status])
        skin (some-> @(rf/subscribe [:ui/knob-skin]) name)
        ids (closing-ids status)
        ;; A session the retired list already shows as Closing (with its kind)
        ;; is listed once, there. One it shows as restoring or connecting
        ;; keeps its Closing row: it still holds its port.
        listed (into #{} (keep #(when (= "closing" (events/wire-id (:state %))) (:session-id %)))
                     (:sessions @(rf/subscribe [::reconnect])))
        {:keys [last-error last-refusal last-lease-loss]} status]
    [:section.panel.device-retirement {:aria-label "Device sessions" :data-skin skin}
     [:div.panel-top [:span.section-label "DEVICE SESSIONS"]
      [:span.connection-chip {:class (when (empty? ids) "active")} [:i]
       (cond (nil? status) "Waiting for the show"
             (seq ids) (str (count ids) " still closing")
             :else "None closing")]]
     [:div.form-body
      [help/<help> "Device sessions" "Device sessions closing after a restore, import or restart. Reconnect MIDI controllers here."
       "A MIDI controller whose cable or helper goes away also retires itself. Each session closes on its own lane, so a stuck display or MIDI write holds only that session, and its ID cannot connect again until it has closed. Other devices reconnect at the REPL."]
      (when status
        (into [:dl.retirement-counts]
              (for [[key label problem?] counters
                    :let [value (get status key 0)]]
                ^{:key key}
                [:div.retirement-count {:class (when (and problem? (pos? value)) "problem")}
                 [:dt label] [:dd value]])))
      (when-let [ids (seq (remove listed ids))]
        (into [:ul.retirement-sessions {:aria-label "Device sessions still closing"}]
              (for [id ids]
                ^{:key id}
                [:li.retirement-session.closing
                 [:div.retirement-session-line [:span.retirement-id id] [:span.retirement-state "Closing"]]])))
      (when last-error
        [:p.connection-error {:role "status"}
         (str (case (events/wire-id (:stage last-error))
                "reopen" "Last reopen failed: " "lane" "Last retirement could not start: " "Last close failed: ")
              (:message last-error) (when-let [c (:class last-error)] (str " (" c ")")))])
      (when last-refusal
        [:p.retirement-refusal {:role "status"} [:span.small.muted "Last refused connect · "]
         [refusal-line (refusal last-refusal)]])
      (when last-lease-loss
        [:p.retirement-refusal {:role "status"} [:span.small.muted "Last MIDI lease lost · "]
         [:span.retirement-refusal-text
          [:span "Disconnected"]
          (when-let [reason (:reason last-lease-loss)] [:code.retirement-code (code-text reason)])
          [:span.retirement-id (:session-id last-lease-loss)]]])
      [reconnect-list]
      [:p.small.muted "At the REPL: (get-in (show/snapshot runtime) [:status :device-retirement])."]]]))

(defn row
  "Device sessions as a Connections row: quiet while none is closing."
  []
  (let [status @(rf/subscribe [::status])
        ids (closing-ids status)]
    [row/row {:id "connections/device-sessions" :body-class "connection-form" :title "Device sessions"
              :status (cond (nil? status) :info (seq ids) :warning :else :success)
              :values [["" (cond (nil? status) "waiting for the show"
                                 (seq ids) (str (count ids) " still closing")
                                 :else "none closing")]]}
     [panel]]))
