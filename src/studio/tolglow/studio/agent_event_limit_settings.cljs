(ns tolglow.studio.agent-event-limit-settings
  "The operator's agent schedule allowances (#831): events and looks per bar,
  pending events, cancellations per phrase and minimum dwell, with this bar's
  counts. Each limit saves on its own against the value it was edited from."
  (:require [re-frame.core :as rf]
            [tolglow.studio.agent-limit-form :as limit-form]))

(def ^:private limits-path (conj limit-form/view-path :agent-event-limits))

(def rows
  "Each editable limit: its key, label and help."
  [{:key :events-per-bar :label "Agent events per bar" :help "All agents together, counted in the bar each event falls due."}
   {:key :events-per-bar-per-source :label "Per agent per bar" :help "One agent session's share of a bar."}
   {:key :looks-per-bar :label "Looks launched per bar" :help "Persistent launches; one-shots are not counted."}
   {:key :pending-events :label "Pending agent events" :help "At most 256, the scheduler's size."}
   {:key :cancels-per-phrase :label "Own cancels per phrase" :help "An agent withdrawing everything it has pending is never refused."}
   {:key :dwell-bars :label "Minimum look dwell (bars)" :help "Before an agent may end a look an agent launched. 0 turns it off."}
   {:key :moods-per-bar :label "Mood changes per bar" :help "Agent auto changes falling due in one bar."}
   {:key :moods-per-phrase :label "Mood changes per phrase" :help "Pending and applied; a withdrawn change does not count."}
   {:key :palettes-per-phrase :label "Palette changes per phrase" :help "Agent auto changes that set a palette."}])

(defn- form-key [k] (keyword "tolglow.studio.agent-event-limit-settings" (str "form-" (name k))))

(defn- setting [k] {:form-key (form-key k) :limit-path (conj limits-path :next-limits k)})

(def paths
  (let [s (setting :events-per-bar)]
    (vec (concat [limits-path] (for [{k :key} rows] [(form-key k)])
                 (remove #{(:limit-path s) [(:form-key s)]} (limit-form/paths s))))))

(defn settle
  "Confirm or drop each limit's draft against the installed projection."
  [db]
  (reduce (fn [db {k :key}] (limit-form/settle db (setting k))) db rows))

(rf/reg-event-db ::edit
  (fn [db [_ k identity displayed value]]
    (limit-form/edit db (setting k) identity displayed {:text value})))

(rf/reg-event-db ::reset
  (fn [db [_ k identity]]
    (limit-form/reset-draft db (setting k) identity)))

(rf/reg-event-fx ::save
  (fn [{:keys [db]} [_ k identity]]
    (let [s (setting k)
          {:keys [text baseline]} (limit-form/draft db s)
          value (limit-form/parse-limit text)
          {:keys [id] :as result} (when (some? text)
                                  (limit-form/begin-save db s identity value "Enter a whole number, zero or higher."))]
      (if id
        (let [receipt [::received k identity id]]
          {:db (:db result)
           :studio/http {:path "/api/settings" :typed? true :raw-response? true :timeout-ms 7000
                         :body {:scope :agent-event-limits :values {k value}
                                :expected-event-limits {k baseline} :runtime-id (:runtime-id identity)
                                :expected-epoch (:epoch identity) :source {:session-id (:session db)}}
                         :on-success receipt :on-rejection receipt
                         :on-uncertain [::uncertain k identity id] :on-failure [::failed k identity id]}})
        result))))

(rf/reg-event-db ::received
  (fn [db [_ k identity id response]]
    (limit-form/received db (setting k) identity id response "The show refused the limit.")))

(rf/reg-event-db ::uncertain
  (fn [db [_ k identity id]]
    (limit-form/uncertain db (setting k) identity id)))

(rf/reg-event-db ::failed
  (fn [db [_ k identity id message]]
    (limit-form/failed db (setting k) identity id message)))

(defn- row [db identity limits {k :key :keys [label help]}]
  (let [s (setting k)
        configured (get-in limits [:next-limits k])
        {:keys [baseline text pending error]} (limit-form/draft db s)
        dirty? (some? text)
        busy? (limit-form/busy? pending)
        conflict? (and dirty? (not busy?) (not= baseline configured) (not= (limit-form/parse-limit text) configured))
        error (if conflict? limit-form/conflict error)
        locked? (or busy? (not (limit-form/editable? db s)))
        id (str "agent-event-limit-" (name k))]
    [:form.agent-event-limit {:aria-label label :aria-busy (boolean busy?) :no-validate true
                              :on-submit (fn [e] (.preventDefault e) (rf/dispatch [::save k identity]))}
     [:div.agent-retarget-row
      [:label {:for id} label]
      [:input {:id id :type "number" :min 0 :step 1 :input-mode "numeric" :required true
               :aria-describedby (str id "-help" (when error (str " " id "-error")))
               :aria-invalid (boolean error)
               :value (if dirty? text (str configured)) :disabled locked?
               :on-change #(rf/dispatch-sync [::edit k identity configured (.. % -target -value)])}]
      [:button.agent-goal-button {:data-icon "save" :type "submit"
                                  :disabled (or locked? conflict? (not dirty?) (= (limit-form/parse-limit text) configured))}
       "Save"]
      (when dirty?
        [:button.agent-goal-button {:data-icon "check" :type "button" :disabled (boolean busy?) :on-click #(rf/dispatch [::reset k identity])}
         "Use configured"])]
     [:p.small.muted {:id (str id "-help")}
      help
      (when (and (some? (get-in limits [:limits k])) (not= (get-in limits [:limits k]) configured))
        (str " This bar still uses " (get-in limits [:limits k]) "."))
      (cond busy? " Saving…" (:uncertain? pending) " Save could not be confirmed.")]
     (when error [:p.small {:id (str id "-error") :role "alert"} error])]))

(defn view [db]
  (when-let [limits (get-in db limits-path)]
    (let [identity (limit-form/owner db)]
      [:details.agent-event-limit-settings
       [:summary (str "Agent schedule limits · this bar " (:events-this-bar limits 0) " of "
                      (get-in limits [:limits :events-per-bar]) " events")]
       (when (seq (:events-by-source limits))
         [:ul.small {:aria-label "Agent events this bar by source"}
          (for [{:keys [source count other-sources]} (:events-by-source limits)]
            ^{:key (pr-str source)}
            [:li [:span (if other-sources "Other agents" (or (:session-id source) "Unnamed agent"))] " " [:strong count]])])
       (when-not (limit-form/editable? db (setting :events-per-bar))
         [:p.small {:role "status"} "Reconnecting…"])
       (for [r rows] ^{:key (:key r)} [row db identity limits r])])))
