(ns tolglow.studio.agent-retarget-settings
  "The operator's shared retarget limit and refusal counts for the running show."
  (:require [re-frame.core :as rf]
            [tolglow.studio.projection :as projection]))

(def ^:private view-path [:server-projection :view])

(def ^:private limits-path (conj view-path :agent-rate-limits))

(def paths
  [limits-path (conj view-path :runtime-id) (conj view-path :show-id) (conj view-path :epoch)
   [::form] [:connection :connected?] [:awaiting-full?]])

(defn- owner [db] (projection/identity-of (get-in db view-path)))

(defn- form [db]
  (let [edit (::form db)]
    (when (= (:owner edit) (owner db)) edit)))

(defn- configured [db] (get-in db (conj limits-path :next-retargets-per-bar)))

(defn- editable? [db]
  (and (some? (configured db)) (get-in db [:connection :connected?]) (not (:awaiting-full? db))))

(defn- parse-limit [value]
  (when (and (string? value) (re-matches #"[0-9]+" value))
    (let [limit (js/Number value)]
      (when (js/Number.isSafeInteger limit) limit))))

(defn- busy? [pending] (and pending (not (:uncertain? pending))))

(def ^:private invalid-limit "Enter a whole number of retargets, zero or higher.")

(def ^:private conflict "The configured limit changed. Edit your value again or use the configured limit.")

(defn settle
  "Use only the installed show projection to confirm a write or replace its owner."
  [db]
  (let [{:keys [pending] :as edit} (::form db)
        {:keys [value submitted-revision accepted-revision uncertain?]} pending]
    (cond
      (nil? edit) db
      (not= (:owner edit) (owner db)) (dissoc db ::form)
      (nil? pending) db
      :else
      (let [revision (get-in db (conj view-path :revision))]
        (cond
          (and (some? accepted-revision) (<= accepted-revision revision))
          (if (= value (configured db))
            (dissoc db ::form)
            (assoc db ::form (-> edit (dissoc :pending) (assoc :error conflict))))

          (and uncertain? (< submitted-revision revision) (= value (configured db)))
          (dissoc db ::form)

          :else db)))))

(rf/reg-event-db ::edit
  (fn [db [_ identity displayed-limit value]]
    (if (and (= identity (owner db)) (editable? db) (not (busy? (:pending (form db)))))
      (assoc db ::form {:owner identity :baseline displayed-limit :text value})
      db)))

(rf/reg-event-db ::reset
  (fn [db [_ identity]]
    (if (and (= identity (owner db)) (not (busy? (:pending (form db)))))
      (dissoc db ::form)
      db)))

(rf/reg-event-fx ::save
  (fn [{:keys [db]} [_ identity]]
    (let [{:keys [text baseline pending]} (form db)
          current (configured db)
          value (parse-limit text)]
      (when (and (= identity (owner db)) (editable? db) (some? text) (not (busy? pending)))
        (cond
          (= value current) {:db (dissoc db ::form)}
          (not= baseline current) {:db (assoc-in db [::form :error] conflict)}
          (nil? value) {:db (assoc-in db [::form :error] invalid-limit)}
          :else
          (let [id (str (random-uuid))
                receipt [::received identity id]]
            {:db (assoc db ::form {:owner identity :text text :baseline baseline
                                  :pending {:id id :value value :submitted-revision
                                            (get-in db (conj view-path :revision))}})
             :studio/http {:path "/api/settings" :typed? true :raw-response? true :timeout-ms 7000
                           :body {:scope :agent-rate-limits :values {:retargets-per-bar value}
                                  :expected-retargets-per-bar baseline :runtime-id (:runtime-id identity)
                                  :expected-epoch (:epoch identity) :source {:session-id (:session db)}}
                           :on-success receipt :on-rejection receipt
                           :on-uncertain [::uncertain identity id] :on-failure [::failed identity id]}}))))))

(defn- matches? [db identity id]
  (and (= identity (owner db)) (= id (get-in (form db) [:pending :id]))))

(defn- uncertain [db]
  (settle (assoc-in db [::form :pending :uncertain?] true)))

(defn- reject [db message]
  (update db ::form #(-> % (dissoc :pending) (assoc :error message))))

(rf/reg-event-db ::received
  (fn [db [_ identity id {:keys [status revision message]}]]
    (if (matches? db identity id)
      (case status
        :accepted (if (integer? revision)
                    (settle (assoc-in db [::form :pending :accepted-revision] revision))
                    (uncertain db))
        :rejected (reject db (or message "The show refused the limit."))
        (uncertain db))
      db)))

(rf/reg-event-db ::uncertain
  (fn [db [_ identity id]]
    (if (matches? db identity id) (uncertain db) db)))

(rf/reg-event-db ::failed
  (fn [db [_ identity id message]]
    (if (matches? db identity id) (reject db message) db)))

(defn- refusals [{:keys [refusals other-refusals]}]
  (let [total (+ (or other-refusals 0) (reduce + (map :count refusals)))]
    (when (pos? total)
      [:details.agent-retarget-refusals.small
       [:summary (str "Rate-limited retargets · " total)]
       [:p "Since this show session started."]
       [:ul {:aria-label "Rate-limited retargets by source"}
        (for [{:keys [source count]} refusals]
          ^{:key (pr-str source)}
          [:li [:span (or (:session-id source) "Unnamed agent")] [:strong count]])
        (when (pos? (or other-refusals 0))
          [:li [:span "Other sources"] [:strong other-refusals]])]])))

(defn view [db]
  (when-let [{:keys [current-retargets-per-bar next-retargets-per-bar] :as limits} (get-in db limits-path)]
    (let [identity (owner db)
          {:keys [baseline text pending error]} (form db)
          dirty? (some? text)
          busy? (busy? pending)
          conflict? (and dirty? (not busy?) (not= baseline next-retargets-per-bar)
                         (not= (parse-limit text) next-retargets-per-bar))
          error (if conflict? conflict error)
          locked? (or busy? (not (editable? db)))
          submit! (fn [e]
                    (.preventDefault e)
                    (rf/dispatch [::save identity]))]
      [:div.agent-retarget-settings
       [:form {:aria-label "Agent retargets" :aria-busy (boolean busy?) :no-validate true :on-submit submit!}
        [:div.agent-retarget-row
         [:label {:for "agent-retarget-limit"} "Retargets per bar"]
         [:input#agent-retarget-limit {:type "number" :min 0 :step 1 :input-mode "numeric" :required true
                                       :aria-describedby (str "agent-retarget-help" (when error " agent-retarget-error"))
                                       :aria-invalid (boolean error)
                                       :value (if dirty? text (str next-retargets-per-bar)) :disabled locked?
                                       :on-change #(rf/dispatch-sync [::edit identity next-retargets-per-bar (.. % -target -value)])}]
         [:button.agent-goal-button {:type "submit"
                                     :disabled (or locked? conflict? (not dirty?) (= (parse-limit text) next-retargets-per-bar))}
          "Save limit"]
         (when dirty?
           [:button.agent-goal-button {:type "button" :disabled (boolean busy?)
                                       :on-click #(rf/dispatch [::reset identity])}
            "Use configured limit"])]
        [:p#agent-retarget-help.small.muted "Per running parameter. Use 0 to block new agent retargets."]
        [:p.small {:role "status"}
         (str "This bar: " current-retargets-per-bar " · Configured: " next-retargets-per-bar
              (when (not= current-retargets-per-bar next-retargets-per-bar) " · New bars use the configured limit.")
              (cond busy? " · Saving…"
                    (:uncertain? pending) " · Save could not be confirmed."
                    (not (editable? db)) " · Reconnecting…"))]
        (when error [:p#agent-retarget-error.small {:role "alert"} error])]
       [refusals limits]])))
