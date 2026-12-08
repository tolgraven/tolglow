(ns tolglow.studio.agent-launch-budget
  "Operator setting for scheduled agent launches per beat."
  (:require [re-frame.core :as rf]
            [tolglow.studio.agent-limit-form :as limit-form]))

(def ^:private setting {:form-key ::form :limit-path (conj limit-form/view-path :agent-launches-per-beat)})

(def paths (limit-form/paths setting))

(defn- draft-limit [{:keys [text unlimited?]}]
  (if unlimited? :unlimited (limit-form/parse-limit text)))

(defn settle [db] (limit-form/settle db setting))

(rf/reg-event-db ::edit
  (fn [db [_ identity baseline draft]]
    (limit-form/edit db setting identity baseline draft)))

(rf/reg-event-db ::reset
  (fn [db [_ identity]]
    (limit-form/reset-draft db setting identity)))

(rf/reg-event-fx ::save
  (fn [{:keys [db]} [_ identity]]
    (let [{:keys [baseline] :as edit} (limit-form/draft db setting)
          value (draft-limit edit)
          {:keys [id] :as result} (limit-form/begin-save db setting identity value
                                                        "Enter a whole number of launches, zero or higher.")]
      (if id
        (let [receipt [::received identity id]]
          {:db (:db result)
           :studio/http {:path "/api/agent/launch-budget" :typed? true :raw-response? true :timeout-ms 7000
                         :body {:launches-per-beat value :expected-launches-per-beat baseline
                                :runtime-id (:runtime-id identity) :expected-epoch (:epoch identity)
                                :source {:session-id (:session db)}}
                         :on-success receipt :on-rejection receipt
                         :on-uncertain [::uncertain identity id] :on-failure [::failed identity id]}})
        result))))

(rf/reg-event-db ::received
  (fn [db [_ identity id response]]
    (limit-form/received db setting identity id response "The show refused the launch limit.")))

(rf/reg-event-db ::uncertain
  (fn [db [_ identity id]]
    (limit-form/uncertain db setting identity id)))

(rf/reg-event-db ::failed
  (fn [db [_ identity id message]]
    (limit-form/failed db setting identity id message)))

(defn view [db]
  (when-let [current (limit-form/configured db setting)]
    (let [identity (limit-form/owner db)
          edit (limit-form/draft db setting)
          {:keys [baseline pending error]} edit
          draft (if edit (select-keys edit [:text :unlimited?])
                    {:text (if (= :unlimited current) "" (str current)) :unlimited? (= :unlimited current)})
          busy? (limit-form/busy? pending)
          conflict? (and edit (not busy?) (not= baseline current) (not= (draft-limit edit) current))
          error (if conflict? limit-form/conflict error)
          locked? (or busy? (not (limit-form/editable? db setting)))
          change! (fn [draft] (rf/dispatch-sync [::edit identity current draft]))]
      [:div.agent-launch-budget-settings
       [:form {:aria-label "Scheduled agent launches" :aria-busy (boolean busy?) :no-validate true
               :on-submit (fn [event] (.preventDefault event) (rf/dispatch [::save identity]))}
        [:div.agent-launch-budget-row
         [:label {:for "agent-launch-budget-limit"} "Launches per beat"]
         [:input#agent-launch-budget-limit {:type "number" :min 0 :step 1 :input-mode "numeric"
                                           :aria-describedby (str "agent-launch-budget-help" (when error " agent-launch-budget-error"))
                                           :aria-invalid (boolean error)
                                           :value (:text draft) :disabled (or locked? (:unlimited? draft))
                                           :on-change #(change! (assoc draft :text (.. % -target -value)))}]
         [:label.agent-launch-budget-option
          [:input {:type "checkbox" :checked (boolean (:unlimited? draft)) :disabled locked?
                   :on-change #(change! (assoc draft :unlimited? (.. % -target -checked)))}]
          "Unlimited"]
         [:button.agent-goal-button {:data-icon "save" :type "submit"
                                     :disabled (or locked? conflict? (nil? edit) (= (draft-limit edit) current))}
          "Save limit"]
         (when edit
           [:button.agent-goal-button {:data-icon "check" :type "button" :disabled (boolean busy?)
                                       :on-click #(rf/dispatch [::reset identity])}
            "Use configured limit"])]
        [:p#agent-launch-budget-help.small.muted "Shared by scheduled agent launches. Use 0 to block them."]
        [:p.small {:role "status"}
         (str "Configured: " (if (= :unlimited current) "Unlimited" current)
              (cond busy? " · Saving…"
                    (:uncertain? pending) " · Save could not be confirmed."
                    (not (limit-form/editable? db setting)) " · Reconnecting…"))]
        (when error [:p#agent-launch-budget-error.small {:role "alert"} error])]])))
