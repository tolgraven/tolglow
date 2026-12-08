(ns tolglow.studio.agent-retarget-settings
  "The operator's shared retarget limit and refusal counts for the running show."
  (:require [re-frame.core :as rf]
            [tolglow.studio.agent-limit-form :as limit-form]))

(def ^:private limits-path (conj limit-form/view-path :agent-rate-limits))

(def ^:private setting {:form-key ::form :limit-path (conj limits-path :next-retargets-per-bar)})

(def paths (into [limits-path] (rest (limit-form/paths setting))))

(defn settle
  "Use only the installed show projection to confirm a write or replace its owner."
  [db]
  (limit-form/settle db setting))

(rf/reg-event-db ::edit
  (fn [db [_ identity displayed-limit value]]
    (limit-form/edit db setting identity displayed-limit {:text value})))

(rf/reg-event-db ::reset
  (fn [db [_ identity]]
    (limit-form/reset-draft db setting identity)))

(rf/reg-event-fx ::save
  (fn [{:keys [db]} [_ identity]]
    (let [{:keys [text baseline]} (limit-form/draft db setting)
          value (limit-form/parse-limit text)
          {:keys [id] :as result} (when (some? text)
                                  (limit-form/begin-save db setting identity value
                                                         "Enter a whole number of retargets, zero or higher."))]
      (if id
        (let [receipt [::received identity id]]
          {:db (:db result)
           :studio/http {:path "/api/settings" :typed? true :raw-response? true :timeout-ms 7000
                         :body {:scope :agent-rate-limits :values {:retargets-per-bar value}
                                :expected-retargets-per-bar baseline :runtime-id (:runtime-id identity)
                                :expected-epoch (:epoch identity) :source {:session-id (:session db)}}
                         :on-success receipt :on-rejection receipt
                         :on-uncertain [::uncertain identity id] :on-failure [::failed identity id]}})
        result))))

(rf/reg-event-db ::received
  (fn [db [_ identity id response]]
    (limit-form/received db setting identity id response "The show refused the limit.")))

(rf/reg-event-db ::uncertain
  (fn [db [_ identity id]]
    (limit-form/uncertain db setting identity id)))

(rf/reg-event-db ::failed
  (fn [db [_ identity id message]]
    (limit-form/failed db setting identity id message)))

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
    (let [identity (limit-form/owner db)
          {:keys [baseline text pending error]} (limit-form/draft db setting)
          dirty? (some? text)
          busy? (limit-form/busy? pending)
          conflict? (and dirty? (not busy?) (not= baseline next-retargets-per-bar)
                         (not= (limit-form/parse-limit text) next-retargets-per-bar))
          error (if conflict? limit-form/conflict error)
          locked? (or busy? (not (limit-form/editable? db setting)))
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
         [:button.agent-goal-button {:data-icon "save" :type "submit"
                                     :disabled (or locked? conflict? (not dirty?) (= (limit-form/parse-limit text) next-retargets-per-bar))}
          "Save limit"]
         (when dirty?
           [:button.agent-goal-button {:data-icon "check" :type "button" :disabled (boolean busy?)
                                       :on-click #(rf/dispatch [::reset identity])}
            "Use configured limit"])]
        [:p#agent-retarget-help.small.muted "Per running parameter. Use 0 to block new agent retargets."]
        [:p.small {:role "status"}
         (str "This bar: " current-retargets-per-bar " · Configured: " next-retargets-per-bar
              (when (not= current-retargets-per-bar next-retargets-per-bar) " · New bars use the configured limit.")
              (cond busy? " · Saving…"
                    (:uncertain? pending) " · Save could not be confirmed."
                    (not (limit-form/editable? db setting)) " · Reconnecting…"))]
        (when error [:p#agent-retarget-error.small {:role "alert"} error])]
       [refusals limits]])))
