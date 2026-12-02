(ns tolglow.studio.cue-staging
  "Staged cue launches (#477). Reads the shared :staged-cues projection and
  sends the same :cue-stage/* owner commands as the REPL. Each committed
  slider change is one step in the shared operator history; this panel's
  Undo and Redo travel that history only across the stage's own steps.
  Colour, choice and other parameters use the shared parameter controls and
  are set without a history step, as on a running cue.
  See docs/repl-studio-parity.md#stage-a-cue-before-launching-it."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.events :as events]
            [tolglow.studio.parameter-widgets :as widgets]))

(def ^:private ui-path [:ui :cue-staging])

(def ^:private flush-ms 80)

(defn- wire-keyword [value] (some-> value events/wire-id keyword))

(defn stages
  "Staged cues in opening order, with :status as a keyword."
  [db]
  (mapv #(update % :status wire-keyword) (get-in db [:show :staged-cues])))

(defn selected-grid
  "The launch grid the cue grid uses, or nil when launches are immediate."
  [db]
  (some (fn [[choice _ grid]] (when (= choice (get-in db [:ui :launch-grid])) grid)) events/launch-grids))

(defn- grid-label [db]
  (some (fn [[choice title]] (when (= choice (get-in db [:ui :launch-grid])) title)) events/launch-grids))

(defn history-commands
  "Undo and Redo requests limited to one stage's steps in the shared history.
  Undo applies when the current step is the stage's; Redo picks the newest
  child of the current step that belongs to the stage."
  [{history-identity :identity :keys [current-id position nodes]} stage-id]
  (let [by-id (into {} (map (juxt :id identity)) nodes)
        current (get by-id current-id)
        own? #(and (= stage-id (:stage-id %)) (nil? (:unavailable-reason %)))
        redo (last (sort-by :id (filter #(and (= current-id (:parent-id %)) (own? %)) nodes)))
        request (fn [target-id]
                  (when (and history-identity (some? position) (some? target-id))
                    {:identity history-identity :expected-cursor current-id :expected-history-position position
                     :target-id target-id}))]
    {:history/undo (when (and current (own? current)) (request (:parent-id current)))
     :history/redo (when redo (request (:id redo)))}))

(defn numeric-schema
  "[low high step] for a bounded numeric parameter, else nil."
  [schema]
  (let [[low high] (:bounds schema)
        type (wire-keyword (:type schema))]
    (when (and (#{:number :integer} type) (number? low) (number? high) (< low high))
      [low high (if (= :integer type) 1 (/ (- high low) 200))])))

(defn- owner [db]
  (select-keys (:show db) [:runtime-id :show-id :epoch]))

(defn- scoped-db [db]
  (let [current (owner db)]
    (if (= current (get-in db (conj ui-path :owner)))
      db
      (assoc-in db ui-path {:owner current}))))

(defn- stage-by-id [db stage-id]
  (some #(when (= stage-id (:stage-id %)) %) (get-in db [:show :staged-cues])))

(defn- available? [db stage-id]
  (and (get-in db [:connection :connected?])
       (= :staged (wire-keyword (:status (stage-by-id db stage-id))))))

(defn shown-value
  "A local draft until the show's revision reaches the one that acknowledged
  it; then the committed value."
  [db stage-id param committed]
  (let [{:keys [value revision] :as draft}
        (get-in (scoped-db db) (into ui-path [:drafts [stage-id (events/wire-id param)]]))]
    (if (and draft (or (nil? revision) (< (get-in db [:show :revision] 0) revision)))
      value
      committed)))

(rf/reg-event-db ::failed
  (fn [db [_ request-owner message]]
    (if (= request-owner (owner db))
      (assoc-in (scoped-db db) (conj ui-path :error) (str message))
      db)))

(defn- send [db op fields on-success]
  (let [[effect request] (events/command db op fields on-success)]
    [effect (assoc request :on-failure [::failed (owner db)])]))

(rf/reg-event-fx ::open [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ cue-id]]
    (when (get-in db [:connection :connected?])
      {:db (-> db scoped-db (update-in ui-path dissoc :error) (update :ui dissoc :action-cell :macro-picker))
       :fx [(send db "cue-stage/open" {:cue-id cue-id :stage-id unique :command-id unique} nil)]})))

(defn- stage-keys [db field stage-id]
  (filterv #(= stage-id (first %)) (keys (get-in db (conj ui-path field)))))

(defn- launch-path [stage-id] (into ui-path [:launches stage-id]))

(defn- discard-stage-edits [db stage-id]
  (reduce (fn [db field]
            (update-in db (conj ui-path field)
                       #(apply dissoc % (stage-keys db field stage-id))))
          db [:drafts :queued :in-flight]))

(defn- launch-when-ready [db stage-id]
  (let [{:keys [command-id grid sent?]} (get-in db (launch-path stage-id))]
    (if (and command-id (not sent?)
             (empty? (stage-keys db :queued stage-id))
             (empty? (stage-keys db :in-flight stage-id)))
      (if (available? db stage-id)
        (let [[effect request]
              (send db "cue-stage/launch" (cond-> {:stage-id stage-id :command-id command-id}
                                           grid (assoc :grid grid))
                    [::launch-result stage-id command-id true])]
          {:db (assoc-in db (conj (launch-path stage-id) :sent?) true)
           :fx [[effect (assoc request :on-failure [::launch-result stage-id command-id false])]]})
        {:db (-> db
                 (update-in (conj ui-path :launches) dissoc stage-id)
                 (assoc-in (conj ui-path :error) "The staged cue is no longer ready to launch."))})
      {:db db})))

(defn- queue-edit [db key value shared?]
  (let [queue (get-in db (into ui-path [:queued key]) [])
        edit {:value value :shared? shared?}
        queue (if (and shared? (:shared? (peek queue))) (conj (pop queue) edit) (conj queue edit))]
    (-> db
        (update-in ui-path dissoc :error)
        (assoc-in (into ui-path [:drafts key]) {:value value})
        (assoc-in (into ui-path [:queued key]) queue))))

(defn- send-edit [db unique [stage-id param :as key]]
  (let [queue (get-in db (into ui-path [:queued key]))
        {:keys [value]} (first queue)]
    (if (and (seq queue) (nil? (get-in db (into ui-path [:in-flight key]))))
      (if (available? db stage-id)
        (let [[effect request] (send db "cue-stage/edit"
                                     {:stage-id stage-id :param param :value value :command-id unique}
                                     [::edit-result key unique true])]
          {:db (-> (if (next queue)
                     (assoc-in db (into ui-path [:queued key]) (subvec queue 1))
                     (update-in db (conj ui-path :queued) dissoc key))
                   (assoc-in (into ui-path [:in-flight key]) unique))
           :fx [[effect (assoc request :on-failure [::edit-result key unique false])]]})
        {:db (-> db
                 (discard-stage-edits stage-id)
                 (update-in (conj ui-path :launches) dissoc stage-id)
                 (assoc-in (conj ui-path :error) "The staged cue is no longer available for editing."))})
      {:db db})))

(rf/reg-event-fx ::edit-result
  (fn [{:keys [db]} [_ [stage-id :as key] command-id success? response]]
    (let [db (scoped-db db)]
      (when (= command-id (get-in db (into ui-path [:in-flight key])))
        (let [pending? (seq (get-in db (into ui-path [:queued key])))
              accepted? (and success? (= :accepted (wire-keyword (:status response))) (some? (:revision response)))
              db (update-in db (conj ui-path :in-flight) dissoc key)
              db (if accepted?
                   (cond-> db (not pending?) (assoc-in (into ui-path [:drafts key :revision]) (:revision response)))
                   (cond-> (-> db
                               (update-in (conj ui-path :launches) dissoc stage-id)
                               (assoc-in (conj ui-path :error) (if success?
                                                               "The show did not acknowledge the staged edit."
                                                               (str response))))
                     (not pending?) (update-in (conj ui-path :drafts) dissoc key)))]
          (if pending?
            {:db db :dispatch (into [::flush] key)}
            (launch-when-ready db stage-id)))))))

(defn- accepting-edits? [db stage-id]
  (and (available? db stage-id) (nil? (get-in db (launch-path stage-id)))))

(rf/reg-event-fx ::edit [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ stage-id param value]]
    (let [db (scoped-db db)
          key [stage-id (events/wire-id param)]]
      (when (accepting-edits? db stage-id)
        (send-edit (queue-edit db key value false) unique key)))))

;; Shared-control changes coalesce for one flush interval. Slider releases
;; are separate edits. Requests to the same parameter run in owner order.
(defn- defer-edit [db stage-id param value]
  (let [key [stage-id (events/wire-id param)]
        outstanding? (or (get-in db (into ui-path [:queued key]))
                         (get-in db (into ui-path [:in-flight key])))]
    (cond-> {:db (queue-edit db key value true)}
      (not outstanding?) (assoc :dispatch-later [{:ms flush-ms :dispatch [::flush stage-id param]}]))))

(rf/reg-event-fx ::set
  (fn [{:keys [db]} [_ stage-id param value]]
    (let [db (scoped-db db)]
      (when (accepting-edits? db stage-id)
        (defer-edit db stage-id param value)))))

(rf/reg-event-fx ::set-component
  (fn [{:keys [db]} [_ stage-id param component value]]
    (let [db (scoped-db db)
          params (:params (stage-by-id db stage-id))
          key (events/wire-id param)
          current (shown-value db stage-id param (get params param (get params (keyword key))))]
      (when (and (accepting-edits? db stage-id) (vector? current) (contains? current component))
        (defer-edit db stage-id param (assoc current component value))))))

(rf/reg-event-fx ::flush [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ stage-id param]]
    (send-edit (scoped-db db) unique [stage-id (events/wire-id param)])))

(rf/reg-event-fx ::launch [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ stage-id grid]]
    (let [db (scoped-db db)]
      (when (accepting-edits? db stage-id)
        (let [db (-> db
                     (update-in ui-path dissoc :error)
                     (assoc-in (launch-path stage-id) {:command-id unique :grid grid}))
              queued (stage-keys db :queued stage-id)]
          (if (seq queued)
            {:db db :dispatch-n (mapv #(into [::flush] %) queued)}
            (launch-when-ready db stage-id)))))))

(rf/reg-event-db ::launch-result
  (fn [db [_ stage-id command-id success? response]]
    (let [db (scoped-db db)]
      (if (= command-id (get-in db (conj (launch-path stage-id) :command-id)))
        (cond-> (update-in db (conj ui-path :launches) dissoc stage-id)
          (not success?) (assoc-in (conj ui-path :error) (str response)))
        db))))

(rf/reg-event-fx ::cancel [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ stage-id]]
    (let [db (scoped-db db)]
      (when (and (get-in db [:connection :connected?]) (not (get-in db (conj (launch-path stage-id) :sent?))))
        {:db (-> db
                 (update-in ui-path dissoc :error)
                 (discard-stage-edits stage-id)
                 (update-in (conj ui-path :launches) dissoc stage-id))
         :fx [(send db "cue-stage/cancel" {:stage-id stage-id :command-id unique} nil)]}))))

(rf/reg-event-fx ::history [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ op stage-id]]
    (let [projection (get-in db [:server-projection :view :operator-history])
          {[runtime-id _ epoch] :identity :keys [expected-cursor expected-history-position target-id] :as request}
          (get (history-commands projection stage-id) op)]
      (when (and request (nil? (get-in (scoped-db db) (launch-path stage-id))))
        (let [fields (cond-> {:expected-epoch epoch :expected-cursor expected-cursor :command-id unique
                              :expected-history-position expected-history-position}
                       (= :history/redo op) (assoc :node-id target-id))
              [effect payload] (events/command db op fields nil epoch false runtime-id)]
          {:db (update-in db ui-path dissoc :error)
           :fx [[effect (assoc payload :on-failure [::failed (owner db)])]]})))))

(defn- slider [stage-id param schema value]
  (r/with-let [local (r/atom nil)]
    (let [[low high step] (numeric-schema schema)
          shown (if (some? @local) @local value)
          label (or (:name schema) (events/wire-id param))
          commit! (fn []
                    (when-let [next @local]
                      (reset! local nil)
                      (when (not= next value) (rf/dispatch [::edit stage-id param next]))))]
      [:label.cue-stage-param
       [:span.cue-stage-param-name label]
       [:input {:type "range" :min low :max high :step step :value shown
                :aria-label (str label " for the staged cue")
                :on-change #(reset! local (js/parseFloat (.. % -target -value)))
                :on-pointer-up commit! :on-key-up commit! :on-blur commit!}]
       [:output (if (number? shown) (.toFixed shown (if (= 1 step) 0 2)) (str shown))]])))

(defn- shared-control
  "A colour, choice or unbounded parameter through the shared parameter
  control, with handlers that set the staged value."
  [parameter-control stage-id param schema params]
  (let [value (get params param)]
    [parameter-control {:id (str "staged-" stage-id) :params params} param schema
     {:change #(rf/dispatch [::set stage-id param %])
      :component #(rf/dispatch [::set-component stage-id param %1 %2])
      :key-change #(when-let [next (and (number? value) (widgets/keyboard-value schema value %))]
                     (rf/dispatch [::set stage-id param next]))}]))

(defn- status-line [{:keys [status effect-label due-beat stale]}]
  (cond
    (= :stale status) (str "Stale · " (:message stale))
    (= :scheduled status) (str "Launches at beat " due-beat)
    :else (str "Staged · " (events/wire-id effect-label))))

(defn notes
  "Status lines for a card: a revision since the last edit or launch, with
  each adjusted value as old → new, and the last launch outcome."
  [{:keys [revised last-launch schema]}]
  (remove nil?
          [(when (seq (:adjusted revised))
             (str "The effect was revised: "
                  (str/join ", " (for [[param [old new]] (sort-by (comp events/wire-id key) (:adjusted revised))
                                       :let [param-schema (or (get schema param) (get schema (keyword (events/wire-id param))))]]
                                   (str (events/wire-id param) " " (widgets/value-label param-schema old)
                                        " → " (widgets/value-label param-schema new))))
                  ". Check it before launching."))
           (when last-launch
             (str "The last launch " (events/wire-id (:status last-launch))
                  (when-let [reason (:reason last-launch)] (str ": " (str/replace (events/wire-id reason) "-" " ")))
                  (when-let [code (:code last-launch)] (str " (" (events/wire-id code) ")"))
                  "."))]))

(defn- stage-card [db {:keys [stage-id cue-label status params schema swatch] :as stage} projection parameter-control]
  (let [connected? (get-in db [:connection :connected?])
        launch (get-in db (launch-path stage-id))
        editing? (and (= :staged status) (nil? launch))
        {:history/keys [undo redo]} (history-commands projection stage-id)
        grid (selected-grid db)
        title (events/wire-id cue-label)
        shown (into {} (map (fn [[param value]] [param (shown-value db stage-id param value)])) params)]
    [:li.cue-stage {:data-status (name status) :data-stage-id stage-id
                    :style (when swatch {"--cue-color" swatch})
                    :aria-label (str "Staged " title)}
     [:div.cue-stage-head
      [:strong title]
      [:span.cue-stage-state (if launch
                               (if (:sent? launch) "Launching…" "Applying edits…")
                               (status-line stage))]]
     (for [note (notes stage)] ^{:key note} [:p.cue-stage-note {:role "status"} note])
     [:div.cue-stage-params
      (for [[param schema] (sort-by (comp events/wire-id key) schema)
            :let [key (events/wire-id param)
                  value (get shown param (get shown (keyword key)))]]
        ^{:key key}
        (cond
          (and editing? (numeric-schema schema)) [slider stage-id param schema value]
          (and editing? parameter-control) [shared-control parameter-control stage-id param schema shown]
          :else [:div.cue-stage-param [:span.cue-stage-param-name (or (:name schema) key)]
                 [:output (widgets/value-label schema value)]]))]
     [:div.cue-stage-actions
      [:button.text-button {:type "button" :disabled (or (not connected?) (some? launch) (nil? undo))
                            :on-click #(rf/dispatch [::history :history/undo stage-id])} "Undo"]
      [:button.text-button {:type "button" :disabled (or (not connected?) (some? launch) (nil? redo))
                            :on-click #(rf/dispatch [::history :history/redo stage-id])} "Redo"]
      [:button.button {:type "button" :disabled (or (not connected?) (not editing?))
                       :on-click #(rf/dispatch [::launch stage-id nil])} "Launch now"]
      (when grid
        [:button.button.primary {:type "button" :disabled (or (not connected?) (not editing?))
                                 :on-click #(rf/dispatch [::launch stage-id grid])}
         (str "Launch on " (str/lower-case (grid-label db)))])
      [:button.text-button {:type "button" :disabled (or (not connected?) (:sent? launch))
                            :on-click #(rf/dispatch [::cancel stage-id])} "Cancel"]]]))

(defn panel
  "Staged cues waiting to launch, beside the cue grid. `parameter-control`
  is the shared parameter control for colour, choice and other values."
  [db & [parameter-control]]
  (let [db (scoped-db db)
        items (stages db)
        projection (get-in db [:server-projection :view :operator-history])
        error (get-in db (conj ui-path :error))]
    (when (or (seq items) error)
      [:section.cue-staging-panel.panel {:aria-label "Staged cues"}
       [:div.panel-top [:strong "Staged cues"]
        [:span.small.muted "Adjust, then launch with these values · edits join operator history"]]
       [:ol.cue-stages
        (for [stage items] ^{:key (:stage-id stage)} [stage-card db stage projection parameter-control])]
       (when error [:p.cue-stage-error {:role "alert"} error])])))

(defn stage-button
  "The cue actions entry that stages a cue instead of launching it."
  [db cue-id]
  [:button.button {:type "button" :data-cue-action "stage"
                   :disabled (or (nil? cue-id) (not (get-in db [:connection :connected?])))
                   :on-click #(rf/dispatch [::open cue-id])}
   "Stage and adjust"])
