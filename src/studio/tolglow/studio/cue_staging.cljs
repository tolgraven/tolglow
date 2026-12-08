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

(def ^:private confirmation-ms 30000)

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

(defn- stage-ref [db {:keys [stage-id sequence]}]
  [(owner db) stage-id sequence])

(defn- stage-by-ref [db [request-owner stage-id sequence]]
  (when (= request-owner (owner db))
    (some #(when (and (= stage-id (:stage-id %)) (= sequence (:sequence %))) %)
          (get-in db [:show :staged-cues]))))

(defn- scoped-db [db]
  (let [current (owner db)]
    (if (= current (get-in db (conj ui-path :owner)))
      (let [live (into #{} (map (partial stage-ref db)) (get-in db [:show :staged-cues]))
            error-ref (get-in db (conj ui-path :error-ref))]
        (cond-> (-> db
                    (update-in (conj ui-path :stages) select-keys live)
                    (update-in (conj ui-path :requests)
                               (fn [requests]
                                 (into {} (remove (fn [[_ {:keys [ref]}]] (and ref (not (live ref))))) requests))))
          (and error-ref (not (live error-ref))) (update-in ui-path dissoc :error :error-ref)))
      (assoc-in db ui-path {:owner current}))))

(defn- stage-path [ref & keys] (into (conj ui-path :stages ref) keys))

(defn- connected? [db]
  (and (get-in db [:connection :connected?]) (not (:awaiting-full? db))))

(defn- available? [db ref]
  (and (connected? db) (= :staged (wire-keyword (:status (stage-by-ref db ref))))))

(defn shown-value
  "A local draft until the show's revision reaches the one that acknowledged
  it; then the committed value."
  [db ref param committed]
  (let [{:keys [value revision] :as draft} (get-in db (stage-path ref :drafts (events/wire-id param)))]
    (if (and draft (or (nil? revision) (< (get-in db [:show :revision] 0) revision)))
      value
      committed)))

(defn- clear-error [db] (update-in db ui-path dissoc :error :error-ref))

(defn- report-error [db ref message]
  (update-in db ui-path assoc :error message :error-ref ref))

(rf/reg-event-db ::failed
  (fn [db [_ ref message]]
    (if (stage-by-ref db ref)
      (report-error (scoped-db db) ref (str message))
      db)))

(defn- request-path [command-id] (into ui-path [:requests command-id]))

(defn- forget-request [db command-id]
  (update-in db (conj ui-path :requests) dissoc command-id))

(defn- forget-stage-requests [db ref]
  (update-in db (conj ui-path :requests)
             (fn [requests] (into {} (remove (fn [[_ request]] (= ref (:ref request)))) requests))))

(defn- stage-requests [db ref]
  (filter #(= ref (:ref %)) (vals (get-in db (conj ui-path :requests)))))

(defn- unresolved-edit [db ref]
  (let [edits (filter #(= "cue-stage/edit" (:op %)) (stage-requests db ref))]
    (or (some #(when (= :unconfirmed (:phase %)) %) edits)
        (some #(when (= :waiting (:phase %)) %) edits))))

(defn- opening [db cue-id]
  (some #(when (and (= "cue-stage/open" (:op %)) (= cue-id (:cue-id %))) %)
        (vals (get-in (scoped-db db) (conj ui-path :requests)))))

(defn- send-stage [db ref op {:keys [command-id stage-id cue-id] :as fields} event & [attempt]]
  (let [reply (if attempt (conj event attempt) event)
        receipt (if attempt (conj event nil) event)
        [effect request] (events/command db op fields (conj reply true))]
    {:db (assoc-in db (request-path command-id) {:op op :ref ref :stage-id stage-id :cue-id cue-id
                                               :event receipt :phase :sent :attempt attempt})
     :fx [[effect (assoc request :on-failure (conj reply false)
                         :on-uncertain [::request-uncertain command-id attempt])]]
     :dispatch-later [{:ms confirmation-ms :dispatch [::confirmation-expired command-id attempt]}]}))

(rf/reg-event-db ::request-uncertain
  (fn [db [_ command-id attempt]]
    (let [db (scoped-db db)
          path (request-path command-id)
          request (get-in db path)]
      (if (and (= :sent (:phase request)) (= attempt (:attempt request)))
        (assoc-in db (conj path :phase) :waiting)
        db))))

(rf/reg-event-db ::confirmation-expired
  (fn [db [_ command-id attempt]]
    (let [db (scoped-db db)
          path (request-path command-id)
          {:keys [op ref phase] :as request} (get-in db path)]
      (if (and (#{:sent :waiting} phase) (= attempt (:attempt request)))
        (cond-> (assoc-in db (conj path :phase) :unconfirmed)
          ;; A definitive late edit may still settle, but it must not fire
          ;; the launch the operator was told Studio could not confirm.
          (and (= op "cue-stage/edit") (not (get-in db (stage-path ref :action :sent?))))
          (update-in (stage-path ref) dissoc :action))
        db))))

(defn- waiting-reply? [success? response command-id]
  (and success? (= :pending (wire-keyword (:status response)))
       (not= command-id (:command-id response))))

(defn- failure-message [success? response fallback]
  (if success? (or (:message response) fallback) (str response)))

(rf/reg-event-fx ::open [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ cue-id]]
    (when (and (connected? db) (nil? (opening db cue-id)))
      (send-stage (-> db scoped-db clear-error (update :ui dissoc :action-cell :macro-picker))
                  nil "cue-stage/open" {:cue-id cue-id :stage-id unique :command-id unique} [::open-result unique]))))

(rf/reg-event-fx ::open-result
  (fn [{:keys [db]} [_ command-id success? response]]
    (let [db (scoped-db db)]
      (when (get-in db (request-path command-id))
        (if (waiting-reply? success? response command-id)
          {:dispatch [::request-uncertain command-id]}
          {:db (cond-> (forget-request db command-id)
                 (not (and success? (= :accepted (wire-keyword (:status response)))))
                 (report-error nil (failure-message success? response "The show did not open the staged cue.")))})))))

(rf/reg-event-fx ::stop-waiting-for-open
  (fn [{:keys [db]} [_ command-id]]
    (let [db (scoped-db db)
          {:keys [op phase]} (get-in db (request-path command-id))]
      (when (and (= "cue-stage/open" op) (= :unconfirmed phase))
        {:db (forget-request db command-id)
         :dispatch [:studio/toast "Stopped waiting. A stage can still appear if the show received the request."]}))))

(defn- stage-fields [[_ stage-id sequence] command-id]
  (cond-> {:stage-id stage-id :command-id command-id}
    (some? sequence) (assoc :stage-sequence sequence)))

(defn- launch-versions [{:keys [cue-version effect-version]}]
  (cond-> {}
    (some? cue-version) (assoc :expected-cue-version cue-version)
    (some? effect-version) (assoc :expected-effect-version effect-version)))

(defn- pending-action [db ref stage]
  (let [{:keys [kind command-id revision] :as action} (get-in db (stage-path ref :action))]
    ;; The show can publish a scheduled launch before the HTTP reply.
    (when (and action stage
               (or (= kind :cancel) (nil? revision) (< (get-in db [:show :revision] 0) revision))
               (not (and (= kind :launch)
                         (or (= command-id (:launch-command-id stage))
                             (= command-id (get-in stage [:last-launch :command-id]))))))
      action)))

(defn- launch-when-ready [db ref]
  (let [{:keys [command-id grid sent? versions]} (get-in db (stage-path ref :action))]
    (if (and command-id (not sent?) (connected? db)
             (nil? (get-in db (stage-path ref :discard)))
             (empty? (get-in db (stage-path ref :queued)))
             (empty? (get-in db (stage-path ref :in-flight))))
      (if (available? db ref)
        (let [fields (cond-> (merge (stage-fields ref command-id) versions)
                       grid (assoc :grid grid))]
          (send-stage (assoc-in db (stage-path ref :action :sent?) true)
                      ref "cue-stage/launch" fields [::action-result ref :action command-id] command-id))
        {:db (-> db
                 (update-in (stage-path ref) dissoc :action)
                 (report-error ref "The staged cue is no longer ready to launch."))})
      {:db db})))

(defn- queue-edit [db ref param value shared?]
  (let [path (stage-path ref :queued param)
        queue (get-in db path [])
        edit {:value value :shared? shared?}
        queue (if (and shared? (:shared? (peek queue))) (conj (pop queue) edit) (conj queue edit))]
    (-> db
        clear-error
        (assoc-in (stage-path ref :drafts param) {:value value})
        (assoc-in path queue))))

(defn- send-edit [db unique ref param]
  (let [path (stage-path ref :queued param)
        queue (get-in db path)
        {:keys [value]} (first queue)]
    (cond
      (or (empty? queue) (not (connected? db)) (get-in db (stage-path ref :discard))
          (get-in db (stage-path ref :in-flight param)))
      {:db db}

      (available? db ref)
      (let [db (if (next queue) (assoc-in db path (subvec queue 1))
                   (update-in db (stage-path ref :queued) dissoc param))]
        (send-stage (assoc-in db (stage-path ref :in-flight param) unique)
                    ref "cue-stage/edit" (assoc (stage-fields ref unique) :param param :value value)
                    [::edit-result ref param unique]))

      :else
      {:db (-> db
               (forget-stage-requests ref)
               (update-in (conj ui-path :stages) dissoc ref)
               (report-error ref "The staged cue is no longer available for editing."))})))

(rf/reg-event-fx ::edit-result
  (fn [{:keys [db]} [_ ref param command-id success? response]]
    (let [db (scoped-db db)]
      (when (= command-id (get-in db (stage-path ref :in-flight param)))
        (if (waiting-reply? success? response command-id)
          {:dispatch [::request-uncertain command-id]}
          (let [pending? (seq (get-in db (stage-path ref :queued param)))
                accepted? (and success? (= :accepted (wire-keyword (:status response))) (some? (:revision response)))
                db (-> db (forget-request command-id) (update-in (stage-path ref :in-flight) dissoc param))
                db (if accepted?
                     (cond-> db
                       (and (not pending?) (get-in db (stage-path ref :drafts param)))
                       (assoc-in (stage-path ref :drafts param :revision) (:revision response)))
                     (cond-> (-> db
                                 (update-in (stage-path ref) dissoc :action)
                                 (report-error ref
                                               (failure-message success? response "The show did not acknowledge the staged edit.")))
                       (not pending?) (update-in (stage-path ref :drafts) dissoc param)))]
            (if pending?
              {:db db :dispatch [::flush ref param]}
              (launch-when-ready db ref))))))))

(defn- accepting-edits? [db ref]
  (and (available? db ref)
       (nil? (pending-action db ref (stage-by-ref db ref)))
       (nil? (unresolved-edit db ref))
       (nil? (get-in db (stage-path ref :discard)))))

(rf/reg-event-fx ::edit [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ ref param value]]
    (let [db (scoped-db db)
          param (events/wire-id param)]
      (when (accepting-edits? db ref)
        (send-edit (queue-edit db ref param value false) unique ref param)))))

;; Shared-control changes coalesce for one flush interval. Slider releases
;; are separate edits. Requests to the same parameter run in owner order.
(defn- defer-edit [db ref param value]
  (let [param (events/wire-id param)
        outstanding? (or (get-in db (stage-path ref :queued param))
                         (get-in db (stage-path ref :in-flight param)))]
    (cond-> {:db (queue-edit db ref param value true)}
      (not outstanding?) (assoc :dispatch-later [{:ms flush-ms :dispatch [::flush ref param]}]))))

(rf/reg-event-fx ::set
  (fn [{:keys [db]} [_ ref param value]]
    (let [db (scoped-db db)]
      (when (accepting-edits? db ref)
        (defer-edit db ref param value)))))

(rf/reg-event-fx ::set-component
  (fn [{:keys [db]} [_ ref param component value]]
    (let [db (scoped-db db)
          params (:params (stage-by-ref db ref))
          key (events/wire-id param)
          current (shown-value db ref param (get params param (get params (keyword key))))]
      (when (and (accepting-edits? db ref) (vector? current) (contains? current component))
        (defer-edit db ref param (assoc current component value))))))

(rf/reg-event-fx ::flush [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ ref param]]
    (send-edit (scoped-db db) unique ref param)))

(rf/reg-event-fx ::launch [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ ref grid versions]]
    (let [db (scoped-db db)]
      (when (accepting-edits? db ref)
        (let [db (-> db
                     clear-error
                     (assoc-in (stage-path ref :action) {:kind :launch :command-id unique :grid grid :versions versions}))
              queued (keys (get-in db (stage-path ref :queued)))]
          (if (seq queued)
            {:db db :dispatch-n (mapv #(vector ::flush ref %) queued)}
            (launch-when-ready db ref)))))))

(rf/reg-event-fx ::action-result
  (fn [{:keys [db]} [_ ref slot command-id attempt success? response]]
    (let [db (scoped-db db)
          action (get-in db (stage-path ref slot))
          request (get-in db (request-path command-id))]
      (when (and (= command-id (:command-id action)) request
                 (or (nil? attempt) (= attempt (:attempt request))))
        (if (waiting-reply? success? response command-id)
          {:dispatch [::request-uncertain command-id attempt]}
          (let [db (forget-request db command-id)]
            {:db (if (and success? (#{:accepted :pending :fired} (wire-keyword (:status response))))
                   (assoc-in db (stage-path ref slot :revision) (:revision response))
                   (-> db
                       (update-in (stage-path ref) dissoc slot)
                       (report-error ref
                                     (failure-message success? response "The show did not confirm the stage action."))))}))))))

(defn- recoverable? [db ref action]
  (or (and (= :launch (:kind action))
           (= :unconfirmed (get-in db (conj (request-path (:command-id action)) :phase))))
      (= :unconfirmed (:phase (unresolved-edit db ref)))))

(rf/reg-event-fx ::cancel [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ ref discard?]]
    (let [db (scoped-db db)
          stage (stage-by-ref db ref)
          action (pending-action db ref stage)
          allowed? (if discard?
                     (and (not= :cancel (:kind action)) (recoverable? db ref action))
                     (not (:sent? action)))
          preserve? (or discard? (seq (get-in db (stage-path ref :in-flight))))
          slot (if preserve? :discard :action)]
      (when (and stage (connected? db) allowed? (nil? (get-in db (stage-path ref :discard))))
        (let [cancel {:kind :cancel :command-id unique :sent? true}
              db (clear-error db)
              db (if preserve?
                   (cond-> (-> db
                               (update-in (stage-path ref) dissoc :queued :drafts)
                               (assoc-in (stage-path ref slot) cancel))
                     (not (:sent? action)) (update-in (stage-path ref) dissoc :action))
                   (-> db
                       (forget-stage-requests ref)
                       (assoc-in (stage-path ref) {:action cancel})))]
          (send-stage db ref "cue-stage/cancel" (stage-fields ref unique) [::action-result ref slot unique] unique))))))

(defn- retryable-cancel? [db [_ _ sequence :as ref] {:keys [kind command-id]}]
  (and (= :cancel kind) (some? sequence)
       (= :unconfirmed (get-in db (conj (request-path command-id) :phase)))
       (stage-by-ref db ref)))

(rf/reg-event-fx ::retry-cancel [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ ref command-id]]
    (let [db (scoped-db db)
          slot (if (get-in db (stage-path ref :discard)) :discard :action)
          action (get-in db (stage-path ref slot))]
      (when (and (connected? db) (= command-id (:command-id action)) (retryable-cancel? db ref action))
        ;; Reuse the exact owner command. Only the local transport attempt is
        ;; new, so a late callback from the first HTTP request cannot clear it.
        (send-stage (clear-error db) ref "cue-stage/cancel" (stage-fields ref command-id)
                    [::action-result ref slot command-id] unique)))))

(defn- pushed-receipt [db command-id {:keys [op ref stage-id cue-id]}]
  (let [edits? (= "cue-stage/edit" op)
        show (:show db)
        sequence (nth ref 2 nil)
        rows (get show (if edits? :history-command-outcomes :staged-command-outcomes))]
    (or (some (fn [receipt]
                (when (and (= command-id (:command-id receipt))
                           (= (:epoch show) (:epoch receipt))
                           (or edits?
                               (and (= op (events/wire-id (:op receipt)))
                                    (= stage-id (:stage-id receipt))
                                    (or (nil? sequence) (= sequence (:stage-sequence receipt))))))
                  receipt))
              (some-> rows rseq))
        ;; The exact generated stage can outlive its bounded Open receipt.
        (when (and (= "cue-stage/open" op)
                   (some #(and (= stage-id (:stage-id %)) (= cue-id (:cue-id %))) (:staged-cues show)))
          {:status :accepted}))))

(rf/reg-event-fx ::receipts-pushed
  (fn [{:keys [db]} [_ reconnect?]]
    (let [db (scoped-db db)
          settled (keep (fn [[command-id request]]
                          (when-let [receipt (pushed-receipt db command-id request)]
                            (conj (:event request) true receipt)))
                        (get-in db (conj ui-path :requests)))
          staged (get-in db (conj ui-path :stages))
          resume (when reconnect?
                   (for [[ref {:keys [action queued]}] staged
                         :when (or (seq queued) (and action (not (:sent? action))))]
                     [::resume ref]))]
      (cond-> {:db db}
        (or (seq settled) (seq resume)) (assoc :dispatch-n (into (vec settled) resume))))))

(rf/reg-event-fx ::resume
  (fn [{:keys [db]} [_ ref]]
    (let [db (scoped-db db)
          queued (get-in db (stage-path ref :queued))
          in-flight (get-in db (stage-path ref :in-flight))
          ready (remove #(contains? in-flight %) (keys queued))]
      (if (and (connected? db) (seq ready))
        {:db db :dispatch-n (mapv #(vector ::flush ref %) ready)}
        (launch-when-ready db ref)))))

(rf/reg-event-fx ::check-status
  (fn [{:keys [db]} _]
    (when (and (connected? db) (:stream-id db))
      {:db (assoc db :awaiting-full? true)
       :studio/stream-reply [(:stream-id db) {:op :resync}]})))

(rf/reg-event-fx ::history [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ op [_ stage-id :as ref]]]
    (let [db (scoped-db db)
          stage (stage-by-ref db ref)
          projection (get-in db [:server-projection :view :operator-history])
          {[runtime-id _ epoch] :identity :keys [expected-cursor expected-history-position target-id] :as request}
          (get (history-commands projection stage-id) op)]
      (when (and request stage (connected? db) (nil? (pending-action db ref stage))
                 (nil? (unresolved-edit db ref)) (nil? (get-in db (stage-path ref :discard))))
        (let [fields (cond-> {:expected-epoch epoch :expected-cursor expected-cursor :command-id unique
                              :expected-history-position expected-history-position}
                       (= :history/redo op) (assoc :node-id target-id))
              [effect payload] (events/command db op fields nil epoch false runtime-id)]
          {:db (clear-error db)
           :fx [[effect (assoc payload :on-failure [::failed ref])]]})))))

(defn- slider [ref param schema value]
  (r/with-let [local (r/atom nil)]
    (let [[low high step] (numeric-schema schema)
          shown (if (some? @local) @local value)
          label (or (:name schema) (events/wire-id param))
          commit! (fn []
                    (when-let [next @local]
                      (reset! local nil)
                      (when (not= next value) (rf/dispatch [::edit ref param next]))))]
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
  [parameter-control [_ stage-id :as ref] param schema params]
  (let [value (get params param)]
    [parameter-control {:id (str "staged-" stage-id) :params params} param schema
     {:change #(rf/dispatch [::set ref param %])
      :component #(rf/dispatch [::set-component ref param %1 %2])
      :key-change #(when-let [next (and (number? value) (widgets/keyboard-value schema value %))]
                     (rf/dispatch [::set ref param next]))}]))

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

(defn- request-status-line [request]
  (let [operation (case (:op request)
                    "cue-stage/edit" "edit"
                    "cue-stage/launch" "launch"
                    "cue-stage/cancel" "cancellation"
                    "cue-stage/open" "stage opening"
                    nil)]
    (case (:phase request)
      :waiting (str "Waiting for the show to confirm the " operation "…")
      :unconfirmed (str "Studio could not confirm the " operation ". Check the show before trying again.")
      nil)))

(defn- stage-card [db {:keys [stage-id cue-label status params schema swatch] :as stage} projection parameter-control]
  (let [connected? (connected? db)
        ref (stage-ref db stage)
        discard (get-in db (stage-path ref :discard))
        action (or discard (pending-action db ref stage))
        unresolved (unresolved-edit db ref)
        request (get-in db (request-path (:command-id action)))
        recover? (and (nil? discard) (not= :cancel (:kind action)) (recoverable? db ref action))
        retry? (retryable-cancel? db ref action)
        versions (launch-versions stage)
        editing? (and connected? (= :staged status) (nil? action) (nil? unresolved))
        {:history/keys [undo redo]} (history-commands projection stage-id)
        grid (selected-grid db)
        title (events/wire-id cue-label)
        shown (into {} (map (fn [[param value]] [param (shown-value db ref param value)])) params)]
    [:li.cue-stage {:data-status (name status) :data-stage-id stage-id
                    :style (when swatch {"--cue-color" swatch})
                    :aria-label (str "Staged " title)}
     [:div.cue-stage-head
      [:strong title]
      [:span.cue-stage-state {:role "status"}
       (or (request-status-line request)
           (request-status-line unresolved)
           (case (:kind action)
             :cancel "Cancelling…"
             :launch (if (:sent? action) "Launching…" "Applying edits…")
             (status-line stage)))]]
     (for [note (notes stage)] ^{:key note} [:p.cue-stage-note {:role "status"} note])
     [:div.cue-stage-params
      (for [[param schema] (sort-by (comp events/wire-id key) schema)
            :let [key (events/wire-id param)
                  value (get shown param (get shown (keyword key)))]]
        (with-meta
          (cond
            (and editing? (numeric-schema schema)) [slider ref param schema value]
            (and editing? parameter-control) [shared-control parameter-control ref param schema shown]
            :else [:div.cue-stage-param [:span.cue-stage-param-name (or (:name schema) key)]
                   [:output (widgets/value-label schema value)]])
          {:key key}))]
     [:div.cue-stage-actions
      [:button.text-button {:data-icon "undo-2" :type "button" :disabled (or (not connected?) (some? action) (some? unresolved) (nil? undo))
                            :on-click #(rf/dispatch [::history :history/undo ref])} "Undo"]
      [:button.text-button {:data-icon "redo-2" :type "button" :disabled (or (not connected?) (some? action) (some? unresolved) (nil? redo))
                            :on-click #(rf/dispatch [::history :history/redo ref])} "Redo"]
      [:button.button {:data-icon "play" :type "button" :disabled (or (not connected?) (not editing?))
                       :on-click #(rf/dispatch [::launch ref nil versions])} "Launch now"]
      (when grid
        [:button.button.primary {:type "button" :disabled (or (not connected?) (not editing?))
                                 :on-click #(rf/dispatch [::launch ref grid versions])}
         (str "Launch on " (str/lower-case (grid-label db)))])
      [:button.text-button {:type "button"
                            :disabled (or (not connected?) (and (:sent? action) (not (or recover? retry?))))
                            :on-click #(rf/dispatch (if retry? [::retry-cancel ref (:command-id action)]
                                                         [::cancel ref recover?]))}
       (cond retry? "Retry cancellation" recover? "Discard stage" :else "Cancel")]]]))

(defn panel
  "Staged cues waiting to launch, beside the cue grid. `parameter-control`
  is the shared parameter control for colour, choice and other values."
  [db & [parameter-control]]
  (let [db (scoped-db db)
        items (stages db)
        projection (get-in db [:server-projection :view :operator-history])
        error (get-in db (conj ui-path :error))
        requests (vals (get-in db (conj ui-path :requests)))
        openings (filter #(= "cue-stage/open" (:op %)) requests)
        checking? (some #(#{:waiting :unconfirmed} (:phase %)) requests)]
    (when (or (seq items) error (seq openings))
      [:section.cue-staging-panel.panel {:aria-label "Staged cues"}
       [:div.panel-top [:strong "Staged cues"]
        [:span.small.muted "Adjust, then launch with these values · edits join operator history"]]
       [:ol.cue-stages
        (for [stage items]
          ^{:key (pr-str (stage-ref db stage))} [stage-card db stage projection parameter-control])]
       (for [{:keys [stage-id phase] :as request} openings]
         ^{:key stage-id} [:div
                           [:p.cue-stage-note {:role "status"}
                            (or (request-status-line request) "Opening a staged cue…")]
                           (when (= :unconfirmed phase)
                             [:button.text-button {:data-icon "square" :type "button"
                                                   :on-click #(rf/dispatch [::stop-waiting-for-open stage-id])}
                              "Stop waiting for stage opening"])])
       (when checking?
         [:button.text-button {:data-icon "list-checks" :type "button" :disabled (not (connected? db))
                               :on-click #(rf/dispatch [::check-status])}
          "Check show status"])
       (when error [:p.cue-stage-error {:role "alert"} error])])))

(defn stage-button
  "The cue actions entry that stages a cue instead of launching it."
  [db cue-id]
  [:button.button {:data-icon "layers" :type "button" :data-cue-action "stage"
                   :disabled (or (nil? cue-id) (not (get-in db [:connection :connected?])))
                   :on-click #(rf/dispatch [::open cue-id])}
   "Stage and adjust"])
