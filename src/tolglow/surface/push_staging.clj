(ns tolglow.surface.push-staging
  "Stage ownership for the two Push surfaces. Device profiles translate MIDI
  before this wrapper, and the show owner admits every emitted command."
  (:require [afterglow.control.devices.push-view :as push-view]
            [afterglow.control.devices.push-launch :as launch]
            [afterglow.control.pages :as pages]
            [afterglow.control.parameter-edit :as edit]
            [tolglow.cue-staging :as staging]
            [tolglow.operator-history :as history]
            [tolglow.surface.push :as push]))

(defn cue-surface?
  "Whether a new press belongs to the ordinary cue page."
  [state]
  (not (or (:target-picker state) (:pad-overlay state) (:pad-overlay-clearing? state)
           (:pad-overlay-generation state) (get-in state [::push/grid :mode]))))

(defn current-stage
  "The committed stage opened on this device."
  [state model]
  (let [{:keys [stage-id stage-sequence]} (::stage state)
        stage (staging/stage model stage-id)]
    (when (= stage-sequence (:sequence stage)) stage)))

(defn owns-history?
  "Keep an admitted stage, a pending open, or a button press awaiting its lift."
  [state model]
  (or (contains? (::buttons state) :history)
      (some? (current-stage state model))
      (= :cue-stage/open (get-in state [::stage :pending 0 :op]))))

(defn parameter-bank
  "The Push 2 bank of staged parameters shared by input and display."
  [state stage]
  (push-view/parameter-bank {:parameter-banks {(:id stage) (get-in state [::stage :bank] 0)}} stage))

(defn- stage-command [state op]
  (assoc (select-keys (::stage state) [:stage-id :stage-sequence :show-id :epoch]) :op op))

(defn- clear-touches [state]
  ;; A hand still on an encoder keeps its lift and detents to itself.
  (update state ::touches #(update-vals (or % {}) (constantly nil))))

(defn- clear-stage [state]
  (clear-touches (dissoc state ::stage)))

(defn- retire-stage [state model]
  (if (and (::stage state) (nil? (current-stage state model))
           (nil? (get-in state [::stage :pending])))
    (clear-stage state)
    state))

(defn- pad-cue [state model [x y]]
  (let [[left bottom] (:origin state)]
    (pages/cue-id-at model (:page-id state) [(+ left x) (+ bottom y)])))

(defn- press-pad [state model {:keys [key at]} envelope options]
  (let [cue-id (pad-cue state model at)
        cue (get-in model [:registry :cues cue-id])
        local (::stage state)
        stage (current-stage state model)]
    ;; Blackout cues that require a held pad still belong to the base profile.
    (when-not (and cue (launch/requires-hold? options model cue))
      (let [state (update state ::pads (fnil conj #{}) key)]
        (cond
          (and cue-id (nil? local))
          (let [stage-id (:command-id envelope)
                state (assoc state ::stage (merge (select-keys envelope [:show-id :epoch])
                                                 {:stage-id stage-id :pad key}))]
            {:state state :commands [(assoc (stage-command state :cue-stage/open) :cue-id cue-id)]})

          (and (= cue-id (:cue-id stage)) (= :staged (:status stage))
               (not (or (:pad local) (:pending local) (:cancel? local))))
          {:state (update state ::stage #(-> % (assoc :pad key) (dissoc :error)))}

          :else {:state state})))))

(defn- release-pad [state key grid envelope]
  (let [state (update state ::pads disj key)]
    (if (= key (get-in state [::stage :pad]))
      (let [seen (::shown state)
            versions (when (= (:stage-id seen) (get-in state [::stage :stage-id]))
                       (select-keys seen [:expected-cue-version :expected-effect-version]))
            options (cond-> versions grid (assoc :grid grid :raw (select-keys envelope [:time-ms])))]
        {:state (-> state clear-touches
                    (update ::stage #(-> % (dissoc :pad) (assoc :release (or options {})))))})
      {:state state})))

(def stage-operations #{:cue-stage/open :cue-stage/launch :cue-stage/cancel})

(defn pending-ack
  "Keep a slow owner receipt for profile reconciliation. The synchronous
  device acknowledgement is for delivery; domain admission remains pending."
  [receipt completion]
  (with-meta (assoc receipt :status :accepted :admission-status :pending) {::completion completion}))

(defn- apply-ack [state {:keys [op]} receipt]
  (let [{:keys [status code stage-sequence]} receipt
        state (update state ::stage dissoc :pending)
        accepted? (#{:accepted :pending :fired} status)]
    (case op
      :cue-stage/open (if accepted?
                        (assoc-in state [::stage :stage-sequence] stage-sequence)
                        (clear-stage state))
      :cue-stage/launch (if accepted? state (assoc-in state [::stage :error] "Launch refused"))
      :cue-stage/cancel (if accepted?
                          (clear-stage state)
                          (let [retry? (and (pos? (get-in state [::stage :cancel-retries] 0))
                                            (or (nil? code) (#{:dispatch-busy :queue-full} code)))]
                            (cond-> (assoc-in state [::stage :error] "Cancel refused")
                              retry? (-> (assoc-in [::stage :cancel?] true)
                                         (update-in [::stage :cancel-retries] dec))))))))

(defn- stage-actions [state]
  (let [{:keys [stage-sequence pending cancel? release]} (::stage state)]
    (when (some? stage-sequence)
      (cond
        ;; A publication can hold the launch before admission. Delete must
        ;; reach the committed stage even while that launch has no receipt.
        (and cancel? (or (nil? pending) (= :cue-stage/launch (:op (first pending)))))
        {:state (update state ::stage dissoc :cancel? :release :pending)
         :commands [(stage-command state :cue-stage/cancel)]}

        (and release (nil? pending))
        {:state (update state ::stage dissoc :release)
         :commands [(merge (stage-command state :cue-stage/launch) release)]}))))

(defn- observe-stage [state model]
  (let [[command completion] (get-in state [::stage :pending])
        receipt (when (and completion (realized? completion)) @completion)
        revision (:revision receipt)]
    ;; A receipt can arrive after this model snapshot. Keep the pending owner
    ;; until the snapshot can distinguish a new opening from a retired one.
    (if (and (some? revision) (< (:revision model) revision))
      {:state state :refresh-model? true}
      {:state (retire-stage (if receipt (apply-ack state command receipt) state) model)})))

(defn- settle-stage [{:keys [state] :as base}]
  (if-let [result (stage-actions state)]
    (-> base (assoc :state (:state result)) (update :commands (fnil into []) (:commands result)))
    base))

(defn- begin-touch [state stage {:keys [key param step]} envelope]
  (let [schema (get-in stage [:definition :params param])]
    (when (and (= :staged (:status stage)) (#{:number :integer} (:type schema)))
      (let [gesture (merge (stage-command state :gesture/begin)
                           {:control-id key :gesture-id (:command-id envelope) :param param})]
        {:state (assoc-in state [::touches key] {:gesture gesture :step step :sequence 0})
         :commands [gesture]}))))

(defn- touch [state stage {:keys [key down?] :as event} envelope]
  (let [current (get-in state [::touches key])]
    (if down?
      (if (contains? (::touches state) key)
        {:state state}
        (or (begin-touch state stage event envelope)
            ;; Hold the device control while Open is pending. Resolve the
            ;; parameter against the admitted stage on the next detent.
            {:state (assoc-in state [::touches key]
                              (when (= :cue-stage/open (get-in state [::stage :pending 0 :op]))
                                {:awaiting-stage? true}))}))
      {:state (-> state
                  (update ::touches dissoc key)
                  (assoc-in [::tails key] (+ 200 (:time-ms envelope))))
       ;; The owner supplies the last committed sample sequence.
       :commands (when-let [gesture (:gesture current)] [(assoc gesture :op :gesture/end)])})))

(defn- turn [state stage {:keys [key delta fine?] :as event} envelope]
  (let [begin (when (get-in state [::touches key :awaiting-stage?])
                (begin-touch state stage event envelope))
        state (:state begin state)
        result (or begin {:state state})
        {:keys [gesture step sequence pending-value]} (get-in state [::touches key])
        param (:param gesture)
        schema (get-in stage [:definition :params param])
        value (or pending-value (get-in stage [:params param]))]
    (if (and gesture (= :staged (:status stage)) (#{:number :integer} (:type schema)))
      (let [next (edit/edit (cond-> schema step (assoc :step step)) value delta {:fine? fine?})]
        (cond-> result
          (not= value next) (-> (update-in [:state ::touches key :sequence] inc)
                                (update :commands (fnil conj []) (assoc gesture :op :gesture/sample
                                                                       :sequence (inc sequence) :value next)))))
      result)))

(defn- gesture-ack [state {:keys [op control-id gesture-id value]} {:keys [status]}]
  (let [path [::touches control-id]]
    (if (= gesture-id (get-in state (conj path :gesture :gesture-id)))
      (case op
        :gesture/begin (if (= :rejected status) (assoc-in state path nil) state)
        :gesture/sample (if (= :pending status)
                          (assoc-in state (conj path :pending-value) value)
                          (update-in state path dissoc :pending-value))
        state)
      state)))

(defn- travel [model stage-id redo?]
  (let [{:keys [current-id position nodes]} (history/project nil model)
        belongs? #(and (= stage-id (:stage-id %)) (nil? (:unavailable-reason %)))
        node (if redo?
               (last (filter #(and (= current-id (:parent-id %)) (belongs? %)) nodes))
               (some #(when (and (= current-id (:id %)) (belongs? %)) %) nodes))]
    (when node
      (cond-> {:op (if redo? :history/redo :history/undo)
               :expected-cursor current-id :expected-history-position position
               :show-id (:show-id model) :epoch (:epoch model)}
        redo? (assoc :node-id (:id node))))))

(defn- press-action [state kind down? command]
  {:state (update state ::buttons (fnil (if down? conj disj) #{}) kind)
   :commands (when (and down? (not (contains? (::buttons state) kind)) command) [command])})

(defn- event-result [state model {:keys [kind key down? shift? available?] :as event} envelope
                     {:keys [grid] :as options}]
  (let [stage (current-stage state model)
        held? (some? (get-in state [::stage :pad]))
        touched? (contains? (::touches state) key)
        stage-id (:id stage)]
    (case kind
      :pad (cond
             (contains? (::pads state) key)
             (if down? {:state state} (release-pad state key grid envelope))
             (and down? shift? available?) (press-pad state model event envelope options))
      :pressure (when (contains? (::pads state) key) {:state state})
      :touch (when (or touched? (and held? down? available?))
               (touch state stage event envelope))
      :turn (when (or touched? (and held? available?)
                      (and available? (> (get-in state [::tails key] 0) (:time-ms envelope))))
              (turn state stage event envelope))
      :bank (when held?
              {:state (if down?
                        (let [{:keys [index count]} (parameter-bank state stage)]
                          (assoc-in state [::stage :bank] (max 0 (min (dec count) (+ index (:direction event))))))
                        state)})
      :cancel (when (or (::stage state) (contains? (::buttons state) kind))
                (cond-> (press-action state kind down? nil)
                  (and down? (::stage state) (not (contains? (::buttons state) kind)))
                  (update :state #(-> % clear-touches
                                      (update ::stage dissoc :pad :release :error)
                                      (update ::stage assoc :cancel? true :cancel-retries 2)))))
      :history (when (owns-history? state model)
                 (press-action state kind down? (when (and down? stage-id) (travel model stage-id shift?))))
      nil)))

(defn- parameter-view [stage-id definition params param]
  (let [schema (get-in definition [:params param])]
    {:id param :param param :stage-id stage-id :name (or (:name schema) (name param))
     :value (get params param) :schema schema :component 0
     :component-label (first (edit/components schema))}))

(defn- display [view model state {:keys [id cue-id cue-version definition params effect-version status last-launch] :as stage}
                parameter-ids]
  (let [cue (get-in model [:registry :cues cue-id])
        bank (parameter-bank state stage)
        ids (if parameter-ids (take 8 parameter-ids) (:ids bank))
        rows (mapv #(when (contains? (:params definition) %) (parameter-view id definition params %)) ids)
        problem (or (get-in state [::stage :error])
                    (case (:status last-launch)
                      :missed "Launch missed"
                      :rejected "Launch refused"
                      :cancelled "Launch cancelled"
                      nil))
        touched (push-view/touched-parameters
                  (keep (fn [[_ {:keys [gesture]}]]
                          (when gesture (select-keys gesture [:stage-id :param]))) (sort-by key (::touches state))))]
    (-> view
        (dissoc :instance-id :knob :knob-page :vector-encoders :pad-overlay :preset)
        (assoc :display-mode :parameters :stage-id id :stage-status status
               :selected cue-id :definition-version effect-version
               :expected-cue-version cue-version :expected-effect-version effect-version
               :title (str (case status :scheduled "Queued " :stale "Stale " "Staged ")
                           (or (:name cue) (name cue-id)) (when problem (str " · " problem)))
               :cue (select-keys cue [:id :name :color])
               :effect (select-keys definition [:id :name :categories :modifiers :envelope])
               :swatch (or (:swatch cue) (:color cue))
               :parameter-bank (dissoc bank :ids)
               :parameters rows :touched-parameter (first touched) :touched-parameters touched
               :touched-control nil))))

(defn with-staging
  "Add held-pad staging to a translated Push profile. Translate returns
  stage events with cue coordinates and the device's encoder identity."
  [{:keys [input feedback ack reconcile stop reset-model stale-input] :as profile}
   translate {:keys [parameter-ids period-input?] :as options}]
  (assoc profile
         :fence-captured-commands? true
         :unique-command-prefix? true
         :input (fn [state event model envelope]
                  (let [{:keys [state] :as observed} (observe-stage state model)
                        result (if (and (::stage state) period-input? (period-input? event))
                                 {:state (if stale-input (stale-input state event envelope) state)}
                                 (or (when-let [normalized (translate state event model)]
                                       (event-result state model normalized envelope options))
                                     (input state event model envelope)))]
                    (settle-stage (merge observed result))))
         :ack (fn [state command receipt]
                (cond
                  (stage-operations (:op command))
                  {:state (if (::stage state)
                            (if-let [completion (::completion (meta receipt))]
                              (assoc-in state [::stage :pending] [command completion])
                              (apply-ack state command receipt))
                            state)}

                  (and (:stage-id command) (:gesture-id command))
                  {:state (gesture-ack state command receipt)}

                  :else (if ack (ack state command receipt) {:state state})))
         :reconcile (fn [state model]
                      (let [base (or (when reconcile (reconcile state model)) {:state state})]
                        (settle-stage (merge base (observe-stage (:state base state) model)))))
         :feedback (fn [state model envelope]
                     (let [{observed :state} (observe-stage state model)
                           base (or (when feedback (feedback observed model envelope)) {:state observed})
                           local (:state base observed)
                           stage (current-stage local model)
                           base-view (or (:display base) (::base-view local))
                           shown (if (and stage base-view)
                                   (display base-view model local stage parameter-ids) base-view)]
                       (settle-stage
                        (cond-> (assoc (dissoc base :display) :state (assoc local ::base-view base-view ::shown shown))
                          (and shown (not= shown (::shown state))) (assoc :display shown)))))
         :reset-model (fn [state]
                        (apply dissoc (if reset-model (reset-model state) state)
                               [::stage ::pads ::buttons ::touches ::tails ::base-view ::shown]))
         :stop (push/guarded-stop
                stop
                (fn [state result _]
                  (let [{:keys [stage-id pad release cancel? pending]} (::stage state)]
                    (cond-> (update result :state clear-stage)
                      (and stage-id (or pad release cancel? (= :cue-stage/open (:op (first pending)))))
                      (update :commands (fnil conj []) (stage-command state :cue-stage/cancel)))))
                clear-stage)))
