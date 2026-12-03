(ns tolglow.surface.push-staging
  "Stage ownership for the two Push surfaces. Device profiles translate MIDI
  before this wrapper, and the show owner admits every emitted command."
  (:require [afterglow.control.devices.push-view :as push-view]
            [afterglow.control.pages :as pages]
            [afterglow.control.parameter-edit :as edit]
            [tolglow.cue-staging :as staging]
            [tolglow.operator-history :as history]
            [tolglow.surface.push :as push]))

(defn cue-surface?
  "Whether a new press belongs to the ordinary cue page."
  [state]
  (not (or (:target-picker state) (:pad-overlay state) (:pad-overlay-clearing? state)
           (get-in state [::push/grid :mode]))))

(defn current-stage
  "The committed stage opened on this device."
  [state model]
  (let [{:keys [stage-id stage-sequence]} (::stage state)
        stage (staging/stage model stage-id)]
    (when (= stage-sequence (:sequence stage)) stage)))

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

(defn- pad-cue [state model [x y]]
  (let [[left bottom] (:origin state)]
    (pages/cue-id-at model (:page-id state) [(+ left x) (+ bottom y)])))

(defn- press-pad [state model {:keys [key at]} envelope]
  (let [state (update state ::pads (fnil conj #{}) key)]
    (if-let [cue-id (and (nil? (::stage state)) (pad-cue state model at))]
      (let [stage-id (:command-id envelope)
            state (assoc state ::stage (merge (select-keys envelope [:show-id :epoch])
                                             {:stage-id stage-id :pad key}))]
        {:state state :commands [(assoc (stage-command state :cue-stage/open) :cue-id cue-id)]})
      {:state state})))

(defn- release-pad [state key grid envelope]
  (let [state (update state ::pads disj key)]
    (if (and (= key (get-in state [::stage :pad])) (some? (get-in state [::stage :stage-sequence])))
      {:state (clear-touches (update-in state [::stage] dissoc :pad))
       :commands [(cond-> (stage-command state :cue-stage/launch)
                    grid (assoc :grid grid :raw (select-keys envelope [:time-ms])))]}
      {:state state})))

(defn- touch [state stage {:keys [key param step down?]} envelope]
  (let [current (get-in state [::touches key])
        schema (get-in stage [:definition :params param])]
    (if down?
      (if (contains? (::touches state) key)
        {:state state}
        (let [selection (when (and (= :staged (:status stage)) (#{:number :integer} (:type schema)))
                          (merge (stage-command state :gesture/begin)
                                 {:control-id key :gesture-id (:command-id envelope) :param param}))]
          {:state (assoc-in state [::touches key] (when selection {:gesture selection :step step :sequence 0}))
           :commands (when selection [selection])}))
      {:state (-> state
                  (update ::touches dissoc key)
                  (assoc-in [::tails key] (+ 200 (:time-ms envelope))))
       ;; The owner supplies the last committed sample sequence.
       :commands (when-let [gesture (:gesture current)] [(assoc gesture :op :gesture/end)])})))

(defn- turn [state stage {:keys [key delta fine?]}]
  (let [{:keys [gesture step sequence]} (get-in state [::touches key])
        param (:param gesture)
        schema (get-in stage [:definition :params param])
        value (get-in stage [:params param])]
    (if (and gesture (= :staged (:status stage)) (#{:number :integer} (:type schema)))
      (let [next (edit/edit (cond-> schema step (assoc :step step)) value delta {:fine? fine?})]
        (if (= value next) {:state state}
            {:state (update-in state [::touches key :sequence] inc)
             :commands [(assoc gesture :op :gesture/sample :sequence (inc sequence) :value next)]}))
      {:state state})))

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

(defn- event-result [state model {:keys [kind key down? shift? available?] :as event} envelope grid]
  (let [stage (current-stage state model)
        held? (some? (get-in state [::stage :pad]))
        touched? (contains? (::touches state) key)
        stage-id (:id stage)]
    (case kind
      :pad (cond
             (contains? (::pads state) key)
             (if down? {:state state} (release-pad state key grid envelope))
             (and down? shift? available?) (press-pad state model event envelope))
      :pressure (when (contains? (::pads state) key) {:state state})
      :touch (when (or touched? (and held? down? available?))
               (touch state stage event envelope))
      :turn (when (or touched? (and held? available?)
                      (and available? (> (get-in state [::tails key] 0) (:time-ms envelope))))
              (turn state stage event))
      :bank (when held?
              {:state (if down?
                        (let [{:keys [index count]} (parameter-bank state stage)]
                          (assoc-in state [::stage :bank] (max 0 (min (dec count) (+ index (:direction event))))))
                        state)})
      :cancel (when (or stage-id (contains? (::buttons state) kind))
                (let [result (press-action state kind down? (when stage-id (stage-command state :cue-stage/cancel)))]
                  (cond-> result (seq (:commands result)) (update :state clear-stage))))
      :history (when (or stage-id (contains? (::buttons state) kind))
                 (press-action state kind down? (when (and down? stage-id) (travel model stage-id shift?))))
      nil)))

(defn- parameter-view [stage-id definition params param]
  (let [schema (get-in definition [:params param])]
    {:id param :param param :stage-id stage-id :name (or (:name schema) (name param))
     :value (get params param) :schema schema :component 0
     :component-label (first (edit/components schema))}))

(defn- display [view model state {:keys [id cue-id definition params effect-version status] :as stage} parameter-ids]
  (let [cue (get-in model [:registry :cues cue-id])
        bank (parameter-bank state stage)
        ids (if parameter-ids
              (into [] (comp (filter (:params definition)) (distinct) (take 8)) parameter-ids)
              (:ids bank))
        rows (mapv (partial parameter-view id definition params) ids)
        touched (push-view/touched-parameters
                  (keep (fn [[_ {:keys [gesture]}]]
                          (when gesture (select-keys gesture [:stage-id :param]))) (sort-by key (::touches state))))]
    (-> view
        (dissoc :instance-id :knob :knob-page :vector-encoders :pad-overlay :preset)
        (assoc :display-mode :parameters :stage-id id :stage-status status
               :selected cue-id :definition-version effect-version
               :title (str (if (= :scheduled status) "Queued " "Staged ") (or (:name cue) (name cue-id)))
               :cue (select-keys cue [:id :name :color])
               :effect (select-keys definition [:id :name :categories :modifiers :envelope])
               :swatch (or (:swatch cue) (:color cue))
               :parameter-bank (dissoc bank :ids)
               :parameters rows :touched-parameter (first touched) :touched-parameters touched
               :touched-control nil))))

(defn with-staging
  "Add held-pad staging to a translated Push profile. Translate returns
  stage events with cue coordinates and the device's encoder identity."
  [{:keys [input feedback ack stop reset-model] :as profile} translate {:keys [grid parameter-ids]}]
  (assoc profile
         :fence-captured-commands? true
         :input (fn [state event model envelope]
                  (or (when-let [normalized (translate state event model)]
                        (event-result state model normalized envelope grid))
                      (input state event model envelope)))
         :ack (fn [state command receipt]
                (case (:op command)
                  :cue-stage/open
                  {:state (if (= :accepted (:status receipt))
                            (assoc-in state [::stage :stage-sequence] (:stage-sequence receipt))
                            (clear-stage state))}
                  (:cue-stage/launch :cue-stage/cancel) {:state state}
                  (if ack (ack state command receipt) {:state state})))
         :feedback (fn [state model envelope]
                     (let [base (or (when feedback (feedback state model envelope)) {:state state})
                           local (:state base state)
                           stage (current-stage local model)
                           local (if (and (::stage local) (nil? stage)) (clear-stage local) local)
                           base-view (or (:display base) (::base-view local))
                           shown (if (and stage base-view)
                                   (display base-view model local stage parameter-ids) base-view)]
                       (cond-> (assoc (dissoc base :display) :state (assoc local ::base-view base-view ::shown shown))
                         (and shown (not= shown (::shown state))) (assoc :display shown))))
         :reset-model (fn [state]
                        (apply dissoc (if reset-model (reset-model state) state)
                               [::stage ::pads ::buttons ::touches ::tails ::base-view ::shown]))
         :stop (push/guarded-stop
                stop
                (fn [state result _]
                  (cond-> (update result :state clear-stage)
                    (and (get-in state [::stage :pad]) (get-in state [::stage :stage-sequence]))
                    (update :commands (fnil conj []) (stage-command state :cue-stage/cancel))))
                clear-stage)))
