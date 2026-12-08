(ns tolglow.event-subscribers
  "Pure admission and playback of event-driven and beat-scheduled show actions.
  Subscriber sequences, scheduled agent/controller events and parameter ramps
  share one durable action queue on the show clock. Ramps are sampled from the
  owner's frozen frame transport; no timers or callbacks run here."
  (:require [clojure.string :as str]
            [tolglow.cue-variables :as cue-variables]
            [tolglow.spatial :as spatial]
            [tolglow.studio.actions :as registry-actions]
            [tolglow.spatial.targets :as targets]
            [afterglow.reactive.registry :as reactive]
            [afterglow.time :as time]
            [afterglow.control.model :as control]
            [afterglow.control.params :as params]
            [afterglow.control.quantization :as quantization]
            [afterglow.render.easing :as easing]
            [afterglow.runtime.events :as staging]
            [afterglow.runtime.faults :as faults]
            [tolglow.agent-event-limits :as event-limits]
            [tolglow.agent-launch-budget :as launch-budget]
            [tolglow.agent-retargets :as retargets]
            [tolglow.automation.random :as random]
            [tolglow.automation.suggestion :as suggestion]
            [tolglow.composition :as composition]
            [tolglow.composition.handover :as handover]
            [tolglow.composition.step-schedule :as step-schedule]
            [tolglow.composition.time :as beat-time]
            [tolglow.composition.tween :as tween]
            [tolglow.compiler.capability :as capability]
            [tolglow.compiler.video :as video]
            [tolglow.human-holds :as holds]
            [tolglow.modulation :as modulation]
            [tolglow.operator-owned :as operator-owned]
            [tolglow.registry :as registry]
            [tolglow.lighting-scenes :as lighting-scenes]
            [tolglow.lighting-budget.agent-policy :as budget-policy]
            [tolglow.lighting-levels :as lighting-levels]
            [tolglow.video.shader :as shader]))

(def actions [:lighting/scene :cue/launch :effect/launch :instance/end :instance/kill :instance/opacity
              :param/set :param/ramp :master/set :blackout/set :variable/set :macro/run :macro/stop :callback
              :auto/configure])

(def categories
  "Display category for each action type, shared by Studio, Push, REPL and agents."
  {:lighting/scene :scene :cue/launch :cue :effect/launch :cue :instance/end :instance :instance/kill :instance
   :instance/opacity :instance :param/set :param :param/ramp :ramp :master/set :master :blackout/set :master
   :variable/set :variable :macro/run :macro :macro/stop :macro :callback :callback :auto/configure :auto})

(def operations
  "Owner domain commands: schedule edits, validated show-variable writes and
  macro start/stop. Their receipts use the shared reducer."
  #{:schedule/post :schedule/cancel :schedule/move :schedule/decide :variable/set :macro/run :macro/stop
    :holds/clear :holds/release-session})

(def ^:private timing-keys #{:delay :at :in :grid})

(def selector-limit 1024)

(def host-operations
  "Actions the show owner applies with a handler it passes to advance: an auto
  configure needs the planner, which this namespace cannot depend on."
  #{:auto/configure})

(def ^:private instance-ops #{:instance/end :instance/kill :instance/opacity})

(def ^:private run-limit 256)

(def ^:private scheduled-limit 256)

(def ^:private batch-limit 64)

(def ^:private ramp-limit 256)

(def recent-limit
  "How many outcomes the shared recent list keeps, across every source."
  64)

(def phase-tolerance
  "A same-source clock correction of at most this many beats in either direction
  is continuous: absolute and grid events keep their musical targets, and those
  a forward one crosses fire now instead of being missed."
  1/4)

(def event-types
  {:spatial [:spatial/enter :spatial/exit :spatial/bounce :spatial/invalid-volume]
   :reactive [:reactive/fault :event/handler-failed]
   :atmosphere [:fog/below-target :fog/in-band :fog/above-target :fog/target-changed :fog/demand-started :fog/demand-ended]
   :lighting (into [:lighting/activity] (concat lighting-levels/group-event-types lighting-levels/rig-event-types))
   :audio [:audio/kick :audio/beat :audio/onset :audio/energy :audio/breakdown-start :audio/breakdown-end :audio/section-change]
   :music [:music/section-pattern]
   :show [:show/restored]
   :clock [:clock/beat :clock/bar :clock/phrase]
   :control [:instance/launched :instance/removed :instance/released :instance/system-changed
             :effect/retry-requested :cue/deleted :cue/params-saved :cue/saved-params-cleared
             :transport/changed :master/changed :blackout/changed :param/changed :show/restarted
             :registry/published :page/changed :page/deleted :schedule/posted :schedule/cancelled :schedule/moved]
   :sensor [:sensor/armed :sensor/calibrated :sensor/dropout :sensor/gesture :sensor/input-error
            :sensor/sample-rejected :sensor/threshold]
   :sync [:sync/clock :sync/observation :sync/error :sync/input-overflow :sync/control-unavailable
          :peer/found :peer/lost :live/execution :live/status :surface/clear-feedback :surface/mode]
   :command [:command/accepted :command/rejected]
   :effect [:effect/intent :instance/finished :effect/failed :effect/recovered :effect/reload-failed :effect/reloaded]})

(def ^:private empty-state {:subscribers [] :runs [] :next-run 0 :seed 1 :dropped 0})

(def ^:private state-keys
  #{:subscribers :runs :next-run :seed :dropped :last-error :ramps :recent :holds :line
    :launch-lines :launch-lines-evicted-through :agent-owners})

(defn- state [model] (:event-subscribers model empty-state))

(defn ensure-state
  "The model with a complete scheduler state, for a writer outside this
  namespace that adds to it (performer holds)."
  [model]
  (update model :event-subscribers #(merge empty-state %)))

(defn- id-text
  "Scheduled event IDs are text so JSON, EDN keyword and string forms agree."
  [id]
  (if (keyword? id) (subs (str id) 1) id))

(defn- check [condition message data]
  (when-not condition (throw (ex-info message data))))

(defn- identifier? [id] (or (keyword? id) (and (string? id) (not (str/blank? id)))))

(defn- only-keys? [m allowed] (and (map? m) (every? allowed (keys m))))

(defn- nonnegative-int? [v] (and (integer? v) (not (neg? v))))

(defn- musical [duration]
  (check (and (map? duration) (every? #{:beats :bars :phrases} (keys duration))
              (empty? (time/validate-duration duration))) "Expected a musical duration" {:duration duration})
  duration)

(defn- position [at]
  (check (and (map? at) (seq at) (every? #{:beat :bar :phrase} (keys at))
              (every? #(and (registry/finite-number? %) (not (neg? %))) (vals at)))
         "A musical position needs nonnegative :beat, :bar and/or :phrase coordinates" {:at at})
  at)

(defn- destination-target [{:keys [op target]}]
  (case op
    (:param/set :param/ramp) (or target :param)
    :instance/opacity :opacity
    :master/set :master
    :variable/set :variable
    nil))

(defn instance-target?
  "Whether a canonical action addresses running instances."
  [action]
  (boolean (or (instance-ops (:op action)) (#{:param :opacity} (destination-target action)))))

(defn- curve! [curve]
  (try (easing/sample curve 0.5) curve
       (catch Exception _ (throw (ex-info "Unknown easing curve" {:curve curve})))))

(defn- numeric-value? [v]
  (or (registry/finite-number? v) (and (vector? v) (seq v) (every? registry/finite-number? v))))

(def reserved-variable?
  "Show variables written by the runtime (analysis, sensors, faults, lighting)."
  registry/reserved-variable?)

(defn validate-action [{:keys [op select delay implementation launch value] :as action}]
  (check (and (some #{op} actions)
              (only-keys? action (into timing-keys
                                       (case op
                                         :lighting/scene #{:op :scene :event-path :gate}
                                         :callback #{:op :implementation}
                                         (:cue/launch :effect/launch) #{:op :select :launch}
                                         :instance/opacity #{:op :select :value}
                                         :param/set #{:op :select :target :param :variable :value}
                                         :param/ramp #{:op :select :target :param :variable :to :over :curve}
                                         (:master/set :blackout/set) #{:op :value}
                                         :variable/set #{:op :variable :value}
                                         (:macro/run :macro/stop) #{:op :macro-id}
                                         :auto/configure #{:op :request}
                                         #{:op :select}))))
         "Unknown event action or option" {:op op})
  (check (<= (count (filter #(contains? action %) timing-keys)) 1)
         "Use only one of :delay, :at, :in or :grid" {:op op})
  (when (= op :lighting/scene)
    (lighting-scenes/validate-request (:scene action))
    (when-let [{:keys [path above below] :as gate} (:gate action)]
      (check (and (map? gate) (vector? path) (seq path) (every? keyword? path)
                  (registry/finite-number? above) (registry/finite-number? below) (< below above))
             "A scene gate needs an event path and distinct upper/lower thresholds" {:gate gate}))
    (when-let [path (:event-path action)]
      (check (and (vector? path) (seq path) (every? keyword? path)) "Use a path within the emitted event" {:path path})))
  (when (contains? action :delay) (musical delay))
  (when (contains? action :in) (musical (:in action)))
  (when (contains? action :at) (position (:at action)))
  (when (contains? action :grid)
    (musical (:grid action))
    (check (pos? (val (first (:grid action)))) "A grid needs a positive interval" {}))
  (when (contains? action :select)
    (check (and (only-keys? select #{:ids :categories :page-id :pick})
                (#{:all :first :random} (:pick select :random))
                (or (not (contains? select :page-id)) (identifier? (:page-id select)))
                (every? (fn [[k pred]] (or (not (contains? select k))
                                            (and (vector? (get select k)) (<= (count (get select k)) selector-limit)
                                                 (every? pred (get select k)))))
                        [[:ids identifier?] [:categories keyword?]]))
           "Invalid event candidate selector" {:select select}))
  (when (contains? action :launch)
    (check (and (only-keys? launch #{:mode :duration :params})
                (#{:one-shot :persistent} (:mode launch :persistent))
                (or (not (contains? launch :params)) (and (map? (:params launch)) (registry/data? (:params launch)))))
           "Invalid event launch options" {:launch launch})
    (when (contains? launch :duration)
      (musical (:duration launch))
      (check (pos? (val (first (:duration launch)))) "One-shot duration must be positive" {})))
  (when (#{:instance/opacity :master/set} op)
    (check (and (registry/finite-number? value) (<= 0 value 1)) "Level must be between zero and one" {}))
  (when (= op :blackout/set)
    (check (boolean? value) "Blackout must be true or false" {}))
  (when (#{:macro/run :macro/stop} op)
    (check (identifier? (:macro-id action)) "A macro action needs a macro ID" {}))
  (when (= :auto/configure op)
    (check (and (map? (:request action)) (registry/data? (:request action)) (not-any? timing-keys (keys (:request action))))
           "An auto configure carries its request as portable data, with its timing outside it" {}))
  (when (#{:param/set :param/ramp :variable/set} op)
    (let [target (destination-target action)
          level (if (= op :param/ramp) (:to action) value)]
      (check (#{:param :opacity :master :variable} target)
             "Destination target must be :param, :opacity, :master or :variable" {:target target})
      (check (= (boolean (#{:param :opacity} target)) (contains? action :select))
             "Instance destinations need a selector or :instance-id; global destinations do not" {:target target})
      (check (= (= target :param) (keyword? (:param action)))
             "A parameter destination needs a :param keyword" {:param (:param action)})
      (check (= (= target :variable) (keyword? (:variable action)))
             "A variable destination needs a :variable keyword" {:variable (:variable action)})
      (check (and (some? level) (registry/data? level)) "Destination values must be portable data" {})
      (when (#{:opacity :master} target)
        (check (and (registry/finite-number? level) (<= 0 level 1)) "Level must be between zero and one" {}))))
  (when (= op :param/ramp)
    (let [over (:over action)]
      (check (and (map? over) (= 1 (count over)) (#{:beats :bars :phrases :ms} (ffirst over))
                  (empty? (time/validate-duration over)) (pos? (val (first over))))
             "A ramp needs one positive :over duration in beats, bars, phrases or ms" {:over over})
      (curve! (:curve action :linear))
      (when (= :variable (destination-target action))
        (check (numeric-value? (:to action)) "A variable ramp needs a numeric target" {}))))
  (when (= :variable (destination-target action))
    (check (not (reserved-variable? (:variable action)))
           "That show variable is owned by the runtime; choose your own variable name" {:variable (:variable action)}))
  (when (= op :callback)
    (case (:type implementation)
      :registered (check (and (only-keys? implementation #{:type :id}) (keyword? (:id implementation)))
                         "A registered callback needs a keyword id" {})
      :inline (let [id (:callback-id implementation)]
                (check (and (only-keys? implementation #{:type :callback-id}) (string? id)
                            (= id (some-> (parse-uuid id) str)))
                       "A process-local callback needs a UUID" {}))
      (reactive/validate-definition {:kind :fx :id ::callback :implementation implementation})))
  action)

(defn- textual-keyword [v] (if (string? v) (keyword v) v))

(defn- registry-action
  "Lower {:op :action/run :action id :args} to the scheduled action that registry
  action runs (#1326), keeping its timing. Only actions offered to the
  scheduler whose op is a scheduled-event action qualify, so the lowered
  action passes the same checks (authority, holds, budget) as one written
  directly; :action/run itself is never stored."
  [action]
  (check (only-keys? action (into timing-keys #{:op :action :args})) "An :action/run takes :action, :args and timing" {})
  (let [id (:action action)
        {:keys [error] :as command} (registry-actions/surface-command id (:args action) :scheduler)]
    (check (nil? error) (or error "") {:action id})
    (check (some #{(:op command)} actions) (str id " can't be scheduled") {:action id :op (:op command)})
    (merge (select-keys action timing-keys) command)))

(defn normalize-action
  "Expand agent shorthands to the canonical action vocabulary. :cue-id,
  :effect-id and :instance-id become selectors, a ramp's :start {:in|:at|:grid}
  becomes the action's own timing and textual enum choices become keywords.
  {:op :action/run} names a registry action and becomes the action it runs."
  [action]
  (check (map? action) "An action must be a map" {})
  (let [action (cond-> action (= :action/run (textual-keyword (:op action))) registry-action)
        {:keys [cue-id effect-id instance-id start]} action
        action (update action :op textual-keyword)
        ;; A cue or effect ID on an instance action addresses every running instance of it.
        pick (if (instance-target? (cond-> action (contains? action :target) (update :target textual-keyword)))
               :all :first)]
    (check (or (nil? start) (and (map? start) (= 1 (count start)) (#{:in :at :grid} (ffirst start))))
           "Ramp :start takes one of :in, :at or :grid" {:start start})
    (cond-> (dissoc action :cue-id :effect-id :instance-id :start)
      start (merge start)
      (some? cue-id) (assoc :select {:ids [cue-id] :pick pick})
      (some? effect-id) (assoc :select {:ids [effect-id] :pick pick})
      (some? instance-id) (assoc :select {:ids [instance-id] :pick :all})
      (contains? action :target) (update :target textual-keyword)
      (contains? action :param) (update :param textual-keyword)
      (contains? action :variable) (update :variable textual-keyword)
      (contains? action :curve) (update :curve textual-keyword)
      (contains? action :macro-id) (update :macro-id textual-keyword)
      (get-in action [:select :pick]) (update-in [:select :pick] textual-keyword))))

(defn validate-definition [{:keys [id enabled? match actions] :as registration}]
  (check (and (only-keys? registration #{:id :enabled? :match :actions})
              (keyword? id) (instance? Boolean (get registration :enabled? true))
              (only-keys? (or match {}) #{:type :category :emitter-id :volume-id :fixture-id :pattern})
              (every? keyword? (vals (select-keys match [:type :category])))
              (every? identifier? (vals (select-keys match [:emitter-id :volume-id :fixture-id])))
              (or (not (contains? match :pattern))
                  (and (= :music/section-pattern (:type match))
                       (let [pattern (:pattern match)]
                         (or (identifier? pattern) (integer? pattern) (uuid? pattern)))))
              (vector? actions) (<= 1 (count actions) 32))
         "Invalid event subscriber definition" {:id id})
  ;; Auto changes are scheduled on a line, never repeated by a subscriber: one
  ;; would restart auto behind an operator's Stop on every trigger (#767).
  (check (not-any? #(contains? #{:auto/configure "auto/configure"} (:op %)) actions)
         "An auto configure is scheduled with :at, not run by a subscriber" {:id id})
  (run! validate-action actions)
  registration)

(defn validate-state [s]
  (check (and (map? s) (every? state-keys (keys s))
              (nonnegative-int? (:next-run s)) (integer? (:seed s)) (nonnegative-int? (:dropped s))
              (vector? (:subscribers s)) (<= (count (:subscribers s)) 128)
              (= (count (:subscribers s)) (count (set (map :id (:subscribers s)))))
              (vector? (:runs s)) (<= (count (:runs s)) (+ run-limit scheduled-limit))
              (vector? (:ramps s [])) (<= (count (:ramps s [])) ramp-limit)
              (vector? (:recent s [])) (<= (count (:recent s [])) recent-limit)
              (holds/valid-state? (:holds s {}))
              (map? (:launch-lines s {}))
              (<= (count (:launch-lines s)) (inc (+ run-limit scheduled-limit scheduled-limit)))
              (every? registry/finite-number? (keys (:launch-lines s)))
              (every? nonnegative-int? (vals (:launch-lines s)))
              (or (not (contains? s :launch-lines-evicted-through))
                  (registry/finite-number? (:launch-lines-evicted-through s)))
              (or (nil? (:line s))
                  (and (map? (:line s)) (registry/finite-number? (get-in s [:line :beat])) (map? (get-in s [:line :writers])))))
         "Invalid event subscriber state" {})
  (run! validate-definition (:subscribers s))
  (let [definitions (set (map :id (:subscribers s)))]
    (check (and (map? (:agent-owners s {})) (every? definitions (keys (:agent-owners s)))
                (every? #(and (only-keys? % #{:adapter :session-id}) (holds/agent-source? %)) (vals (:agent-owners s))))
           "Invalid subscriber owner" {})
    (doseq [{:keys [id subscriber event steps index due-beat waiting? scheduled anchor] :as run} (:runs s)]
      (check (and (only-keys? run #{:id :subscriber :event :steps :index :due-beat :waiting? :targets :offset
                                    :scheduled :anchor :yields :owner})
                  (or (nil? (:owner run)) (holds/agent-source? (:owner run)))
                  (contains? #{nil :absolute :relative} anchor)
                  (or (and (nil? subscriber) (map? scheduled) (identifier? (:event-id scheduled)))
                      (and (nil? scheduled) (definitions subscriber)))
                  (or (not (contains? run :targets))
                      (and (vector? (:targets run)) (every? identifier? (:targets run))
                           (nonnegative-int? (:offset run)) (< (:offset run) (count (:targets run)))))
                  (nonnegative-int? id) (<= id (:next-run s))
                  (map? event) (keyword? (:type event)) (vector? steps) (<= 1 (count steps) 32)
                  (nonnegative-int? index) (< index (count steps))
                  (registry/finite-number? due-beat) (or (nil? waiting?) (instance? Boolean waiting?)))
             "Invalid pending event sequence" {:id id})
      (run! validate-action steps))
    (check (= (count (:runs s)) (count (set (map :id (:runs s))))) "Duplicate pending sequence id" {})
    (doseq [ramp (:ramps s [])]
      (check (and (map? ramp) (identifier? (:event-id ramp)) (#{:beats :ms} (:unit ramp))
                  (map? (:destination ramp)) (#{:param :opacity :master :variable} (get-in ramp [:destination :target]))
                  (registry/finite-number? (:start ramp)) (registry/finite-number? (:end ramp))
                  (< (:start ramp) (:end ramp)) (registry/data? (:from ramp)) (registry/data? (:to ramp))
                  (or (nil? (:due-start ramp)) (registry/finite-number? (:due-start ramp)))
                  (or (nil? (:due-start-ms ramp)) (registry/finite-number? (:due-start-ms ramp)))
                  (or (nil? (:started-ms ramp)) (registry/finite-number? (:started-ms ramp))))
             "Invalid active ramp" {:event-id (:event-id ramp)})
      ;; The velocity a ramp took over with (#896) moves every leaf of its endpoints.
      (when (contains? ramp :handover)
        (check (and (handover/finite-tree? (:handover ramp)) (handover/movable? (:from ramp) (:to ramp))
                    (not (contains? ramp :origin))
                    (handover/same-shape? (:handover ramp) (:from ramp))
                    (try (handover/finite-correction? (:from ramp) (:to ramp) (:curve ramp) (:handover ramp))
                         (catch Exception _ false))
                    (or (nil? (:handover-decay ramp))
                        (and (registry/finite-number? (:handover-decay ramp)) (< 0 (:handover-decay ramp)) (<= (:handover-decay ramp) 1))))
               "Invalid ramp handover velocity" {:event-id (:event-id ramp)}))
      (check (or (contains? ramp :handover) (not (contains? ramp :handover-decay)))
             "A handover decay needs a handover velocity" {:event-id (:event-id ramp)})
      ;; A stepped ramp's exact takeover position rounds to its committed start.
      (when (contains? ramp :origin)
        (check (and (registry/finite-number? (:origin ramp)) (number? (:from ramp)) (number? (:to ramp))
                    (== (:from ramp) (Math/round (double (:origin ramp)))))
               "Invalid stepped ramp origin" {:event-id (:event-id ramp)}))
      (curve! (:curve ramp))))
  s)

(declare candidates)

(defn catalog [model]
  {:subscribers (:subscribers (state model))
   :events (->> (concat (for [[category types] event-types type types] {:category category :type type})
                        (keep (fn [{:keys [match]}]
                                (when (:type match) (select-keys match [:type :category]))) (:subscribers (state model))))
                (reduce (fn [m row] (update m (:type row) #(or % row))) {}) vals
                (sort-by (comp str :type)) vec)
   :actions actions
   :candidates {:cues (candidates model {:op :cue/launch}) :effects (candidates model {:op :effect/launch})
                :instances (candidates model {:op :instance/end})}})

(defn- owners
  "Subscriber owners after a configure: an agent's save makes the subscriber
  that agent's (#901), so its runs are admitted as the agent; anyone else's
  save keeps the owner only for an unchanged definition, and a removal drops it."
  [s op id subscriber source]
  (let [owners (:agent-owners s {})
        prior (some #(when (= id (:id %)) %) (:subscribers s))]
    (cond
      (and (= :save op) (holds/agent-source? source)) (assoc owners id (select-keys source [:adapter :session-id]))
      (and (= :save op) (= prior subscriber)) owners
      :else (dissoc owners id))))

(defn configure [model {:keys [op subscriber id expected-subscriber source] :as request}]
  (let [s (state model) id (if (= :save op) (:id (validate-definition subscriber)) id)
        _ (check (and (#{:save :remove} op) (keyword? id)) "Unknown subscriber operation or id" {})
        _ (when (contains? request :expected-subscriber)
            (check (= expected-subscriber (some #(when (= id (:id %)) %) (:subscribers s)))
                   "The subscriber changed since editing began" {:id id}))
        remaining (remove #(= id (:id %)) (:subscribers s))
        definitions (vec (sort-by (comp str :id) (cond-> remaining (= op :save) (conj subscriber))))
        _ (check (<= (count definitions) 128) "Maximum event subscribers reached" {})]
    (-> model (assoc :event-subscribers
                     (let [owners (owners s op id subscriber source)]
                       (cond-> (assoc s :subscribers definitions
                                        :runs (filterv #(not= id (:subscriber %)) (:runs s)))
                         (seq owners) (assoc :agent-owners owners)
                         (empty? owners) (dissoc :agent-owners))))
        (update :revision inc))))

(defn- matches? [{:keys [match] :as definition} {:keys [type category emitter data]}]
  (and (:enabled? definition true)
       (not (and (= :event/handler-failed type) (= (:id definition) (:subscriber-id data))))
       (or (nil? (:type match)) (= type (:type match)))
       (or (nil? (:category match)) (= category (:category match)))
       (or (nil? (:volume-id match)) (= (:volume-id data) (:volume-id match)))
       (or (nil? (:fixture-id match)) (= (:fixture-id data) (:fixture-id match)))
       (or (not (contains? match :pattern)) (= (:pattern data) (:pattern match)))
       (or (nil? (:emitter-id match)) (= (:id emitter) (:emitter-id match)))))

(defn- triggered? [{:keys [emitter data]}]
  (or (and (#{:adapter :command} (:kind emitter)) (= :event-subscriber (:id emitter)))
      (= :event-subscriber (:cause-adapter data))
      (= :event-subscriber (get-in data [:source :adapter]))))

(defn- delay-beats [action meter]
  (if-let [d (:delay action)] (time/duration->beats d meter) 0))

(defn position-beat
  "Published beat of a zero-based {:beat :bar :phrase} position in meter."
  [at meter]
  (let [{:keys [beats-per-bar bars-per-phrase]} (time/normalize-meter meter)
        bars (+' (rationalize (:bar at 0)) (*' (rationalize (:phrase at 0)) bars-per-phrase))]
    (beat-time/beat-double
     (+' (rationalize (:beat at 0)) (beat-time/interval-position beats-per-bar bars)))))

(defn grid-beat
  "Published beat of the first grid line at or after beat, counted from beat zero.
  A post on the current line is due on the same tick as a quantized cue launch."
  [grid beat meter]
  (quantization/next-grid-beat grid {:beat beat :meter meter}))

(defn step-due
  "Resolve one action's timing to [due-beat anchor]. :delay follows base (the
  preceding step), :in follows origin (the triggering event or posting beat),
  :at names an absolute transport position and :grid the next boundary at or
  after base. Absolute steps do not move with a clock rebase."
  [action base origin meter]
  (cond
    (contains? action :at) [(position-beat (:at action) meter) :absolute]
    (contains? action :grid) [(grid-beat (:grid action) base meter) :absolute]
    (contains? action :in) [(double (+ origin (time/duration->beats (:in action) meter))) :relative]
    :else [(+ base (delay-beats action meter)) :relative]))

(defn admit
  "Called once for a committed batch. Enqueue durable plans; no handlers run here."
  [model events]
  (if (empty? (get-in model [:event-subscribers :subscribers]))
    {:model model :deliveries {}}
    (let [meter (get-in model [:transport :meter])]
      (reduce-kv
       (fn [out index event]
         (if (triggered? event) out
           (reduce
            (fn [out {:keys [id actions]}]
              (let [s (get-in out [:model :event-subscribers]) serial (inc (:next-run s))
                    origin (get-in event [:time :beat] (get-in model [:transport :beat] 0))
                    [due anchor] (step-due (first actions) origin origin meter)]
                (if (>= (count (remove :scheduled (:runs s))) run-limit)
                  (update-in out [:model :event-subscribers :dropped] inc)
                  (-> out
                      (update-in [:deliveries index] (fnil conj []) id)
                      (assoc-in [:model :event-subscribers :next-run] serial)
                      (update-in [:model :event-subscribers :runs] conj
                                 (cond-> {:id serial :subscriber id :steps actions :index 0 :event event
                                          :due-beat due}
                                   (= :absolute anchor) (assoc :anchor anchor)
                                   (get-in s [:agent-owners id]) (assoc :owner (get-in s [:agent-owners id]))))))))
            out (filter #(matches? % event) (get-in model [:event-subscribers :subscribers])))))
       {:model model :deliveries {}} events))))

(defn musical-definition?
  "Whether a cue or effect may appear in musical selectors or observations."
  [entry]
  (and entry (not (operator-owned/definition? entry))))

(defn candidates
  "Eligible targets in stable order. An exact running instance ID addresses a
  scene or show-control instance only for a human operator (:exact? true)."
  ([model action] (candidates model action nil))
  ([model {:keys [op select] :as action} {:keys [exact?]}]
  (let [{:keys [ids categories page-id]} select
        cues (get-in model [:registry :cues]) effects (get-in model [:registry :effects])
        by-page (when page-id (set (vals (get-in model [:pages page-id :cells]))))
        page-effects (when by-page (set (keep (fn [id] (let [cue (get cues id)] (when (musical-definition? cue) (:effect-id cue)))) by-page)))
        instances? (instance-target? action)
        rows (cond
               instances? (for [[id i] (:instances model)]
                            [id (get cues (:cue-id i)) (:definition i) (:cue-id i)])
               (= :cue/launch op) (for [[id c] (if ids (select-keys cues ids) cues)]
                                     [id c (registry/cue-effect (:registry model) c) id])
               :else (for [[id e] effects] [id nil e nil]))
        ids (when ids (set ids)) categories (when categories (set categories))]
    (->> rows
         (keep (fn [[id cue effect cue-id]]
                 (when (and (or (and exact? instances? ids (contains? ids id)) ; a human's exact instance ID is explicit
                                (and (musical-definition? effect) (or (nil? cue) (musical-definition? cue))))
                            (or (nil? by-page) (if cue-id (contains? by-page cue-id) (contains? page-effects (:id effect))))
                            (or (nil? ids) (contains? ids id)
                                (and instances? (or (contains? ids cue-id) (contains? ids (:id effect)))))
                            (or (nil? categories) (some categories (registry/definition-categories effect))))
                   id)))
         (sort-by pr-str) vec))))

(defn- protected-instance?
  "A running scene-owner, show-control or code-cue instance stays with the operator."
  [model id]
  (when-let [instance (get-in model [:instances id])]
    (let [cue (get-in model [:registry :cues (:cue-id instance)])]
      (not (and (musical-definition? (:definition instance)) (or (nil? cue) (musical-definition? cue)))))))

(defn- chosen [seed candidates pick]
  (cond (empty? candidates) [seed []]
        (= pick :first) [seed [(first candidates)]]
        (= pick :all) [seed candidates]
        :else (let [[next-seed id] (random/choose seed candidates)] [next-seed [id]])))

(defn- launch-options [action]
  (let [launch (:launch action {:mode :persistent})]
    (cond-> launch (and (= :one-shot (:mode launch)) (nil? (:duration launch))) (assoc :duration {:beats 1}))))

(defn- command [action id]
  (case (:op action)
    :cue/launch {:op :cue/launch :cue-id id :launch (launch-options action)}
    :effect/launch {:op :effect/launch :effect-id id :launch (launch-options action)}
    :instance/end {:op :instance/end :instance-id id}
    :instance/kill {:op :instance/remove :instance-id id}
    :instance/opacity {:op :instance/opacity-set :instance-id id :value (:value action)}
    :param/set (if (= :opacity (destination-target action))
                 {:op :instance/opacity-set :instance-id id :value (:value action)}
                 {:op :param/set :instance-id id :param (:param action) :value (:value action)})))

(defn error-details [^Throwable error]
  (let [causes (->> (:causes (faults/diagnostic nil nil nil :handler error))
                    (filter (comp seq :location))
                    (mapv #(select-keys % [:class :message :location])))]
    ;; Studio can display these locations with the existing callback stack.
    (cond-> {:class (.getName (class error))
             :stacktrace (mapv str (take 24 (.getStackTrace error)))}
      (keyword? (:code (ex-data error))) (assoc :code (:code (ex-data error)))
      (seq causes) (assoc :causes causes))))

(defn- run-event-id [run]
  (or (get-in run [:scheduled :event-id])
      (str "subscriber/" (some-> (:subscriber run) name) "/" (:id run))))

(defn- report
  ([model run message] (report model run message nil))
  ([model run message diagnostic]
   (let [message (str (or message "Event handler failed"))
         scheduled (:scheduled run)
         owner (or (:subscriber run) (:event-id scheduled))
         fault (merge (select-keys (get-in run [:event :data]) [:instance-id :effect-id :cue-id])
                      {:type :event/handler-failed :stage :handler :id owner
                       :subscriber-id (:subscriber run) :epoch (:epoch model) :time-ms (:time-ms model)
                       :run (:id run) :step (:index run) :message (subs message 0 (min 256 (count message)))}
                      (when scheduled {:event-id (:event-id scheduled)})
                      diagnostic)]
     (cond-> (-> model
                 (assoc-in [:event-subscribers :last-error] (assoc fault :subscriber (:subscriber run)))
                 (update-in [:variables :runtime :handler-faults] #(vec (take-last 64 (conj (vec %) fault)))))
       (not= :event/handler-failed (get-in run [:event :type]))
       (staging/collect :reactive {:kind (if scheduled :scheduler :subscriber) :id owner} [fault])))))

;; Ramps -----------------------------------------------------------------

(def ^:private human-adapters
  "Source adapters of operator surfaces. Device sessions use their profile ID
  (afterglow.control.devices): the X-Touch Extender is :x-touch-xt, a Seaboard
  :seaboard-m and an MPE controller :mpe."
  #{:web "web" :studio :push-2 :push-3 :x-touch :x-touch-xt :xtouch :seaboard-m :mpe :midi :osc :sensor :repl})

(defn human-source?
  "Studio, web, Push, X-Touch, Seaboard, MPE, MIDI, OSC, sensor and REPL sources
  are human operator surfaces; agents, reactive actions and subscribers are not."
  [source]
  (boolean (and (map? source) (human-adapters (:adapter source)))))

(def ^:private agent-source? holds/agent-source?)

(def ^:private launch-ops #{:cue/launch :effect/launch})

(defn- destination-key [destination]
  (select-keys destination [:target :instance-id :param :variable]))

(defn- hold-destination
  "The destination a performer's hold guards for action on one target: a
  parameter, an instance's opacity, ending an instance or a show variable.
  nil for an action no hold covers, such as a launch."
  [action id]
  (let [target (destination-target action)]
    (cond
      (= :param target) {:target :param :instance-id id :param (:param action)}
      (= :opacity target) {:target :opacity :instance-id id}
      (#{:instance/end :instance/kill} (:op action)) {:target :instance :instance-id id}
      (= :variable target) {:target :variable :variable (:variable action)})))

(defn- check-held
  "Refuse an agent's post or move when a performer's hold cannot end by its
  due beat on an exact instance or variable (#854). Check cue and category
  selectors and holds that might end in time when the event falls due."
  [model source action due]
  (when (agent-source? source)
    (doseq [d (if (= :variable (destination-target action))
                [(hold-destination action nil)]
                (keep #(hold-destination action %) (get-in action [:select :ids])))
            :let [hold (holds/admission-hold model d due)]
            :when hold]
      (throw (ex-info (str "A performer holds " (pr-str (:destination hold)) " until "
                           (if-let [until (holds/until-beat model hold)] (str "beat " until) "the control is released")
                           "; agents stay off it until then")
                      (holds/refusal model hold))))))

(defn- current-value [model {:keys [target instance-id param variable]}]
  (case target
    :param (get-in model [:instances instance-id :params param])
    :opacity (get-in model [:instances instance-id :system :opacity] 1.0)
    :master (:master model 1.0)
    :variable (get-in model [:variables variable])))

(def ^:private unit-schema {:type :number :bounds [0.0 1.0]})

(defn- schema-of [model {:keys [target instance-id param]}]
  (case target
    :param (get-in model [:instances instance-id :definition :params param])
    (:opacity :master) unit-schema
    :variable nil))

(defn- handover-schema? [schema]
  (or (nil? schema) (#{:number :color :vector :range} (:type schema))))

(defn- stepped-ramp? [schema curve] (and (= :integer (:type schema)) (= :linear (or curve :linear))))

(defn validate-ramp-destinations!
  "Check that saved velocity handovers and stepped origins fit their destinations."
  [model]
  (doseq [{:keys [destination event-id from to curve] :as ramp} (get-in model [:event-subscribers :ramps])
          :when (or (contains? ramp :handover) (contains? ramp :origin))]
    (let [schema (schema-of model destination)]
      (if (contains? ramp :origin)
        (check (and (stepped-ramp? schema curve) (params/valid-value? schema from) (params/valid-value? schema to))
               "Invalid stepped ramp destination" {:event-id event-id :destination destination})
        (do
          (check (and (or (not= :param (:target destination)) schema) (handover-schema? schema))
                 "Invalid ramp handover destination" {:event-id event-id :destination destination})
          (check (if schema
                   (and (params/valid-value? schema from) (params/valid-value? schema to))
                   (and (numeric-value? from) (numeric-value? to)))
                 "Invalid ramp handover endpoints" {:event-id event-id :destination destination}))))))

(def ^:private rampable-types #{:number :integer :color :vector :range :gradient})

(defn- gradient-interpolate [from to fraction]
  (if (= (count from) (count to))
    (mapv (fn [a b] {:position (tween/interpolate (:position a) (:position b) fraction)
                     :color (tween/interpolate (:color a) (:color b) fraction)}) from to)
    (if (< fraction 0.5) from to)))

(defn ramp-value
  "Interpolate a typed destination value. Gradients with equal stop counts move
  every stop; numeric schemas are constrained to their bounds and integers."
  [schema from to fraction]
  (cond
    (nil? schema) (tween/interpolate from to fraction)
    (= :gradient (:type schema)) (gradient-interpolate from to fraction)
    :else (modulation/interpolate-value schema from to fraction)))

(defn- same-shape?
  "A number interpolates with a number, a vector with a vector of equal length."
  [a b]
  (if (vector? a) (and (vector? b) (= (count a) (count b))) (not (vector? b))))

(defn- progress [{:keys [start end]} clock]
  (double (max 0 (min 1 (/ (- clock start) (- end start))))))

(defn- ramp-clock [ramp beat now] (if (= :ms (:unit ramp)) now beat))

(defn- handover-bounds [schema]
  (if (= :color (:type schema)) (params/color-bounds schema) (:bounds schema)))

(defn- shape-schema [model destination]
  (let [schema (schema-of model destination)]
    (cond
      (and (nil? schema) (not= :param (:target destination))) nil
      (and schema (handover-schema? schema)) {:type (:type schema) :bounds (handover-bounds schema)}
      :else ::unavailable)))

(defn- handover-value
  "A handover ramp's value at progress p, inside its destination type."
  [schema ramp p]
  (let [raw (handover/value (:from ramp) (:to ramp) (:curve ramp) (:handover ramp) (:handover-decay ramp) p)]
    (if schema (modulation/constrain (assoc schema :bounds (handover-bounds schema)) raw) raw)))

(def ^:private shape-samples 17)

(defn- handover-samples [model {:keys [from to] :as ramp} progresses]
  (try
    (let [schema (if (contains? ramp :shape-schema) (:shape-schema ramp) (shape-schema model (:destination ramp)))]
      (when (handover-schema? schema)
        (let [samples (mapv #(handover/fraction-of from to (handover-value schema ramp %)) progresses)]
          (when (every? registry/finite-number? samples) samples))))
    (catch Exception _ nil)))

(defn handover-shape
  "The timeline :shape of a ramp that took over a velocity: 17 samples of its
  value, constrained by the destination as the output is, each placed along
  :from -> :to (its projection for a colour or vector). nil when there is no
  direction to place a sample on or when the value cannot be sampled."
  [model ramp]
  (handover-samples model ramp (map #(/ (double %) (dec shape-samples)) (range shape-samples))))

(defn handover-level
  "One sample in the same coordinates as handover-shape, at a stop that need
  not fall on one of the timeline's regular sample points."
  [model ramp progress]
  (first (handover-samples model ramp [progress])))

(defn- ramp-velocity
  "A running ramp's velocity per unit of its own clock (a beat, or a
  millisecond for an :ms ramp) at the frozen frame, leaf by leaf. A leaf
  at a clamp has zero velocity. Range velocities follow the sorted endpoints."
  [model {:keys [origin from to curve start end] :as ramp} beat now]
  (let [from (or origin from)]
    (when (handover/movable? from to)
      (let [schema (schema-of model (:destination ramp))
            p (progress ramp (ramp-clock ramp beat now))
            q (:handover-decay ramp)
            inherited (:handover ramp)
            [lo hi] (or (handover-bounds schema) [(- Double/MAX_VALUE) Double/MAX_VALUE])
            span (double (- end start))
            ;; A ramp started on this frame has not yet contributed motion.
            ;; It can still pass on velocity inherited from an earlier frame.
            slope (if (zero? p)
                    (or inherited (handover/scale from 0.0))
                    (handover/velocity from to curve inherited q p))]
        (when slope
          (let [raw (handover/value from to curve (:handover ramp) q p)
                clamp-velocity (fn [x dv]
                                 (if (or (<= x lo) (>= x hi))
                                   0.0
                                   (/ (double dv) span)))
                velocity (handover/zip-with clamp-velocity raw slope)]
            (if (= :range (:type schema))
              (mapv second (sort-by first (map vector raw velocity)))
              velocity)))))))

(defn- stepped-value
  "An integer ramp's value at progress p: the whole number its continuous
  position rounds to. :origin is that position at the start, so a ramp that
  took over from another carries on from the exact place it was."
  [schema {:keys [origin from to]} p]
  (modulation/interpolate-value schema (or origin from) to p))

(defn- ramp-steps
  "Crossing schedule of a linear integer ramp (#667): the progress values at
  which the rounded value changes, each segment's value evaluated once."
  [schema {:keys [origin from to] :as ramp}]
  (let [a (double (or origin from)) b (double to)]
    (step-schedule/schedule
     (when (not= a b)
       (for [m (range (long (Math/floor (min a b))) (long (Math/ceil (max a b))))
             :let [p (/ (- (+ m 0.5) a) (- b a))] :when (< 0.0 p 1.0)]
         p))
     #(stepped-value schema ramp %))))

(defn- sample-ramp
  "[progress value] at the frozen frame clock. Linear integer ramps use their
  crossing schedule. Velocity handovers add a correction to the authored easing."
  [model ramp beat now]
  (let [p (progress ramp (ramp-clock ramp beat now))
        schema (schema-of model (:destination ramp))
        curve (:curve ramp)]
    [p (cond
         (stepped-ramp? schema curve)
         (if-let [crossings (:crossings ramp)]
           (step-schedule/value-at crossings #(stepped-value schema ramp %) p)
           (stepped-value schema ramp p))

         (and (contains? ramp :handover) (handover-schema? schema)) (handover-value schema ramp p)
         :else (ramp-value schema (:from ramp) (:to ramp) (easing/sample curve p)))]))

(defn- ramp-position
  "The exact continuous position of a running ramp, for a ramp that takes
  over: an integer ramp's unrounded place between its endpoints."
  [model ramp beat now]
  (let [schema (schema-of model (:destination ramp))]
    (if (stepped-ramp? schema (:curve ramp))
      (let [p (progress ramp (ramp-clock ramp beat now))]
        (tween/interpolate (or (:origin ramp) (:from ramp)) (:to ramp) p))
      (second (sample-ramp model ramp beat now)))))

;; Outcomes of a group member that end the group's plan (#645). A superseded
;; ramp gave way to a newer plan; an expired or group-failed member is
;; already the group's own settling.
(def ^:private group-failures #{:rejected :missed :cancelled})

(def ^:private settling-reasons #{:group-failed :expired :superseded})

(declare settle-groups)

(defn- group-owner
  "Whose group a member belongs to: its adapter and session, as owner? counts
  ownership across turns and subagents, without a ramp's :scheduled-event-id."
  [source]
  (select-keys source [:adapter :session-id]))

(defn- remember [model {:keys [status reason group on-failure source] :as entry}]
  (cond-> (update-in model [:event-subscribers :recent]
                     #(vec (take-last recent-limit (conj (vec %) entry))))
    ;; settle-groups cancels the rest once the current step finishes.
    (and group (= :cancel-rest on-failure) (group-failures status) (not (settling-reasons reason)))
    (update ::failed-groups (fnil conj #{}) [group (group-owner source)])))

(defn- ramp-entry
  "An outcome for recent. now is the committing frame's (or command's) time:
  the model's own :time-ms still holds the previous frame's until the engine
  ticks, so it is never read here."
  [model ramp status extra now]
  (cond-> (merge {:event-id (:event-id ramp) :op :param/ramp :category :ramp :status status
                  :destination (:destination ramp) :at-beat (double (get-in model [:transport :beat] 0))
                  :time-ms now}
                 ;; The planned span and curve let the timeline draw a finished ramp (#646).
                 (select-keys ramp [:label :intent :group :on-failure :source :to :from :curve :handover :handover-decay :unit :over :start :end
                                    :started-ms :posting-id :decision-id])
                 extra)
    ;; An outcome's instance or schema may disappear before it is drawn. Keep
    ;; only the inputs here so the owner never samples a timeline curve.
    (contains? ramp :handover) (assoc :shape-schema (shape-schema model (:destination ramp)))
    (and (= :cancelled status) (= :ms (:unit ramp)))
    (assoc :stopped-bpm (get-in model [:transport :bpm]))))

(defn- remove-ramps [model pred status extra now]
  (let [ramps (get-in model [:event-subscribers :ramps] [])
        {gone true kept false} (group-by (comp boolean pred) ramps)]
    (if (seq gone)
      (reduce #(remember %1 (ramp-entry %1 %2 status extra now))
              (assoc-in model [:event-subscribers :ramps] (vec kept)) gone)
      model)))

(defn- same-destination [destination]
  (let [k (destination-key destination)] #(= k (destination-key (:destination %)))))

(def ^:private progress-epsilon
  "Progress this close to 1 is the end: frame beats accumulate floating-point
  error, so an exact 1.0 is not always reached on the frame that ends a ramp."
  1.0e-9)

(defn- frame-finished? [_ramp p] (>= p (- 1.0 progress-epsilon)))

(defn- beats->ms
  "Milliseconds for a beat interval at the transport tempo, for the short
  intervals a handover compares (at most a frame or two of lateness)."
  [model beats]
  (let [bpm (get-in model [:transport :bpm])]
    (if (and (registry/finite-number? bpm) (pos? bpm)) (/ (* 60000.0 beats) bpm) 0.0)))

(defn- frame-interval
  "[beats ms] of one frame: from the engine's record of the last rendered
  frame (:last-frame-beat, :last-frame-time-ms) to this frame. Commands never
  write those fields, unlike the model's :time-ms, which an accepted command
  earlier in this owner cycle has already set to now. A clock rebase shifts
  :last-frame-beat with the transport, so the beat interval stays one frame
  across a seek. Zero before the first rendered frame."
  [model now]
  (let [beat (get-in model [:transport :beat] 0)
        last-beat (:last-frame-beat model)
        last-ms (:last-frame-time-ms model)]
    [(if (registry/finite-number? last-beat) (max 0.0 (- beat last-beat)) 0.0)
     (if (registry/finite-number? last-ms) (max 0.0 (- now last-ms)) 0.0)]))

(defn- handover-finished
  "A (ramp, progress) -> finished? test for the running ramps on a destination
  that a newcomer due at due-beat takes over at frame time now. Two conditions,
  the same for beat and millisecond ramps:

  - Musically, the old ramp's planned span, counted from the instant it was
    due (:due-start, or :due-start-ms for an :ms ramp), ends at or before the
    instant the newcomer was due. Frame phase and floating-point error in the
    transport beat do not enter.
  - On the frame clock it samples, the old ramp is within one frame of its
    end. A ramp that fired late (a phase correction, a step that waited on a
    callback) is not finished just because its plan was: committing its target
    would jump by the lateness, so it is cut short and the newcomer takes over
    from where it actually is.

  Frame progress within progress-epsilon of 1 is finished regardless."
  [model due-beat now]
  (let [beat (get-in model [:transport :beat] 0)
        [frame-beats frame-ms] (frame-interval model now)
        ;; The instant the newcomer was due, on the owner's millisecond clock.
        due-ms (when (some? due-beat) (- now (beats->ms model (- beat due-beat))))]
    (fn [{:keys [unit start end due-start due-start-ms] :as ramp} p]
      (or (frame-finished? ramp p)
          (if (= :ms unit)
            (and (some? due-ms)
                 (<= (+ (or due-start-ms start) (- end start)) (+ due-ms progress-epsilon))
                 (<= (- end now) (+ frame-ms progress-epsilon)))
            (and (some? due-beat)
                 (<= (+ (or due-start start) (- end start)) (+ due-beat progress-epsilon))
                 (<= (- end beat) (+ frame-beats progress-epsilon))))))))

(declare settle-ramps)

(defn- complete-finished
  "Settle the running ramps on destination that have already finished by
  the handover rule, before a newcomer due at due-beat takes the destination:
  each commits its target and records :completed, as it would have later in
  this owner cycle. The ramps still running are left for supersede."
  [model destination due-beat now]
  (settle-ramps model now (same-destination destination) (handover-finished model due-beat now) true))

(defn- supersede
  "Remove the ramps on destination that a newcomer cut short, recording
  :superseded and, for another ramp, the value it inherited. Call
  complete-finished first so a finished ramp is recorded as :completed."
  ([model destination by now] (supersede model destination by nil now))
  ([model destination by value now]
   (remove-ramps model (same-destination destination) :cancelled
                 (cond-> {:reason :superseded :by by} (some? value) (assoc :value value)) now)))

(defn override
  "Cancel running ramps on the destinations a committed non-scheduler write
  touched, at the command's time now. The destination keeps the written value;
  recent records the reason."
  [model destinations reason by now]
  (if (and (seq destinations) (seq (get-in model [:event-subscribers :ramps])))
    (let [keys (set (map destination-key destinations))]
      ;; May run inside advance-runs: the group settles at the end of that advance.
      (remove-ramps model #(keys (destination-key (:destination %))) :cancelled {:reason reason :by by} now))
    model))

(defn- run-source [run]
  (if-let [scheduled (:scheduled run)]
    (assoc (if (map? (:source scheduled)) (:source scheduled) {:adapter :scheduler})
           :scheduled-event-id (:event-id scheduled))
    {:adapter :event-subscriber :session-id (str (:subscriber run))}))

(defn- policy-source
  "Whose budget policy a run's scene is admitted under: the agent that saved
  its subscriber (#901), else the run's own source. Commands keep run-source,
  so the subscriber loop guard and attribution are unchanged. Only a scene
  action uses it: an agent saves subscribers only through
  configure_energy_scene, whose single action is a scene, and any other save
  of a changed definition drops the owner."
  [run]
  (or (:owner run) (run-source run)))

(defn- ramp-span
  "[unit length] of a ramp action: milliseconds, or beats in the transport meter."
  [model action]
  (let [[k v] (first (:over action))]
    (if (= k :ms) [:ms v] [:beats (time/duration->beats (:over action) (get-in model [:transport :meter]))])))

(defn- clock-rate
  "Units of the from clock in one unit of the to clock (milliseconds per beat
  from :ms to :beats, beats per millisecond the other way), through the
  transport tempo: the factor that turns a velocity per from unit into one per
  to unit. nil when a beat/millisecond conversion has no tempo."
  [model from to]
  (let [bpm (get-in model [:transport :bpm])
        tempo? (and (registry/finite-number? bpm) (pos? bpm))]
    (cond
      (= from to) 1.0
      (not tempo?) nil
      (= [:ms :beats] [from to]) (/ 60000.0 bpm)
      :else (/ bpm 60000.0))))

(defn- carried-velocity
  "{:handover m0 :handover-decay q} for the incoming ramp, or nil. m0 is the
  outgoing ramp's velocity per unit of the incoming ramp's progress (the slope
  per beat or millisecond, converted through the transport tempo when the
  units differ, times the incoming span). The incoming ramp sheds it within
  the outgoing ramp's own span, so q is that span as a fraction of the
  incoming one, at most 1. This limits how long the correction can add to the
  authored easing.

  nil when no velocity can be carried: the outgoing ramp has none, the
  incoming curve cannot start with a finite slope (:step, :power below 1), the
  shapes differ or a beat/millisecond conversion has no tempo. An integer is
  a stepped destination, where only the step crossings show, and a gradient
  must keep valid colours and ordered stops, so neither carries a velocity:
  both take over from the outgoing position alone."
  [model previous action schema from beat now]
  (let [[unit over] (ramp-span model action)
        curve (:curve action :linear)
        to (:to action)]
    (when (and (handover-schema? schema)
               (registry/finite-number? (try (handover/start-slope curve) (catch Exception _ nil)))
               (registry/finite-number? over) (pos? over)
               (handover/movable? from to))
      (when-let [v (ramp-velocity model previous beat now)]
        (when-let [rate (clock-rate model (:unit previous) unit)]
          (when (handover/same-shape? v from)
            (let [velocity (handover/scale v (* rate (double over)))
                  decay (min 1.0 (/ (double (- (:end previous) (:start previous))) rate (double over)))]
              (when (and (handover/finite-tree? velocity) (registry/finite-number? decay) (pos? decay)
                         (handover/finite-correction? from to curve velocity))
                {:handover velocity :handover-decay decay}))))))))

(defn- takeover
  "Inherit the running ramp's frame value (:from). When two linear integer
  ramps meet, inherit the outgoing ramp's exact :origin for planning step
  crossings (#667). For continuous destinations, inherit velocity when the
  curves and clocks support it (#896)."
  [model previous action schema beat now]
  (when previous
    (let [from (second (sample-ramp model previous beat now))]
      (if (and (stepped-ramp? schema (:curve action)) (stepped-ramp? schema (:curve previous)))
        {:from from :origin (ramp-position model previous beat now)}
        (merge {:from from} (carried-velocity model previous action schema from beat now))))))

(declare submit-command)

(defn- ramp-command
  "The reducer command that writes `value` to a ramp's destination as the ramp's source."
  [model ramp now value suffix]
  (let [{:keys [target instance-id param variable]} (:destination ramp)]
    (merge (case target
             :param {:op :param/set :instance-id instance-id :param param :value value}
             :opacity {:op :instance/opacity-set :instance-id instance-id :value value}
             :master {:op :master/set :value value}
             :variable {:op :variable/set :variable variable :value value})
           {:show-id (:show-id model) :epoch (:epoch model) :time-ms now
            :source (:source ramp)
            :command-id (str "ramp/" (:epoch model) "/" (:event-id ramp) "/"
                             (pr-str (destination-key (:destination ramp))) "/" (:start ramp)
                             suffix)})))

(defn- admit-bound-ramp
  "Refuse an agent's ramp that would land a budget limit bound to a cue
  parameter higher (#901), or cut short an operator's ramp of it and finish
  above that ramp's target: commit its target on a trial copy through the
  shared reducer and check it against `before`, the model without either ramp
  change. Values between are frame overlays the allocator does not read."
  [before started ramp now]
  (when (and (budget-policy/agent-source? (:source ramp)) (seq (budget-policy/bound-limits before)))
    (let [cmd (ramp-command started ramp now (:to ramp) "/budget-check")
          {:keys [ack]} (budget-policy/guard-result before cmd (submit-command started cmd))]
      (check (not= :agent-budget-loosening (:code ack)) (:message ack) (:details ack))))
  started)

(defn- start-ramp [model run action destination now]
  (let [schema (schema-of model destination)
        beat (get-in model [:transport :beat] 0)
        event-id (run-event-id run)
        [unit over] (ramp-span model action)
        ;; The ramp starts where it actually fires, on the frozen frame clock.
        start (if (= :ms unit) now beat)
        ;; A ramp on this destination that has already reached its end commits
        ;; its target first, so the newcomer starts from that committed value.
        model (complete-finished model destination (:due-beat run) now)
        previous (some #(when ((same-destination destination) %) %) (get-in model [:event-subscribers :ramps]))
        base (current-value model destination)
        ;; Continue from the superseded ramp where it is, without a jump.
        inherited (takeover model previous action schema beat now)
        from (if inherited (:from inherited) base)
        to (:to action)]
    (check (or (nil? schema) (rampable-types (:type schema)))
           "This parameter type cannot ramp; use :param/set" {:destination destination})
    (check (if schema (and (params/valid-value? schema from) (params/valid-value? schema to))
               (and (numeric-value? from) (numeric-value? to)))
           "Ramp endpoints must satisfy the destination type" {:destination destination :from from :to to})
    (check (< (count (get-in model [:event-subscribers :ramps])) ramp-limit) "Too many active ramps" {})
    ;; A scalar cannot move to a vector: every later sample would throw on the owner.
    (when-not (= :gradient (:type schema))
      (check (same-shape? from to) "Ramp endpoints need equal shapes" {:from from :to to}))
    (-> model
        (supersede destination event-id from now)
        ;; A variable ramp is a write from its start: cues launched before it stop covering it (#1523).
        (cond-> (= :variable (:target destination)) (cue-variables/written (:variable destination)))
        (update-in [:event-subscribers :ramps] (fnil conj [])
                   (let [ramp (cond-> (merge
                                       ;; What the handover adds goes in first: it can never replace a core field.
                                       (dissoc inherited :from)
                                       {:event-id event-id :posting-id (:id run) :destination destination :from from :to to :base base
                                        :curve (:curve action :linear) :unit unit :over (:over action)
                                        :start start :end (+ start over) :source (run-source run) :category :ramp
                                        ;; The frame time it started at never moves with a clock rebase,
                                        ;; so a display can key the ramp by it (#646).
                                        :started-ms now})
                                ;; Its musical start: the beat it was due on, not the frame that fired it.
                                (and (= :beats unit) (registry/finite-number? (:due-beat run))) (assoc :due-start (double (:due-beat run)))
                                ;; The same for a millisecond ramp: the instant it was due.
                                (and (= :ms unit) (registry/finite-number? (:due-beat run)))
                                (assoc :due-start-ms (double (- now (beats->ms model (- beat (:due-beat run))))))
                                (get-in run [:scheduled :label]) (assoc :label (get-in run [:scheduled :label]))
                                (get-in run [:scheduled :intent]) (assoc :intent (get-in run [:scheduled :intent]))
                                (get-in run [:scheduled :group]) (assoc :group (get-in run [:scheduled :group]))
                                (get-in run [:scheduled :on-failure]) (assoc :on-failure (get-in run [:scheduled :on-failure]))
                                (get-in run [:scheduled :decision-id]) (assoc :decision-id (get-in run [:scheduled :decision-id])))]
                     ;; A linear integer ramp plans its step crossings (#667), from the
                     ;; position the handover gave it (:origin).
                     (cond-> ramp (stepped-ramp? schema (:curve ramp)) (assoc :crossings (ramp-steps schema ramp)))))
        (as-> started (admit-bound-ramp model started (peek (get-in started [:event-subscribers :ramps])) now)))))

(declare apply-operation)

(defn- submit-command
  "Admit one command through the shared reducer: schedule/variable/macro
  operations as domain commands, a host operation through the handler the
  owner supplied in host, everything else through spatial/apply-command."
  ([model cmd] (submit-command model cmd nil))
  ([model cmd host]
   (cond
     ;; The show owner's shared operator-ownership rule (#479).
     (operator-owned/refusal model cmd) {:model model :ack (operator-owned/refusal model cmd)}
     (operations (:op cmd)) (control/apply-domain-command model cmd apply-operation)
     (host-operations (:op cmd))
     (if-let [handler (get host (:op cmd))]
       (control/apply-domain-command model cmd handler)
       {:model model :ack {:status :rejected :message "Only the show owner can apply this action"}})
     :else (spatial/apply-command model cmd))))

(defn- commit-ramp
  "Write a ramp's value to its destination through the shared reducer: the
  exact target when it completes, or its current frame value when it is held.
  Returns the reducer's {:model :ack}."
  ([model ramp now] (commit-ramp model ramp now (:to ramp) nil))
  ([model ramp now value suffix]
   (let [cmd (ramp-command model ramp now value suffix)]
     ;; An agent's ramp may not land a bound budget limit higher (#901).
     (budget-policy/guard-result model cmd (submit-command model cmd)))))

(defn- writes-destination? [command {:keys [target instance-id param variable]}]
  (let [op (:op command)]
    (case target
      :param (and (= instance-id (:instance-id command)) (= param (:param command)))
      :opacity (and (= instance-id (:instance-id command)) (#{:instance/opacity-set :instance/opacity-toggle} op))
      :master (= :master/set op)
      :variable (and (= :variable/set op) (= variable (:variable command))))))

(defn- last-writer
  "The latest committed command that wrote this destination, from the shared
  receipt history. Macro steps, routing, automation and controllers all commit
  through that reducer."
  [model destination]
  (some (fn [id]
          (let [command (get-in model [:control :history id :command])]
            (when (and command (writes-destination? command destination))
              (cond-> {:op (:op command) :command-id id}
                (map? (:source command)) (assoc :source (select-keys (:source command) [:adapter :session-id :device-id]))))))
        (take 64 (rseq (vec (get-in model [:control :history-order] []))))))

(defn- last-ender
  "The latest committed command that ended or removed this destination's
  instance, from the shared receipt history, as last-writer reports a writer."
  [model {:keys [instance-id]}]
  (some (fn [id]
          (let [command (get-in model [:control :history id :command])]
            (when (and command (#{:instance/end :instance/remove} (:op command)) (= instance-id (:instance-id command)))
              (cond-> {:op (:op command) :command-id id}
                (map? (:source command)) (assoc :source (select-keys (:source command) [:adapter :session-id :device-id]))))))
        (take 64 (rseq (vec (get-in model [:control :history-order] []))))))

(defn same-value?
  "Committed-value equality for override detection: numbers by ==, so an
  integer re-coerced to a double (1 vs 1.0) is not a write; vectors and maps
  (colors, gradient stops) elementwise."
  [a b]
  (cond
    (and (number? a) (number? b)) (== a b)
    (and (vector? a) (vector? b)) (and (= (count a) (count b)) (every? true? (map same-value? a b)))
    (and (map? a) (map? b)) (and (= (set (keys a)) (set (keys b))) (every? #(same-value? (get a %) (get b %)) (keys a)))
    :else (= a b)))

(defn parameter-retarget?
  "A parameter set changes its committed value or interrupts a running move."
  ([before after destination] (parameter-retarget? before after destination nil))
  ([before after destination motion-override?]
   (let [ramps (get-in before [:event-subscribers :ramps])]
     (or (not (same-value? (current-value before destination) (current-value after destination)))
         (and (not (identical? ramps (get-in after [:event-subscribers :ramps])))
              (some (same-destination destination) ramps))
         (and motion-override? (motion-override? before after destination))))))

(defn- hold-ramp
  "Commit the ramp's current frame value and return it if the hold succeeded."
  [model {:keys [destination] :as ramp} now]
  (let [beat (get-in model [:transport :beat] 0)
        value (try (second (sample-ramp model ramp beat now)) (catch Exception _ nil))
        current (current-value model destination)]
    (cond
      (nil? value) {:model model}
      (same-value? value current) {:model model :value current}
      :else (let [{held :model ack :ack} (commit-ramp model ramp now value "/hold")]
              (cond-> {:model held}
                (= :accepted (:status ack)) (assoc :value (current-value held destination)))))))

(defn hold
  "Commit the current frame value of the running ramps on these destinations
  and keep the ramps. A gesture that begins on a ramped parameter takes over
  from where the ramp is; the override that follows cancels the ramp."
  [model destinations now]
  (let [wanted (set (map destination-key destinations))]
    (reduce (fn [m ramp] (:model (hold-ramp m ramp now))) model
            (filter #(wanted (destination-key (:destination %))) (get-in model [:event-subscribers :ramps])))))

(defn- commit-refusal [ack]
  (merge {:reason :commit-refused
          :message (:message ack "The destination refused the ramp's target")}
         (select-keys ack [:code])))

(defn- settle-ramps
  "Settle the lifecycles of the running ramps pred selects, at the frame clock
  (transport beat, or now for :ms ramps). A removed destination or a committed
  write by anyone cancels a ramp with that reason; a finished ramp commits its
  exact target through the shared reducer and records :completed. finished?
  takes a ramp and its frame progress and says whether it has reached its end.
  With finished-only? true, only finished ramps are settled and the rest keep
  running untouched. Every outcome carries now as :time-ms."
  [model now pred finished? finished-only?]
  (let [ramps (get-in model [:event-subscribers :ramps])]
    (if-not (some pred ramps)
      model
      (let [beat (get-in model [:transport :beat] 0)]
        (loop [model model [ramp & more :as pending] ramps kept []]
          (if-not (seq pending)
            (assoc-in model [:event-subscribers :ramps] kept)
            (let [destination (:destination ramp)
                  ;; A ramp that cannot be sampled would otherwise fail every owner tick.
                  sampled (delay (try (sample-ramp model ramp beat now) (catch Exception _ nil)))
                  p (delay (first @sampled))]
              (cond
                (not (pred ramp)) (recur model more (conj kept ramp))

                (and finished-only? (not (and @p (finished? ramp @p)))) (recur model more (conj kept ramp))

                (and (#{:param :opacity} (:target destination))
                     (or (nil? (get-in model [:instances (:instance-id destination)]))
                         (and (= :param (:target destination)) (nil? (schema-of model destination)))))
                (recur (remember model (ramp-entry model ramp :cancelled
                                                   ;; Who ended the instance, when a command did, so its
                                                   ;; poster can tell its own stop from someone else's.
                                                   (cond-> {:reason :destination-removed}
                                                     (last-ender model destination) (assoc :by (last-ender model destination)))
                                                   now))
                       more kept)

                (not (same-value? (current-value model destination) (:base ramp)))
                (let [by (last-writer model destination)]
                  (recur (remember model (ramp-entry model ramp :cancelled
                                                     {:reason (if (human-source? (:source by)) :human-override :superseded)
                                                      :by (or by {:writer :unknown})}
                                                     now))
                         more kept))

                (nil? @p)
                (recur (remember model (ramp-entry model ramp :cancelled {:reason :invalid-endpoints} now)) more kept)

                ;; The reducer can refuse the target, e.g. when the destination's
                ;; schema changed under the ramp. Say so instead of completing.
                (finished? ramp @p)
                (let [settled (assoc-in model [:event-subscribers :ramps] (into kept more))
                      {committed :model ack :ack} (commit-ramp settled ramp now)]
                  (recur (if (= :accepted (:status ack))
                           ;; The value at the end of the curve: a ramp finished by the
                           ;; handover rule may not have sampled progress 1 on a frame.
                           (remember committed (ramp-entry model ramp :completed
                                                           {:value (second (sample-ramp model ramp (:end ramp) (:end ramp)))}
                                                           now))
                           (remember settled (ramp-entry model ramp :cancelled (commit-refusal ack) now)))
                         more kept))

                ;; A restored stepped ramp plans its crossings again (#667).
                :else (recur model more (conj kept (cond-> ramp
                                                     (and (not (:crossings ramp))
                                                          (stepped-ramp? (schema-of model destination) (:curve ramp)))
                                                     (assoc :crossings (ramp-steps (schema-of model destination) ramp)))))))))))))

(defn advance-ramps
  "Settle ramp lifecycles on the owner at the frame time now: a committed write
  to a ramp's destination by anyone cancels it with the writer's reason; a
  finished ramp commits its exact target through the shared reducer. Per-frame
  values are a frame overlay (frame-overlays), never committed."
  [model now]
  (settle-groups (settle-ramps model now any? frame-finished? false) now))

(defn frame-overlays
  "Sample every active ramp for the frozen frame: {:params {id {k v}}
  :opacity {id v} :master v :variables {k v}}. Overlay values only reach the
  frame; the committed destination keeps its value until the ramp commits.
  :param-targets {id {k to}} names the value each parameter ramp will commit,
  which a pending hot reload must also accept."
  [model now]
  (let [beat (get-in model [:transport :beat] 0)]
    (reduce (fn [out ramp]
              (let [[_ value] (sample-ramp model ramp beat now)
                    {:keys [target instance-id param variable]} (:destination ramp)]
                (case target
                  :param (-> out
                             (assoc-in [:params instance-id param] value)
                             (assoc-in [:param-targets instance-id param] (:to ramp)))
                  :opacity (assoc-in out [:opacity instance-id] value)
                  :master (assoc out :master value)
                  :variable (assoc-in out [:variables variable] value))))
            {} (get-in model [:event-subscribers :ramps]))))

(defn- overlay-entries
  "[path value] for each overlaid model location: master, instance opacity and
  instance parameters. Variables reach the frame's resolved variables instead."
  [{:keys [master opacity params]}]
  (concat (when (some? master) [[[:master] master]])
          (for [[id v] opacity] [[:instances id :system :opacity] v])
          (for [[id values] params [k v] values] [[:instances id :params k] v])))

(defn with-frame-overlays
  "A frame-only model with ramped master, opacity and parameters applied, for
  stages that read the model directly (spatial cues, the engine)."
  [model overlays]
  (reduce (fn [m [path v]]
            (if (or (= [:master] path) (get-in m [:instances (second path)])) (assoc-in m path v) m))
          model (overlay-entries overlays)))

(defn without-frame-overlays
  "Restore committed values after a stage evaluated a frame model. A location
  the stage itself changed (no longer the overlay value) keeps that change."
  [result committed overlays]
  (reduce (fn [m [path v]]
            (cond
              (not (or (= [:master] path) (get-in m [:instances (second path)]))) m
              (not (same-value? v (get-in m path))) m
              (contains? (get-in committed (pop path)) (peek path)) (assoc-in m path (get-in committed path))
              :else (update-in m (pop path) dissoc (peek path))))
          result (overlay-entries overlays)))

;; Playback ----------------------------------------------------------------

(declare owner?)

(defn- line-writer
  "The scheduled write that already took destination on this run's line (its
  due beat) and that an agent run must not overwrite: a human's scheduled
  event, or another agent session's. Its own session's earlier events do not
  count; a later one supersedes them as before."
  [model run destination]
  (let [{:keys [beat writers]} (get-in model [:event-subscribers :line])
        poster (get-in run [:scheduled :source])]
    (when (and (some? beat) (== beat (:due-beat run)))
      (when-let [writer (get writers (destination-key destination))]
        (when (or (human-source? (:source writer))
                  (and (agent-source? (:source writer)) (not (owner? poster (:source writer)))))
          writer)))))

(defn- yield
  "Why an agent's scheduled write to destination stands down when due (#854),
  or nil: a performer's hold covering its due beat (:human-held), or an
  earlier write on the same line by a human's scheduled event or another agent
  session (:superseded, by the winner's event ID). Admission order decides
  between agent sessions; nothing an agent sends ranks it higher."
  [model run destination]
  (when (and destination (:scheduled run) (agent-source? (get-in run [:scheduled :source])))
    (if-let [hold (holds/holding model destination (:due-beat run))]
      (cond-> {:reason :human-held :destination (destination-key destination)}
        (:source hold) (assoc :held-by (:source hold)))
      (when-let [writer (line-writer model run destination)]
        {:reason :superseded :by (:event-id writer) :destination (destination-key destination)}))))

(defn- ending-destination [destination]
  ;; A performer editing a parameter or opacity owns the instance against
  ;; termination as well, even when its release grace is zero.
  (when (#{:param :opacity} (:target destination))
    (-> destination (dissoc :param) (assoc :target :instance))))

(defn- note-writer
  "Record a scheduled run's write to destination on its line."
  [model run destination]
  (if-not (and destination (:scheduled run))
    model
    (let [due (double (:due-beat run))
          line (get-in model [:event-subscribers :line])
          writers (if (and (some? (:beat line)) (== due (:beat line))) (:writers line) {})
          writer (select-keys (:scheduled run) [:event-id :source])
          key (destination-key destination)
          end (when (human-source? (:source writer)) (ending-destination key))]
      (assoc-in model [:event-subscribers :line]
                {:beat due :writers (cond-> (assoc writers key writer)
                                      end (assoc end writer))}))))

(defn- human-through
  "The beat a human's scheduled ramp ends, for the hold it starts: the
  transport beat plus its span. A millisecond span converts at the transport
  tempo now. nil for a set, which is released when it lands."
  [model action]
  (when (= :param/ramp (:op action))
    (let [beat (get-in model [:transport :beat] 0)
          [unit amount] (first (:over action))]
      (if (= :ms unit)
        (let [bpm (get-in model [:transport :bpm])]
          (when (and (registry/finite-number? bpm) (pos? bpm)) (+ beat (/ (* amount bpm) 60000.0))))
        (+ beat (time/duration->beats (:over action) (get-in model [:transport :meter])))))))

(defn- hold-human-write
  "A human's scheduled write or ramp holds its destination against agents when
  it lands, as a direct human write does (#854): a set for the grace, a ramp
  until it ends and then for the grace."
  [model run destination]
  (let [poster (get-in run [:scheduled :source])]
    (if (and destination (:scheduled run) (holds/starts-hold? poster (human-source? poster)))
      (holds/touch model [destination] poster nil (human-through model (get (:steps run) (:index run))))
      model)))

(defn- guarded
  "Perform one target write through perform!, unless the run yields that
  destination. A yield is kept in ::yields for the run's outcome; an accepted
  write is noted on its line, and a human's starts a hold. An agent's write
  that would end, release or replace a held instance (an instance end, a macro
  stop, a lighting scene relaunch) stands down too, leaving the model as it was."
  [model run destination perform!]
  (let [agent? (and (:scheduled run) (agent-source? (get-in run [:scheduled :source])))
        model (cond-> model agent? (update-in [::yields :targets] (fnil inc 0)))]
    (if-let [yielded (yield model run destination)]
      (update-in model [::yields :entries] (fnil conj []) yielded)
      (let [before (get-in model [:event-subscribers :last-error])
            performed (perform! model)
            ;; A binding an agent saved stands down like the agent's own scheduled step (#901).
            ended (when (or agent? (:owner run)) (holds/ended-held-instance model performed (:due-beat run)))]
        (cond
          ended (update-in model [::yields :entries] (fnil conj [])
                           (cond-> {:reason :human-held :destination (:destination ended)}
                             (:source ended) (assoc :held-by (:source ended))))
          (not (identical? before (get-in performed [:event-subscribers :last-error]))) performed
          (not (identical? (get-in model [::yields :entries]) (get-in performed [::yields :entries]))) performed
          :else (-> performed (note-writer run destination) (hold-human-write run destination)))))))

(defn- charge-retarget [before after run destination op host]
  (if (and (= :param (:target destination)) (:scheduled run) (agent-source? (run-source run))
           (or (= :param/ramp op) (parameter-retarget? before after destination (:parameter-motion-override? host))))
    (let [{:keys [model refusal]} (retargets/admit before after destination)]
      (if refusal
        (-> (retargets/record-refusal before (run-source run))
            (update-in [::yields :entries] (fnil conj []) (assoc refusal :reason :rate-limited)))
        model))
    after))

(defn- command-base [model run now]
  {:show-id (:show-id model) :epoch (:epoch model) :time-ms now :source (run-source run)})

(defn- command-id [model run n]
  (if (:scheduled run)
    (str "sched/" (:epoch model) "/" (:id run) "/" n)
    (str "sub/" (:epoch model) "/" (:id run) "/" (:index run) "/" n)))

(defn- apply-step
  "Admit one step command. A destination names the ramp an accepted write
  replaces; a rejected write leaves that ramp running. A ramp on it that has
  already reached its end completes first, before the write lands."
  ([model run base cmd-id cmd] (apply-step model run base cmd-id cmd nil nil))
  ([model run base cmd-id cmd destination] (apply-step model run base cmd-id cmd destination nil))
  ([model run base cmd-id cmd destination host]
   (let [now (:time-ms base)
         model (cond-> model destination (complete-finished destination (:due-beat run) now))
         cmd (merge base cmd {:command-id cmd-id})
         result (submit-command model cmd host)
         result (cond-> result
                  (and destination (= :accepted (get-in result [:ack :status])))
                  (update :model supersede destination (run-event-id run) now))
         ;; A scheduled agent step or macro may not raise a bound budget limit,
         ;; nor cut short an operator's ramp of one above its target (#901).
         result (budget-policy/guard-result model cmd result)]
     (if (= :accepted (get-in result [:ack :status]))
       (charge-retarget model (:model result) run destination (:op cmd) host)
       (report model run (get-in result [:ack :message] "Action rejected")
               (select-keys (:ack result) [:code]))))))

(defn- perform-target [model run action id base cmd-id now host]
  (let [destination (when (#{:param :opacity} (destination-target action))
                      (cond-> {:target (destination-target action) :instance-id id}
                        (= :param (destination-target action)) (assoc :param (:param action))))]
    (guarded model run (hold-destination action id)
             (fn [model]
               (if (= :param/ramp (:op action))
                 (try (charge-retarget model (start-ramp model run action destination now) run destination (:op action) host)
                      (catch clojure.lang.ExceptionInfo error
                        (report model run (.getMessage error) (select-keys (ex-data error) [:code]))))
                 (apply-step model run base cmd-id (command action id) destination host))))))

(defn- select-and-perform [model run action now budget host]
  (let [seed (get-in model [:event-subscribers :seed])
        human? (human-source? (run-source run))
        [seed targets] (if (:targets run) [seed (:targets run)]
                         (chosen seed (candidates model action {:exact? human?}) (get-in action [:select :pick])))
        offset (:offset run 0) stop (min (count targets) (+ offset budget))
        base (command-base model run now)
        model (reduce (fn [model n]
                        (let [id (nth targets n)]
                          ;; Checked again when due: a non-human poster never acts on a protected instance.
                          (if (and (not human?) (instance-target? action) (protected-instance? model id))
                            (report model run "Scene and show-control instances stay with the operator")
                            (perform-target model run action id base (command-id model run n) now host))))
                      (assoc-in model [:event-subscribers :seed] seed) (range offset stop))
        model (if (and (:scheduled run) (empty? targets))
                (report model run (if (and (not human?) (some #(protected-instance? model %) (get-in action [:select :ids])))
                                    "Scene and show-control instances stay with the operator"
                                    "No current target matches this scheduled action"))
                model)]
    [model (when (< stop (count targets)) (assoc run :targets targets :offset stop))
     (- budget (max 1 (- stop offset)))]))

(defn- perform-global [model run action now host]
  (let [base (command-base model run now)
        cmd-id (command-id model run 0)
        target (destination-target action)
        value (:value action)]
    (case (:op action)
      ;; The owner's handler commits it before the planner decides on this frame.
      :auto/configure (apply-step model run base cmd-id
                                  (cond-> {:op :auto/configure :request (:request action)}
                                    (:capture-auto-turns? host)
                                    (assoc ::auto-post (select-keys (:scheduled run) [:command-id :event-id])))
                                  nil host)
      :blackout/set (apply-step model run base cmd-id {:op :blackout/set :value value})
      ;; Macros run as owner commands with the poster's source in the receipt.
      ;; A macro stop or restart can release held instances: guarded stands an agent's down.
      (:macro/run :macro/stop) (guarded model run nil
                                        #(apply-step % run base cmd-id {:op (:op action) :macro-id (:macro-id action)}))
      :param/ramp (guarded model run (hold-destination action nil)
                           #(start-ramp % run action (cond-> {:target target}
                                                       (= :variable target) (assoc :variable (:variable action))) now))
      (:master/set :param/set :variable/set)
      (case target
        :master (apply-step model run base cmd-id {:op :master/set :value value} {:target :master})
        :variable (guarded model run (hold-destination action nil)
                           #(apply-step % run base cmd-id {:op :variable/set :variable (:variable action) :value value}
                                        {:target :variable :variable (:variable action)}))))))

(defn- perform [model run action now budget host]
  (cond
    (= :lighting/scene (:op action))
    [(try
       (let [{:keys [event subscriber index]} run
             {:keys [event-path gate scene]} action
             target (when event-path (get-in event event-path))
             request (if event-path (assoc scene :target target) scene)
             {:keys [path above below]} gate
             value (when path (get-in event path))
             latch [:extensions ::lighting-gates [subscriber index (:group-id scene)]]
             armed? (not (true? (get-in model latch)))
             ;; An agent's scheduled scene may not shrink a budgeted group.
             ;; A relaunched scene replaces its instance: guarded stands an agent's down on a held one.
             apply! #(guarded model run nil
                              (fn [m] (budget-policy/admit-scene m (lighting-scenes/apply-request m request now) (policy-source run))))]
         (cond
           (and event-path (not (registry/finite-number? target))) model
           (nil? gate) (apply!)
           (not (registry/finite-number? value)) model
           ;; A budget refusal waits for the rearm like an applied crossing, so
           ;; it reports once per crossing, not on every energy event. Other
           ;; failures (a missing group mid-edit) retry on the next event.
           (and armed? (>= value above))
           (try (assoc-in (apply!) latch true)
                (catch clojure.lang.ExceptionInfo error
                  (if (= :agent-budget-loosening (:code (ex-data error)))
                    (assoc-in (report model run (.getMessage error) (error-details error)) latch true)
                    (throw error))))
           (<= value below) (assoc-in model latch false)
           :else model))
       (catch clojure.lang.ExceptionInfo error (report model run (.getMessage error) (error-details error))))
     nil (dec budget)]

    (or (contains? action :select) (#{:cue/launch :effect/launch} (:op action)) (instance-ops (:op action)))
    (select-and-perform model run action now budget host)

    :else [(perform-global model run action now host) nil (dec budget)]))

(defn- following [run meter]
  (let [i (inc (:index run))]
    (when-let [step (get (:steps run) i)]
      (let [origin (get-in run [:event :time :beat] (:due-beat run))
            [due anchor] (step-due step (:due-beat run) origin meter)]
        (cond-> (-> run (assoc :index i :due-beat due) (dissoc :waiting? :targets :offset :anchor :yields))
          (= :absolute anchor) (assoc :anchor anchor))))))

(defn callback-token [model run] [(:epoch model) (:id run) (:index run)])

(defn- callback-result [model run result]
  (let [edits (:edits result)
        current (:variables model)
        conflict? (some (fn [[k {:keys [before]}]] (not= (find current k) before)) edits)]
    (if-let [message (or (:error result) (when conflict? "A show variable changed while the callback was running"))]
      [(report model run message (:diagnostic result)) run]
      [(reduce-kv (fn [m k {:keys [after]}]
                    (cue-variables/written
                     (if after (assoc-in m [:variables k] (val after)) (update m :variables dissoc k)) k))
                  model edits)
       (let [n (inc (:index run))]
         (update run :steps #(into (subvec % 0 n) (concat (:actions result) (subvec % n)))))])))

(defn- run-entry
  "An outcome for recent at the committing frame's (or command's) time now."
  [model run status extra now]
  (let [action (get (:steps run) (:index run))
        scheduled (:scheduled run)]
    (merge (cond-> {:event-id (run-event-id run) :posting-id (:id run) :op (:op action) :category (get categories (:op action))
                    :status status :due-beat (double (:due-beat run))
                    :at-beat (double (get-in model [:transport :beat] 0)) :time-ms now
                    :source (if scheduled (:source scheduled) (run-source run))}
             (:label scheduled) (assoc :label (:label scheduled))
             (:intent scheduled) (assoc :intent (:intent scheduled))
             (:group scheduled) (assoc :group (:group scheduled))
             (:on-failure scheduled) (assoc :on-failure (:on-failure scheduled))
             ;; Joins the outcome to the agent decision that posted it (#853).
             (:decision-id scheduled) (assoc :decision-id (:decision-id scheduled))
             (:timing-revision scheduled) (assoc :timing-revision (:timing-revision scheduled))
             ;; This absolute assignment stays fixed when the timeline rebases its history.
             (= :absolute (:anchor run)) (assoc :scheduled-due-beat (double (:due-beat run)))
             (:late-beats scheduled) (assoc :late? true :late-beats (:late-beats scheduled))
             (:subscriber run) (assoc :subscriber-id (:subscriber run))
             ;; Palette changes are rate-limited per phrase (#831), fired ones included.
             (and (= :auto/configure (:op action)) (some? (get-in action [:request :randomize :palette])))
             (assoc :palette? true))
           extra)))

(defn- mood-action?
  "An auto change agents are limited on (#831): one that starts or
  reconfigures auto. A request without :enabled? true stops auto (as the
  show reads it), which is standing down, never limited."
  [action]
  (and (= :auto/configure (:op action)) (true? (get-in action [:request :enabled?]))))

(defn- palette-action? [action]
  (and (mood-action? action) (some? (get-in action [:request :randomize :palette]))))

(defn- record-fired
  "Record a scheduled run's outcome. An agent run whose every target yielded
  (yields, from guarded) records :cancelled with the first yield's reason; one
  that yielded some targets fires and lists them under :yielded."
  [model before run now yields]
  (if (:scheduled run)
    (let [error (get-in model [:event-subscribers :last-error])
          entries (:entries yields)
          action (get (:steps run) (:index run))
          entry (cond
                  (and (identical? error before) (seq entries) (= (count entries) (:targets yields)))
                  (let [entry (first entries)]
                    (run-entry model run :cancelled
                               (cond-> entry (not= :rate-limited (:reason entry)) (dissoc :destination)) now))

                  :else
                  (run-entry model run (if (identical? error before) :fired :rejected)
                             (cond-> nil
                               (not (identical? error before)) (merge (select-keys error [:message :code]))
                               (seq entries) (assoc :yielded entries))
                             now))]
      (cond-> (remember model entry)
        ;; Kept apart from recent, which a busy schedule turns over within a phrase.
        (and (= :fired (:status entry)) (mood-action? action))
        (event-limits/record-change (:source entry) (:due-beat entry) (palette-action? action))))
    model))

(def ^:private guard-ops #{:lt :lte :gt :gte :eq :ne})

(defn- guard-holds? [{:keys [op value]} observed]
  (let [numbers? (and (number? observed) (number? value))]
    (case op
      :eq (if numbers? (== observed value) (= observed value))
      :ne (if numbers? (not (== observed value)) (not= observed value))
      :lt (and numbers? (< observed value))
      :lte (and numbers? (<= observed value))
      :gt (and numbers? (> observed value))
      :gte (and numbers? (>= observed value))
      ;; A restored guard with an unknown comparison fails rather than throws.
      false)))

(def ^:private stale-audio-ms
  "Analyser energy older than this no longer stands for the music, as
  parameter sources, the timeline and agent observations read it."
  2000.0)

(defn- guard-value [model var now]
  (let [value (get-in model [:variables var])
        features-ms (get-in model [:variables :audio :features :time-ms])]
    (when-not (and (= :audio/energy var)
                   (or (not (registry/finite-number? features-ms)) (> (- now features-ms) stale-audio-ms)))
      value)))

(def ^:private watched-events
  "Event types a guard can require not to have committed since its post: the
  model history that records them, newest last, and whether only entries on
  the current transport clock count (section boundaries are clock positions)."
  {:audio/section-change {:path [:variables :audio :sections] :clock? true}
   :audio/breakdown-start {:path [:variables :audio :breakdowns]}
   :audio/breakdown-end {:path [:variables :audio :breakdowns]}})

(defn- mark-of [entry] (select-keys entry [:type :boundary-beat :confirmed-at-beat :sequence :time-ms :clock-source :clock-epoch]))

(defn- event-mark
  "The newest recorded event of type, to find later what committed after it.
  The histories only append."
  [model type]
  (some-> (peek (get-in model (:path (watched-events type)))) mark-of))

(defn- events-since
  "Events of type recorded after mark; for a clock history only those on the
  current transport clock (as the timeline shows section changes). A mark
  that has left the bounded history counts every entry as newer."
  [model type mark]
  (let [{:keys [path clock?]} (watched-events type)
        history (vec (get-in model path))
        {:keys [source source-epoch]} (:transport model)
        ;; Nothing recorded since the post: the common case, without a scan.
        newer (if (and (seq history) (= mark (mark-of (peek history))))
                []
                (subvec history (inc (.lastIndexOf ^java.util.List (mapv mark-of history) mark))))]
    (filter #(and (or (nil? (:type %)) (= type (:type %)))
                  (or (not clock?) (and (= (:clock-source %) (or source :manual)) (= (:clock-epoch %) source-epoch))))
            newer)))

(defn- guard-failure
  "The first predicate of a run's guard that fails, as {:predicate index
  :observed value}, or nil when all hold. {:var :op :value} compares a show
  variable: a missing one, or analyser energy gone stale, fails every
  comparison but :ne. {:no-event type} fails once an event of that type
  committed after the post (scheduled :event-marks). since, when given,
  answers (events-since model type mark), shared by one pass's runs. Before
  the event is due (a continuous check), human-idle predicates and variables
  with no current value (unset, or stale analyser energy) are left for later:
  they can only be judged on the frame that fires. {:budget {:max-lit n}}
  fails when forecast (no arguments) bounds the lit heads after the launch
  above n, or gives no bound; it is judged only when due."
  ([model now scheduled] (guard-failure model now scheduled (partial events-since model) true (constantly nil)))
  ([model now {:keys [guard event-marks]} since due? forecast]
  (first (keep-indexed (fn [i {:keys [var no-event human-idle budget] :as predicate}]
                         (cond
                           (and (or human-idle budget) (not due?)) nil
                           budget
                           (let [lit (forecast)]
                             (when-not (and (number? lit) (number? (:max-lit budget)) (<= lit (:max-lit budget)))
                               {:predicate i :observed (if (number? lit) {:lit lit} :unavailable)}))
                           human-idle
                           (let [idle (holds/idle-for model human-idle)
                                 needed (:for-beats predicate)]
                             (when-not (and idle (>= idle needed))
                               {:predicate i :observed (if idle {:idle-beats (if (Double/isInfinite idle) idle (double idle))} :touched)}))
                           no-event
                           (when-let [change (first (since no-event (get event-marks no-event)))]
                             {:predicate i :observed (select-keys change [:type :boundary-beat :confirmed-at-beat :sequence])})
                           :else
                           (let [observed (guard-value model var now)]
                             (when-not (or (guard-holds? predicate observed) (and (nil? observed) (not due?)))
                               (cond-> {:predicate i} (registry/data? observed) (assoc :observed observed))))))
                       guard))))

(defn- idle-destination
  "A human-idle guard's destination in the shape holds key on, from JSON or EDN."
  [destination]
  (when (map? destination)
    (let [target (textual-keyword (:target destination))]
      (case target
        :variable {:target :variable :variable (textual-keyword (:variable destination))}
        :opacity {:target :opacity :instance-id (:instance-id destination)}
        :param {:target :param :instance-id (:instance-id destination) :param (textual-keyword (:param destination))}
        nil))))

(defn- idle-guard? [model meter {:keys [human-idle for] :as p}]
  (let [d (idle-destination human-idle)]
    (and (only-keys? p #{:human-idle :for})
         (map? human-idle) (= (set (keys human-idle)) (set (keys d)))
         (#{:param :opacity :variable} (:target d))
         ;; A destination that names no running instance would read idle forever.
         (or (= :variable (:target d)) (contains? (:instances model) (:instance-id d)))
         (if (= :variable (:target d)) (keyword? (:variable d)) (some? (:instance-id d)))
         (or (not= :param (:target d)) (keyword? (:param d)))
         (map? for) (every? #{:beats :bars :phrases} (keys for)) (empty? (time/validate-duration for))
         (<= (time/duration->beats for meter) (* (:beats-per-bar (time/normalize-meter meter)) holds/idle-window-bars)))))

(defn- forecast-launches
  "The launches a budget guard forecasts for run: its own, or with a group,
  every cue or effect launch of that group (same owner) due on the same beat,
  as policy/lit-bound takes them. Other events (ramps, sets) and other
  groups' launches on the same frame are not in the forecast."
  [model runs run]
  (let [{:keys [group source]} (:scheduled run)
        members (if group
                  (filter #(and (= (:due-beat %) (:due-beat run))
                                (= group (get-in % [:scheduled :group]))
                                (= (group-owner source) (group-owner (get-in % [:scheduled :source]))))
                          runs)
                  [run])]
    (vec (for [r members
               :let [action (get (:steps r) (:index r))]
               :when (#{:cue/launch :effect/launch} (:op action))
               :let [ids (candidates model action) pick (get-in action [:select :pick] :random)]]
           {:kind (if (= :cue/launch (:op action)) :cue :effect)
            :ids (if (= :first pick) (vec (take 1 ids)) (vec ids))
            :one-of? (= :random pick) :launch (launch-options action)}))))

(defn- forecast-fn
  "A budget guard's forecast for one due run: the host's :forecast-lit (show:
  policy/lit-bound on the last committed frame) over forecast-launches, shared by
  the group's members in one pass through cache. nil when there is no host
  forecast or it fails."
  [model runs run now host cache]
  (let [{:keys [group source]} (:scheduled run)
        k (when group [group (group-owner source) (:due-beat run)])
        lit (delay (when-let [forecast (:forecast-lit host)]
                     (try (forecast model (forecast-launches model runs run) now) (catch Exception _ nil))))]
    (fn []
      (cond
        (nil? k) @lit
        (contains? @cache k) (get @cache k)
        :else (let [n @lit] (vswap! cache assoc k n) n)))))

(defn- check-guards
  "Cancel the scheduled runs whose guard fails on this frame, recording
  :cancelled with reason :guard, the failing predicate and the observed value:
  due runs, and every pending run whose guard is checked :continuous. A large
  selection's later chunks (:targets) already passed. Returns [model runs].
  Cost: tolglow.perf.guard-checks, results on #1559."
  [model runs beat now host]
  (if-not (some #(get-in % [:scheduled :guard]) runs)
    [model runs]
    (let [since (memoize (partial events-since model)) cache (volatile! {})]
      (reduce (fn [[model kept] run]
              (if-let [failure (let [due? (<= (:due-beat run) beat)]
                                 (and (or due? (= :continuous (get-in run [:scheduled :check])))
                                      (not (contains? run :targets))
                                      (get-in run [:scheduled :guard])
                                      (guard-failure model now (:scheduled run) since due? (forecast-fn model runs run now host cache))))]
                [(remember model (run-entry model run :cancelled (assoc failure :reason :guard) now)) kept]
                [model (conj kept run)]))
            [model []] runs))))

(defn- failed-group? [model run]
  (when-let [{:keys [group source]} (:scheduled run)]
    (and group (contains? (::failed-groups model) [group (group-owner source)]))))

(defn settle-groups
  "Cancel the pending members of every group a member failed in since the
  last settle (#645): a group posted with :on-failure :cancel-rest whose
  member was rejected, missed or cancelled. Each records :cancelled with
  reason :group-failed. Only the failed member's own source's events match,
  so a group ID never reaches another session's plan. now is the step's time."
  [model now]
  (if-not (seq (::failed-groups model))
    (dissoc model ::failed-groups)
    (let [{gone true kept false} (group-by #(boolean (failed-group? model %)) (get-in model [:event-subscribers :runs] []))]
      (dissoc (reduce #(remember %1 (run-entry %1 %2 :cancelled {:reason :group-failed} now))
                      (assoc-in model [:event-subscribers :runs] (vec kept)) gone)
              ::failed-groups))))

(defn- expire-groups
  "Cancel the scheduled events still pending at their group's :until
  position (#645), recording :cancelled with reason :expired."
  [model now]
  (let [beat (get-in model [:transport :beat] 0)
        expired? #(when-let [until (get-in % [:scheduled :until-beat])] (>= beat until))
        runs (get-in model [:event-subscribers :runs])]
    (if-not (some expired? runs)
      model
      (let [{gone true kept false} (group-by (comp boolean expired?) runs)]
        (reduce #(remember %1 (run-entry %1 %2 :cancelled {:reason :expired} now))
                (assoc-in model [:event-subscribers :runs] (vec kept)) gone)))))

(defn- merge-yields [a b]
  (when (or a b)
    {:targets (+ (:targets a 0) (:targets b 0)) :entries (into (vec (:entries a)) (:entries b))}))

(defn- exact-instance-selector [{:keys [instances registry]}]
  ;; :select :ids matches instance, cue and effect IDs. Include aliases on
  ;; running instances as well as definitions that a due launch can use.
  (let [{:keys [cues effects]} registry
        active-aliases (delay (into #{} (mapcat (juxt :cue-id (comp :id :definition))) (vals instances)))]
    (fn [id]
      (and (contains? instances id)
           (not (or (contains? cues id) (contains? effects id) (contains? @active-aliases id)))))))

(defn- write-line
  "A scheduled write's beat and destination. A selection can overlap any
  instance on this destination. An exact single instance has its own slot."
  [{:keys [steps index due-beat]} exact-instance?]
  (let [action (get steps index)
        ids (get-in action [:select :ids])
        id (first ids)]
    (when-let [destination (hold-destination action nil)]
      [[(double due-beat) (dissoc destination :instance-id)]
       (when (and (= 1 (count ids)) (exact-instance? id)) id)])))

(defn- add-human-write [lines line instance-id id]
  (-> lines
      (update-in [line :last-human] (fnil max 0) id)
      (update-in [line :humans instance-id] (fnil max 0) id)))

(defn- precedence-lines [runs beat exact-instance?]
  (reduce (fn [lines {:keys [id due-beat scheduled] :as run}]
            (if-let [[[_ destination :as line] instance-id] (when (and scheduled (<= due-beat beat))
                                                              (write-line run exact-instance?))]
              (let [source (:source scheduled)]
                (cond
                  (human-source? source)
                  (let [lines (add-human-write lines line instance-id id)]
                    (if-let [end (ending-destination destination)]
                      (add-human-write lines [(first line) end] instance-id id)
                      lines))
                  (and (nil? instance-id) (not= :variable (:target destination)) (agent-source? source))
                  (assoc-in lines [line :agent-selection?] true)
                  :else lines))
              lines))
          {} runs))

(defn- ordered-runs
  "Keep due-beat and admission order, deferring an agent write behind pending
  human writes to the same destination and beat. An agent with a selection
  can overlap multiple exact writes. Sharing their barrier keeps their
  original admission order for every target. The agenda is bounded, and the
  order keys are computed once before the existing sort."
  [model beat]
  (let [runs (get-in model [:event-subscribers :runs])
        human-write? (fn [{:keys [steps index due-beat scheduled]}]
                       (and (<= due-beat beat) (human-source? (:source scheduled))
                            (hold-destination (get steps index) nil)))]
    (if-not (some human-write? runs)
      (sort-by (juxt :due-beat :id) runs)
      (let [exact-instance? (exact-instance-selector model)
            lines (precedence-lines runs beat exact-instance?)]
        (->> runs
             (map (fn [{:keys [id due-beat scheduled] :as run}]
                    (let [[line instance-id] (when (and (<= due-beat beat) (agent-source? (:source scheduled)))
                                               (write-line run exact-instance?))
                          {:keys [last-human humans agent-selection?]} (get lines line)
                          barrier (if agent-selection? (or last-human 0)
                                      (max (get humans nil 0) (get humans instance-id 0)))]
                      [[due-beat (max id barrier) (if (> barrier id) id 0)] run])))
             (sort-by first)
             (map second))))))

(defn- launch-slots
  "The maximum launches a scheduled agent action can issue. A selector's
  fixture scope does not change the number of cue or effect launches."
  [{:keys [scheduled steps index targets offset]}]
  (let [{:keys [op select]} (get steps index)]
    (when (and scheduled (launch-ops op) (agent-source? (:source scheduled)))
      (cond
        targets (- (count targets) offset)
        (not= :all (:pick select)) 1
        (:ids select) (max 1 (count (distinct (:ids select))))
        :else :unbounded))))

(defn- unknown-launch-line? [counts evicted-through beat]
  (and (some? evicted-through) (<= beat evicted-through) (not (contains? counts beat))))

(defn- reserve-launch [counts evicted-through limit run]
  (let [slots (launch-slots run)]
    (cond
      (nil? slots) counts
      (= :unbounded slots) nil
      :else (let [beat (double (:due-beat run)) used (+' (get counts beat 0) slots)]
              (when (and (<= used limit) (not (unknown-launch-line? counts evicted-through beat)))
                (assoc counts beat used))))))

(defn- budget-refusal [run]
  {:event-id (run-event-id run) :due-beat (double (:due-beat run)) :reason :over-budget})

(defn- record-budget-refusal [model run stage now]
  (remember model (run-entry model run :rejected {:reason :over-budget :stage stage} now)))

(defn- ready-launches
  "Recheck due reservations after clock changes or when loading a queue that
  already exceeds the limit. Drop excess before the shared action allowance."
  [model runs beat now limit]
  (if limit
    (let [evicted-through (get-in model [:event-subscribers :launch-lines-evicted-through])
          [_ refused] (reduce (fn [[counts refused :as agenda] run]
                                (let [reserved (reserve-launch counts evicted-through limit run)]
                                  (cond
                                    (nil? reserved) [counts (conj refused run)]
                                    (identical? counts reserved) agenda
                                    :else [reserved refused])))
                              [(get-in model [:event-subscribers :launch-lines] {}) []]
                              (take-while #(<= (:due-beat %) beat) runs))]
      (if (seq refused)
        [(reduce #(record-budget-refusal %1 %2 :playback now) model refused)
         (remove (comp (into #{} (map :id) refused) :id) runs)]
        [model runs]))
    [model runs]))

(defn- finish-agenda [model runs counts beat]
  (let [model (assoc-in model [:event-subscribers :runs] runs)]
    (if (identical? counts (get-in model [:event-subscribers :launch-lines]))
      model
      (let [protected-lines (into #{(double beat)} (comp (filter launch-slots) (map (comp double :due-beat))) runs)
            ;; Keep exact counts on the current line and on unfinished lines,
            ;; including an overdue selection split by the action allowance.
            recent (filter (fn [[due _]] (and (>= due (- beat phase-tolerance 1.0e-9))
                                             (not (protected-lines due)))) counts)
            kept (into (select-keys counts protected-lines) (take-last scheduled-limit (sort-by key recent)))
            evicted (when (< (count kept) (count counts)) (remove #(contains? kept %) (keys counts)))]
        (update model :event-subscribers
                (fn [s]
                  (cond-> (assoc s :launch-lines kept)
                    ;; A continuous correction can revisit a discarded beat.
                    ;; A missing exact count there cannot grant fresh capacity.
                    (seq evicted) (update :launch-lines-evicted-through
                                          #(reduce max (or % (first evicted)) evicted)))))))))

(defn- advance-runs [model now results host]
  (if-not (seq (get-in model [:event-subscribers :runs])) model
    (let [meter (get-in model [:transport :meter]) beat (get-in model [:transport :beat])
          runs (ordered-runs model beat)
          ;; Guards read the frame after its commands, before anything due fires
          ;; or takes a launch slot (#645).
          [model runs] (check-guards model runs beat now host)
          limit (when (some-> (first runs) :due-beat (<= beat)) (launch-budget/configured-limit model))
          [model runs] (ready-launches model runs beat now limit)]
      (loop [model model pending (seq runs) keep-runs [] budget 128
             counts (get-in model [:event-subscribers :launch-lines])]
        (if-let [run (first pending)]
          (let [action (get (:steps run) (:index run))
                callback? (= :callback (:op action))
                result (when callback? (get results (callback-token model run)))]
            (cond
              (zero? budget) (finish-agenda model (into keep-runs pending) counts beat)
              (> (:due-beat run) beat) (recur model (next pending) (conj keep-runs run) budget counts)
              ;; A member of this group failed earlier in this cycle (#645).
              (failed-group? model run)
              (recur (remember model (run-entry model run :cancelled {:reason :group-failed} now))
                     (next pending) keep-runs budget counts)
              (and callback? (nil? result))
              (recur model (next pending) (conj keep-runs (assoc run :waiting? true)) budget counts)
              :else
              (let [before (get-in model [:event-subscribers :last-error])
                    [model next-run remaining remainder?]
                    (try
                      ;; A suggestion whose session or window has passed since it was posted (#670).
                      (when-let [refused (some->> (get-in run [:scheduled :suggestion]) (suggestion/refusal model))]
                        (throw (ex-info (:message refused) {:code suggestion/code})))
                      (if callback?
                        (let [[model updated] (callback-result model run result)] [model (following updated meter) (dec budget) false])
                        (let [[model remainder budget] (perform model run action now budget host)]
                          [model (or remainder (following run meter)) budget (some? remainder)]))
                      (catch Throwable error
                        [(report model run (.getMessage error) (error-details error)) nil (dec budget) false]))
                    ;; A large selection fires over several cycles; its yields travel with
                    ;; the remainder so the outcome counts every target.
                    yields (merge-yields (:yields run) (::yields model))
                    model (dissoc model ::yields)
                    next-run (if (and remainder? yields) (assoc next-run :yields yields) next-run)
                    model (if remainder? model (record-fired model before run now yields))
                    counts (if (and limit (launch-slots run))
                             (update counts (double (:due-beat run)) (fnil +' 0) (- budget remaining))
                             counts)]
                (recur model (if next-run (cons next-run (next pending)) (next pending)) keep-runs remaining counts))))
          (finish-agenda model keep-runs counts beat))))))

(defn advance
  "Apply up to 128 commands per cycle, then settle ramp lifecycles. A large
  :all selection keeps its exact candidate list and cursor across ticks. Other
  runs can progress during a callback. Runs fire in due-beat order, with human
  writes taking precedence over agent writes on the same destination and beat.
  host maps a host operation (host-operations) to the
  owner's [model command] handler; without one such a step is rejected."
  ([model now results] (advance model now results nil))
  ([model now results host]
   (-> (advance-runs model now results host) (expire-groups now) (settle-groups now)
       (advance-ramps now) holds/expire)))

;; Scheduling commands -----------------------------------------------------

(defn- portable-source [source]
  (if (map? source)
    ;; :actor attributes an orchestrator session's post to the subagent or profile behind it
    ;; (#854): text of at most 128 characters, from any source; anything else is dropped.
    (let [{:keys [actor]} source]
      (cond-> (select-keys source [:adapter :session-id :type :device-id :operator-id :bridge-id :run-id :origin :requested-by])
        (and (string? actor) (not (str/blank? actor)) (<= (count actor) 128)) (assoc :actor actor)))
    source))

(defn- registry-key [entries id]
  ;; JSON keyword normalization must still address string-keyed definitions.
  (if (contains? entries id) id
      (some #(when (= (if (keyword? id) (subs (str id) 1) (str id)) (if (keyword? %) (subs (str %) 1) (str %))) %)
            (keys entries))))

(defn resolve-references
  "Resolve authored cue and effect selector IDs as schedule admission does."
  [model action]
  (let [entries (case (:op action) :cue/launch (get-in model [:registry :cues])
                      :effect/launch (get-in model [:registry :effects]) nil)]
    (if (and entries (get-in action [:select :ids]))
      (update-in action [:select :ids]
                 (partial mapv #(or (registry-key entries %)
                                    (throw (ex-info (str "Unknown " (name (namespace (:op action))) " " %) {:id %})))))
      action)))

(defn- macro-key [model id]
  (registry-key (:compositions model) id))

(defn- check-references [model action]
  (let [{:keys [op select]} action
        ids (:ids select)]
    (when (#{:macro/run :macro/stop} op)
      (check (macro-key model (:macro-id action)) "Unknown macro" {:macro-id (:macro-id action)}))
    ;; Exact running instance IDs are checked now; cue/effect selectors resolve when due.
    (when (= :param (destination-target action))
      (doseq [id ids :let [instance (get-in model [:instances id])] :when instance
              :let [schema (get-in instance [:definition :params (:param action)])
                    value (if (= :param/ramp op) (:to action) (:value action))]]
        (check schema "Unknown parameter on that instance" {:instance-id id :param (:param action)})
        (check (params/valid-value? schema value) "Value does not satisfy the parameter type"
               {:instance-id id :param (:param action)})
        (when (= :param/ramp op)
          (check (rampable-types (:type schema)) "This parameter type cannot ramp; use :param/set"
                 {:instance-id id :param (:param action)}))))))

(defn- check-authority [source action]
  ;; Human master and blackout stay authoritative over agent plans.
  (check (not (and (agent-source? source)
                   (or (#{:master/set :blackout/set} (:op action))
                       (= :master (destination-target action)))))
         "Human master and blackout stay authoritative: agents cannot schedule master or blackout changes"
         {:op (:op action) :control/error :human-authority}))

(defn- check-protected [model source action]
  ;; Scene-owner and show-control instances stay with the human operator.
  (when (and (not (human-source? source)) (instance-target? action))
    (doseq [id (get-in action [:select :ids])]
      (check (not (protected-instance? model id))
             "Scene and show-control instances stay with the operator"
             {:instance-id id :control/error :operator-protected}))))

(defn- scheduled-ids
  "IDs that cannot be reused: pending events, running ramps and recent outcomes."
  [s]
  (-> (set (keep #(get-in % [:scheduled :event-id]) (:runs s)))
      (into (map :event-id) (:ramps s))
      (into (map :event-id) (:recent s))))

(defn- position-text [at] (pr-str at))

(defn intent-tag?
  "An intent tag (#645): lowercase, up to 48 characters, starting with a
  letter or digit, then letters, digits and : _ . / -, such as section:c."
  [tag]
  (and (string? tag) (<= 1 (count tag) 48) (boolean (re-matches #"[a-z0-9][a-z0-9:_./-]*" tag))))

(defn- tag-text
  "JSON normalization reads an :intent as a keyword; a tag is text."
  [tag]
  (if (keyword? tag) (subs (str tag) 1) tag))

(defn- group-id? [group]
  (and (string? group) (<= 1 (count group) 256) (not (str/blank? group))))

(defn- prepare-event [model command beat meter index event]
  (try
    (check (map? event) "An event must be a map" {})
    (let [id (id-text (or (:id event) (str (:command-id command) "/" index)))
          label (:label event)
          intent (let [i (:intent event)] (cond (and (sequential? i) (empty? i)) nil (sequential? i) (mapv tag-text i) (some? i) i))
          group (id-text (:group event))
          on-failure (let [f (:on-failure event)] (cond (keyword? f) f (string? f) (keyword f) :else f))
          until (:until event)
          guard (:guard event)
          check-mode (let [c (:check event)] (cond (keyword? c) c (string? c) (keyword c) :else c))
          rank (:rank event)
          optional (:optional event)
          late (:late-beats event)
          action (->> (validate-action (normalize-action (dissoc event :id :label :intent :group :on-failure :until :guard
                                                                 :check :rank :optional :late-beats)))
                      (resolve-references model))]
      (check (identifier? id) "Event ID must be a keyword or nonblank string" {})
      (check (or (nil? label) (and (string? label) (<= (count label) 128))) "Label must be text up to 128 characters" {})
      (check (or (nil? intent) (and (vector? intent) (<= 1 (count intent) 4) (every? intent-tag? intent)))
             "Intent is a list of one to four lowercase tags, such as build or section:c" {})
      (check (or (nil? group) (group-id? group)) "Group must be text up to 256 characters" {})
      (check (contains? #{nil :continue :cancel-rest} on-failure) "On failure is continue or cancel-rest" {})
      ;; Arbitration reads rank and optional; a posted event only carries them.
      (check (or (nil? rank) (and (integer? rank) (<= -8 rank 8))) "Rank is a whole number from -8 to 8" {})
      (check (or (nil? optional) (boolean? optional)) "Optional is true or false" {})
      (check (contains? #{nil :due :continuous} check-mode) "Check is due or continuous" {})
      (check (or (not= :continuous check-mode) guard) "A continuous check needs a guard" {})
      (check (or (not= :cancel-rest on-failure) group) "On failure cancel-rest needs a group to cancel the rest of" {})
      (check (or (nil? until) (and (map? until) (seq until) (only-keys? until #{:beat :bar :phrase})
                                   (every? #(and (registry/finite-number? %) (not (neg? %))) (vals until))))
             "Until is a position such as {:bar 40}" {})
      (check (or (nil? guard)
                 (and (vector? guard) (<= 1 (count guard) 4)
                      (every? (fn [{:keys [var op value no-event] :as p}]
                                (cond
                                  (and (map? p) (contains? p :human-idle)) (idle-guard? model meter p)
                                  (and (map? p) (contains? p :budget))
                                  (let [{:keys [max-lit] :as b} (:budget p)]
                                    (and (only-keys? p #{:budget}) (map? b) (only-keys? b #{:max-lit})
                                         (nat-int? max-lit) (<= max-lit 4096)))
                                  (and (map? p) (contains? p :no-event))
                                  (and (only-keys? p #{:no-event})
                                       (contains? watched-events (cond-> no-event (string? no-event) keyword)))
                                  :else
                                  (and (map? p) (only-keys? p #{:var :op :value})
                                       (or (keyword? var) (and (string? var) (<= 1 (count var) 128)))
                                       (guard-ops (cond-> op (string? op) keyword))
                                       (or (number? value) (string? value) (boolean? value))
                                       (or (#{:eq :ne "eq" "ne"} op) (registry/finite-number? value)))))
                              guard)))
             (str "A guard is one to four predicates: {:var :op :value} (lt, lte, gt and gte compare numbers), "
                  "{:human-idle destination :for duration} (at most " holds/idle-window-bars " bars), {:budget {:max-lit n}} or {:no-event type}, type one of "
                  (str/join ", " (map #(subs (str %) 1) (keys watched-events))))
             {})
      (check (not= :callback (:op action)) "Scheduled events use built-in actions; register middleware as a subscriber" {})
      (check (or (nil? late) (and (= :auto/configure (:op action)) (registry/finite-number? late) (pos? late)))
             "Only an auto configure that arrived after its line carries :late-beats" {})
      (check-authority (:source command) action)
      (check-protected model (:source command) action)
      (check-references model action)
      (let [[due anchor] (step-due action beat beat meter)
            until-beat (some-> until (position-beat meter))]
        (check-held model (:source command) action due)
        (check (or (nil? until-beat) (< due until-beat))
               (str "Event is due at beat " (double due) ", at or after its group expires (until " (position-text until) ", beat " until-beat ")")
               {:due-beat due :until-beat until-beat})
        (check (or (not (contains? action :at)) (>= due beat))
               (str "Position " (position-text (:at action)) " (beat " (double due) ") has already passed; the transport is at beat "
                    (double beat) ". Positions are zero-based: {:bar 0} is the first bar.")
               {:due-beat due :beat beat})
        {:id id :label label :intent (some-> intent distinct vec) :group group
         :on-failure (when (= :cancel-rest on-failure) on-failure) :until-beat until-beat
         :rank (when (and rank (not (zero? rank))) (long rank)) :optional (true? optional)
         :check (when (= :continuous check-mode) check-mode)
         :guard (some->> guard (mapv (fn [{:keys [var op value no-event] :as p}]
                                       (cond
                                         (contains? p :human-idle) {:human-idle (idle-destination (:human-idle p))
                                                                    :for-beats (double (time/duration->beats (:for p) meter))}
                                         (contains? p :budget) {:budget {:max-lit (get-in p [:budget :max-lit])}}
                                         (and (map? p) (contains? p :no-event))
                                         {:no-event (cond-> no-event (string? no-event) keyword)}
                                         :else
                                         {:var (if (string? var) (keyword var) var) :op (keyword op) :value value}))))
         :action action :due due :anchor anchor :late late}))
    (catch clojure.lang.ExceptionInfo error
      (throw (ex-info (str "Event " index ": " (.getMessage error))
                      (cond-> {:index index :errors [(cond-> {:path [:events index] :message (.getMessage error)}
                                                       (:control/error (ex-data error)) (assoc :code (:control/error (ex-data error))))]}
                        ;; A named refusal (#853) keeps its code on the whole command.
                        (:control/error (ex-data error)) (assoc :control/error (:control/error (ex-data error)))
                        (= :human-held (:reason (ex-data error))) (merge (ex-data error))))))))

(defn- pending-launch-counts [model runs beats evicted-through]
  (reduce (fn [counts run]
            (let [beat (double (:due-beat run))
                  slots (when (beats beat) (launch-slots run))]
              (if (and (number? slots) (not (unknown-launch-line? counts evicted-through beat)))
                (update counts beat (fnil +' 0) slots)
                counts)))
          (select-keys (get-in model [:event-subscribers :launch-lines]) beats) runs))

(defn- posted-run [model serial source command-id beat {:keys [id label intent group on-failure until-beat guard rank optional action due anchor late] check-mode :check}]
  {:id serial :steps [action] :index 0 :due-beat due :anchor anchor
   :event {:type :schedule/posted :category :control :data {:event-id id}}
   :scheduled (cond-> {:event-id id :source source :category (get categories (:op action))
                       :command-id command-id :posted-beat (double beat)}
                label (assoc :label label)
                intent (assoc :intent intent)
                group (assoc :group group)
                on-failure (assoc :on-failure on-failure)
                until-beat (assoc :until-beat (double until-beat))
                guard (assoc :guard guard)
                check-mode (assoc :check check-mode)
                rank (assoc :rank rank)
                optional (assoc :optional true)
                ;; What each watched event history looked like at the post.
                (some :no-event guard)
                (assoc :event-marks (into {} (for [{t :no-event} guard :when t] [t (event-mark model t)])))
                late (assoc :late-beats (double late)))})

(defn- rate-limited! [refusal]
  (throw (ex-info (str "Agent event limit reached (" (name (:limit refusal)) " " (:max refusal)
                       (when (:bar refusal) (str " in bar " (inc (:bar refusal)))) ")")
                  {:control/error :rate-limited :details refusal})))

(defn- agent-mood-changes
  "[due-beat palette?] for every agent mood change pending or applied this
  phrase. A withdrawn change does not count: an agent may revise a change
  that has not happened (#831)."
  [model runs]
  (concat (for [r runs
                :let [action (get (:steps r) (:index r 0))]
                :when (and (:scheduled r) (agent-source? (get-in r [:scheduled :source])) (mood-action? action))]
            [(:due-beat r) (palette-action? action)])
          (event-limits/applied-changes model)))

(defn admit-immediate-auto
  "Charge an agent's auto request that applies now (no :at) against the mood
  and palette limits, as if posted for this beat, and record it. Returns
  {:model} or {:refusal}. Human requests and stops pass untouched."
  [model source request]
  (let [action {:op :auto/configure :request request}]
    (if-not (and (agent-source? source) (mood-action? action))
      {:model model}
      (let [due (get-in model [:transport :beat] 0)
            palette? (palette-action? action)
            changes (agent-mood-changes model (:runs (state model)))
            {:keys [refusal]} (event-limits/admit-events
                               model source (:runs (state model)) [] []
                               {:moods (cons due (map first changes))
                                :palettes (cond->> (map first (filter second changes)) palette? (cons due))
                                :new-changes [due]})]
        (if refusal
          {:refusal refusal}
          {:model (event-limits/record-change model source due palette?)})))))

(defn post
  "Validate a batch atomically, then reserve its launch slots in request order.
  Append the admitted events as one-step runs and return per-event refusals."
  [model {:keys [events source command-id] :as command}]
  (check (and (vector? events) (<= 1 (count events) batch-limit))
         (str "Post between 1 and " batch-limit " events") {})
  (let [s (state model)
        meter (get-in model [:transport :meter])
        beat (get-in model [:transport :beat] 0)
        prepared (vec (map-indexed #(prepare-event model command beat meter %1 %2) events))
        ids (mapv :id prepared)
        taken (scheduled-ids s)]
    (check (apply distinct? ids) "Event IDs must be unique within a batch" {:event-ids ids})
    (check (not-any? taken ids) "That event ID is already scheduled or recently used; choose a new ID"
           {:event-ids (filterv taken ids)})
    ;; An agent's window bounds every event it posts (#670): one outside it refuses the batch.
    (when-let [given (:suggestion command)]
      (doseq [[index {:keys [due]}] (map-indexed vector prepared)]
        (when-let [refused (suggestion/refusal model given {:due-beat due})]
          (throw (ex-info (str "Event " index ": " (:message refused))
                          {:control/error suggestion/code :details (dissoc refused :message)})))))
    (let [limit (when (and (agent-source? source) (some #(launch-ops (get-in % [:action :op])) prepared))
                  (launch-budget/configured-limit model))
          source (portable-source source)
          now (:time-ms command (:time-ms model 0))
          evicted-through (:launch-lines-evicted-through s)
          counts (when limit (pending-launch-counts model (:runs s) (into #{} (map (comp double :due)) prepared) evicted-through))
          ;; Agent allowances (#831) admit or refuse the batch as a whole;
          ;; only events the launch budget then keeps are charged.
          look? (fn [{:keys [action]}] (and (launch-ops (:op action)) (not= :one-shot (:mode (launch-options action)))))
          mood? (comp mood-action? :action)
          palette? (comp palette-action? :action)
          agent-auto (agent-mood-changes model (:runs s))
          kinds (fn [events] {:moods (concat (map :due (filter mood? events)) (map first agent-auto))
                              :palettes (concat (map :due (filter palette? events)) (map first (filter second agent-auto)))
                              :new-changes (map :due (filter mood? events))})
          {rate-limit :refusal} (event-limits/admit-events model source (:runs s) (map :due prepared)
                                                           (map :due (filter look? prepared)) (kinds prepared))
          rate-limit (or rate-limit
                         (some (fn [{:keys [action due]}]
                                 (when (#{:instance/end :instance/kill} (:op action))
                                   (event-limits/dwell-refusal model source due (get-in action [:select :ids]))))
                               prepared))
          _ (when rate-limit (rate-limited! rate-limit))
          posted (reduce (fn [{:keys [model counts] :as posted} event]
                           (let [serial (inc (get-in model [:event-subscribers :next-run]))
                                 run (cond-> (posted-run model serial source command-id beat event)
                                       ;; Checked again against the session and window when it fires.
                                       (:suggestion command) (assoc-in [:scheduled :suggestion] (:suggestion command))
                                       (::decision-id command) (assoc-in [:scheduled :decision-id] (::decision-id command)))
                                 model (assoc-in model [:event-subscribers :next-run] serial)
                                 reserved (if limit (reserve-launch counts evicted-through limit run) counts)]
                             (if (and limit (nil? reserved))
                               (-> posted
                                   (assoc :model (record-budget-refusal model run :admission now))
                                   (update :refusals conj (budget-refusal run)))
                               (-> posted
                                   (assoc :counts reserved :model (update-in model [:event-subscribers :runs] conj run))
                                   (update :event-ids conj (:id event))
                                   (update :due-beats conj (double (:due event)))))))
                         {:model (ensure-state model) :counts counts :event-ids [] :due-beats [] :refusals []}
                         prepared)
          kept (set (:event-ids posted))
          kept-events (filter #(kept (:id %)) prepared)
          posted (update posted :model #(or (:model (event-limits/admit-events % source (:runs s) (:due-beats posted)
                                                                               (map :due (filter look? kept-events))
                                                                               (kinds kept-events)))
                                            %))]
      (check (<= (+ (count (filter :scheduled (:runs s))) (count (:event-ids posted))) scheduled-limit)
             "The schedule is full" {:limit scheduled-limit})
      (cond-> (dissoc posted :counts)
        (empty? (:refusals posted)) (dissoc :refusals)))))

(defn- action-destination [action]
  (let [target (destination-target action)]
    (cond-> {:target target}
      (= :param target) (assoc :param (:param action))
      (= :variable target) (assoc :variable (:variable action)))))

(defn- destination-match? [wanted destination ids]
  (and (= (:target wanted) (:target destination))
       (or (nil? (:param wanted)) (= (:param wanted) (:param destination)))
       (or (nil? (:variable wanted)) (= (:variable wanted) (:variable destination)))
       (or (nil? (:instance-id wanted)) (= (:instance-id wanted) (:instance-id destination))
           (contains? (set ids) (:instance-id wanted)))))

(defn- same-source? [wanted actual]
  (and (map? actual) (map? wanted)
       (= (update-vals wanted id-text) (update-vals (select-keys actual (keys wanted)) id-text))))

(defn- selection-match? [{:keys [event-ids posted-by label intent group destination]}
                         {:keys [event-id source] run-label :label run-intent :intent run-group :group} dest ids]
  (and (or (nil? event-ids) (contains? (set (map id-text event-ids)) event-id))
       (or (nil? posted-by) (same-source? posted-by source))
       (or (nil? label) (= label run-label))
       (or (nil? intent) (boolean (some #{intent} run-intent)))
       (or (nil? group) (= group run-group))
       (or (nil? destination) (and dest (destination-match? destination dest ids)))))

(defn- owner?
  "Did this requester post it? Same adapter and session. A requester without
  an adapter has no identity, so it owns nothing."
  [requester posted]
  (and (map? requester) (map? posted) (some? (:adapter requester))
       (= (id-text (:adapter requester)) (id-text (:adapter posted)))
       (= (id-text (:session-id requester)) (id-text (:session-id posted)))))

(defn cancel
  "Cancel scheduled events and running ramps selected by every supplied
  criterion: :event-ids, :posted-by (a source submap), :label, :intent (one
  tag the event carries), :group or :destination.
  A human operator surface may cancel anything; any other requester (an agent,
  a reactive action) only what it posted itself. A cancelled ramp commits its
  current frame value, so its destination holds where the ramp left it."
  [model {:keys [event-ids reason source] :as request}]
  ;; A nil criterion is not a criterion: a request with none would match everything.
  (check (some #(some? (get request %)) [:event-ids :posted-by :label :intent :group :destination])
         "Cancel by event IDs, source, label, intent, group or destination" {})
  (check (or (nil? (:intent request)) (intent-tag? (tag-text (:intent request)))) "Cancel by one intent tag, such as build" {})
  (check (or (nil? event-ids) (and (vector? event-ids) (every? identifier? event-ids))) "Event IDs must be a vector" {})
  (let [criteria (cond-> (select-keys request [:event-ids :posted-by :label :intent :group :destination])
                   (keyword? (:intent request)) (update :intent tag-text)
                   (keyword? (:group request)) (update :group id-text))
        ;; JSON callers name the target, parameter and variable as text, as events do.
        textual #(cond-> % (contains? % :target) (update :target textual-keyword)
                   (contains? % :param) (update :param textual-keyword)
                   (contains? % :variable) (update :variable textual-keyword))
        _ (check (or (nil? (:destination criteria)) (map? (:destination criteria)))
                 "A destination is a map with :target and optional :instance-id, :param or :variable" {})
        criteria (cond-> criteria (:destination criteria) (update :destination textual))
        ;; A non-human requester reaches only its own work, whatever criteria it supplies.
        may-cancel? (if (human-source? source) (constantly true) #(owner? source %))
        reason (or reason :operator-cancel)
        now (:time-ms request (:time-ms model 0))
        s (state model)
        run-hit? (fn [run]
                   (when-let [{posted :source :as scheduled} (:scheduled run)]
                     (let [action (first (:steps run))]
                       (and (may-cancel? posted)
                            (selection-match? criteria scheduled
                                              (when (destination-target action) (action-destination action))
                                              (get-in action [:select :ids]))))))
        {gone true kept false} (group-by (comp boolean run-hit?) (:runs s))
        model (reduce #(remember %1 (run-entry %1 %2 :cancelled {:reason reason} now))
                      (assoc-in model [:event-subscribers :runs] (vec kept)) gone)
        ramp-hit? #(and (may-cancel? (:source %))
                        (selection-match? criteria % (:destination %) nil))
        {stopped true kept false} (group-by (comp boolean ramp-hit?) (get-in model [:event-subscribers :ramps]))
        ;; An agent's cancellations of its own work are an allowance per phrase (#831).
        ;; Standing down (withdrawing everything it still has pending) is never
        ;; refused, so an agent can always clear its plan; it is still counted.
        stand-down? (and (not (human-source? source))
                         (not-any? #(when-let [posted (get-in % [:scheduled :source])] (owner? source posted))
                                   (get-in model [:event-subscribers :runs]))
                         (not-any? #(owner? source (:source %)) kept))
        {charged :model refusal :refusal} (event-limits/admit-cancel model source
                                                                     (+ (count gone) (count stopped)) stand-down?)
        _ (when refusal
            (throw (ex-info (str "Agent cancellation limit reached for this phrase (" (:used refusal) " of " (:max refusal)
                                 " used, " (:requested refusal) " requested)")
                            {:control/error :rate-limited :details refusal})))
        model charged]
    {:model (if (seq stopped)
              (reduce (fn [m ramp]
                        (let [held (hold-ramp m ramp now)
                              extra (assoc (select-keys held [:value]) :reason reason)]
                          (remember (:model held) (ramp-entry m ramp :cancelled extra now))))
                      (assoc-in model [:event-subscribers :ramps] (vec kept)) stopped)
              model)
     :event-ids (vec (distinct (concat (map run-event-id gone) (map :event-id stopped))))}))

(defn withdraw
  "Cancel the pending scheduled events whose action is one of ops, recording
  reason. A human operator surface, or a requester with no source (the show's
  own REPL call), withdraws them all; any other requester only those it
  posted, as cancel allows. now is the command's time, recorded on each
  outcome. keep?, given the pending run, spares an event.
  Returns {:model .. :event-ids [..]}."
  ([model ops reason source now] (withdraw model ops reason source now (constantly false)))
  ([model ops reason source now keep?]
  (let [may? (if (or (nil? source) (human-source? source)) (constantly true) #(owner? source %))
        hit? #(and (:scheduled %) (contains? ops (:op (get (:steps %) (:index %))))
                   (not (keep? %))
                   (may? (get-in % [:scheduled :source])))
        {gone true kept false} (group-by (comp boolean hit?) (get-in model [:event-subscribers :runs] []))]
    {:model (reduce #(remember %1 (run-entry %1 %2 :cancelled {:reason reason} now))
                    (cond-> model (seq gone) (assoc-in [:event-subscribers :runs] (vec kept))) gone)
     :event-ids (mapv run-event-id gone)})))

(defn move
  "Reschedule one pending event to new timing: {:event-id .. :at|:in|:grid ..}.
  Only its poster or a human operator surface may move it."
  [model {:keys [event-id source] :as request}]
  (let [timing (select-keys request [:at :in :grid])
        meter (get-in model [:transport :meter])
        beat (get-in model [:transport :beat] 0)
        runs (get-in model [:event-subscribers :runs] [])
        index (first (keep-indexed #(when (= (id-text event-id) (get-in %2 [:scheduled :event-id])) %1) runs))]
    (check index "No pending event has that ID" {:event-id event-id})
    (check (or (human-source? source) (owner? source (get-in runs [index :scheduled :source])))
           "Only the event's poster or a human operator can move it" {:event-id event-id})
    (check (= 1 (count timing)) "Move needs one of :at, :in or :grid" {})
    (let [run (nth runs index)
          action (validate-action (merge (apply dissoc (first (:steps run)) timing-keys) timing))
          [due anchor] (step-due action beat beat meter)]
      (check (or (not (contains? action :at)) (>= due beat))
             (str "Position " (position-text (:at action)) " (beat " (double due) ") has already passed") {})
      (check-held model (get-in run [:scheduled :source]) action due)
      (when-let [until (get-in run [:scheduled :until-beat])]
        (check (< due until) (str "Beat " (double due) " is at or after this event's group expires (beat " until ")")
               {:due-beat due :until-beat until}))
      (let [moved (assoc run :steps [action] :due-beat due :anchor anchor)
            ;; A move into another bar is charged there (#831); the old charge stays.
            {limited :model rate-limit :refusal}
            (if (== due (:due-beat run))
              {:model model}
              ;; The requester's allowance: a human's move is never limited.
              (event-limits/admit-events model source (remove #(= (:id run) (:id %)) runs) [due]))
            _ (when rate-limit
                (throw (ex-info (str "Agent event limit reached (" (name (:limit rate-limit)) " " (:max rate-limit) ")")
                                {:control/error :rate-limited :details rate-limit})))
            model limited]
        (when-let [limit (when (and (launch-slots moved) (not (== due (:due-beat run))))
                           (launch-budget/configured-limit model))]
          (let [evicted-through (get-in model [:event-subscribers :launch-lines-evicted-through])
                counts (pending-launch-counts model (remove #(= (:id run) (:id %)) runs) #{(double due)} evicted-through)]
            (check (reserve-launch counts evicted-through limit moved)
                   "The new beat is over the scheduled agent launch limit"
                   {:control/error :over-budget :details (budget-refusal moved)})))
        [(assoc-in model [:event-subscribers :runs index]
                   (cond-> moved
                     (not= run moved) (assoc-in [:scheduled :timing-revision] (inc (:revision model 0)))))
         (double due)]))))

(def ^:private decide-part-limit 16)

(defn- at-part
  "Run one part of a decision, naming its place in any refusal."
  [part index f]
  (try (f)
       (catch clojure.lang.ExceptionInfo error
         (throw (ex-info (str (name part) " " index ": " (ex-message error))
                         (assoc (ex-data error) :part part :part-index index
                                :errors [{:path [part index] :message (ex-message error)}]))))))

(defn decide
  "Apply one agent decision atomically (#853): its :cancel selections, then
  its :move edits, then its :events as one post, against the same model. Any
  part that fails refuses the whole command, so the model is unchanged. Each
  part is checked exactly as its own command would be (ownership, holds,
  allowances); a cancel that names an event which is not pending and the
  caller's, or a post with an event over the launch budget, fails its part.
  Returns {:model :cancelled :moved :event-ids :due-beats}."
  [model {cancels :cancel moves :move events :events :as command}]
  ;; Configure parts were applied by the show before this command
  ;; (show/configure-decision); :authored names definitions agent-decision
  ;; published ahead of it.
  (check (or (seq cancels) (seq moves) (seq events) (seq (:configure command)) (seq (:authored command)))
         "A decision needs an author, configure, cancel, move or post part" {})
  (check (and (or (nil? cancels) (and (vector? cancels) (<= (count cancels) decide-part-limit)))
              (or (nil? moves) (and (vector? moves) (<= (count moves) batch-limit))))
         (str "A decision cancels at most " decide-part-limit " selections and moves at most " batch-limit " events") {})
  (let [base (select-keys command [:source :time-ms :command-id])
        [model cancelled]
        (reduce (fn [[model ids] [i selection]]
                  (at-part :cancel i
                           #(do (check (map? selection) "A cancel part is a selection map" {})
                                (let [r (cancel model (merge {:reason :agent-decision}
                                                             (select-keys selection [:event-ids :posted-by :label :intent :group :destination])
                                                             base))
                                      missed (remove (set (:event-ids r)) (map id-text (:event-ids selection)))]
                                  ;; A named event that is gone, or not this source's, would
                                  ;; leave a replacement running beside it.
                                  (check (empty? missed) (str "No pending event of yours has ID " (str/join ", " missed))
                                         {:event-ids (vec missed)})
                                  [(:model r) (into ids (:event-ids r))]))))
                [model []] (map-indexed vector cancels))
        [model moved]
        (reduce (fn [[model done] [i edit]]
                  (at-part :move i
                           #(do (check (map? edit) "A move part is {:event-id .. :at|:in|:grid ..}" {})
                                (let [[model due] (move model (merge (select-keys edit [:event-id :at :in :grid]) base))]
                                  [model (conj done {:event-id (id-text (:event-id edit)) :due-beat due})]))))
                [model []] (map-indexed vector moves))
        ;; A group this decision cancelled settles before its replacement posts,
        ;; so a replan under the same group ID keeps its new members.
        model (settle-groups model (:time-ms command (:time-ms model 0)))
        posted (when (seq events)
                 (let [p (post model (assoc (select-keys command [:source :time-ms :command-id]) :events events
                                    ::decision-id (:decision-id command)))]
                   ;; The post part is atomic too: one refused launch refuses the decision.
                   (check (empty? (:refusals p)) "An event is over the agent launch budget"
                          {:control/error :over-budget :details {:refusals (:refusals p)}
                           :errors (vec (for [r (:refusals p)] {:path [:events] :event-id (:event-id r)
                                                                 :message "Over the agent launch budget"}))})
                   p))]
    {:model (if posted (:model posted) model)
     :cancelled (vec (distinct cancelled)) :moved moved
     :event-ids (:event-ids posted []) :due-beats (:due-beats posted [])}))

(defn- apply-operation*
  [model {:keys [op] :as command}]
  (case op
    :schedule/post
    (let [{:keys [model event-ids] :as posted} (post model command)]
      {:model model :events (cond-> [] (seq event-ids) (conj {:type :schedule/posted :event-ids event-ids}))
       :result (dissoc posted :model)})
    :schedule/cancel
    (let [{:keys [model event-ids]} (cancel model command)]
      {:model model :events [{:type :schedule/cancelled :event-ids event-ids}] :result {:event-ids event-ids}})
    :schedule/decide
    (let [{:keys [model cancelled moved event-ids] :as decided} (decide model command)]
      {:model model
       :events (cond-> []
                 (seq cancelled) (conj {:type :schedule/cancelled :event-ids cancelled})
                 (seq moved) (conj {:type :schedule/moved :event-ids (mapv :event-id moved)})
                 (seq event-ids) (conj {:type :schedule/posted :event-ids event-ids}))
       :result (dissoc decided :model)})
    :schedule/move
    (let [[model due] (move model command)]
      {:model model :events [{:type :schedule/moved :event-ids [(id-text (:event-id command))]}]
       :result {:event-ids [(id-text (:event-id command))] :due-beats [due]}})
    :variable/set
    (let [{:keys [variable value]} command]
      (check (not (reserved-variable? variable))
             "That show variable is owned by the runtime; choose your own variable name" {:variable variable})
      (check (and (some? value) (registry/data? value)) "A variable value must be portable data" {})
      ;; A running cue's :variables no longer cover a variable set after it launched (#1523).
      ;; A ramp stamps its variable when it starts, not again when it lands.
      {:model (cond-> (assoc-in model [:variables variable] value)
                (not (str/starts-with? (str (:command-id command)) "ramp/")) (cue-variables/written variable))
       :events [{:type :variable/changed :variable variable :value value}]})
    ;; An operator clears performer holds at once: all of them or one destination (#854).
    :holds/clear
    (do (check (human-source? (:source command)) "Only an operator can clear performer holds" {})
        (let [destination (some-> (:destination command)
                                  (update :target textual-keyword)
                                  (cond-> (:param (:destination command)) (update :param textual-keyword)
                                          (:variable (:destination command)) (update :variable textual-keyword)))]
          {:model (holds/clear model destination) :events [{:type :holds/cleared :destination destination}]}))
    ;; A surface session that detached releases the holds its open gestures kept.
    :holds/release-session
    (do (check (human-source? (:source command)) "Only the show releases a surface's holds" {})
        (check (identifier? (:session-id command)) "Release needs the surface's session ID" {})
        {:model (holds/release-session model (:session-id command))
         :events [{:type :holds/released :session-id (:session-id command)}]})
    (:macro/run :macro/stop)
    (let [id (macro-key model (:macro-id command))]
      (check id "Unknown macro" {:macro-id (:macro-id command)})
      {:model (if (= :macro/run op)
                (composition/start model id (:time-ms command (:time-ms model)) (:source command))
                (composition/stop model id (:time-ms command (:time-ms model))))
       :events [{:type (if (= :macro/run op) :macro/started :macro/stopped) :macro-id id}]})))

(defn apply-operation
  "Pure [model command] operation for control/apply-domain-command: schedule
  edits, validated show-variable writes and macro start/stop."
  [model command]
  (try
    ;; Only schedule edits settle groups here: the variable and macro writes
    ;; also run inside advance-runs, whose own settle follows its loop.
    (cond-> (apply-operation* model command)
      (#{:schedule/cancel :schedule/decide :schedule/move} (:op command))
      (update :model settle-groups (:time-ms command (:time-ms model 0))))
    (catch clojure.lang.ExceptionInfo error
      (if (:control/error (ex-data error))
        (throw error)
        (throw (ex-info (.getMessage error) {:control/error (if (= :human-held (:reason (ex-data error)))
                                                               :human-held :invalid-schedule)
                                             :details (ex-data error)}))))))

(defn schedulable?
  "A direct command that should enter the queue: a ramp, or a vocabulary action
  carrying :at/:in/:grid timing (cue launches with :grid keep cue_timing)."
  [{:keys [op] :as command}]
  (or (= :param/ramp op)
      (and (some #{op} actions) (not= :callback op)
           (or (contains? command :at) (contains? command :in)
               (and (contains? command :grid) (not= :cue/launch op))))))

(defn as-post
  "Wrap one direct command as a single-event :schedule/post."
  [command]
  (let [envelope [:command-id :show-id :epoch :source :time-ms :expected-revision]
        event (cond-> (apply dissoc command :event-id :label envelope)
                (:event-id command) (assoc :id (:event-id command))
                (:label command) (assoc :label (:label command)))]
    (assoc (select-keys command envelope) :op :schedule/post :events [event])))

;; Clock discontinuities, restart and restore -------------------------------

(defn phase-nudge?
  "Whether a clock offset is within phase tolerance in either direction."
  [offset]
  ;; Subtracting two sampled beats can round a quarter-beat offset slightly up.
  (let [tolerance (if (float? offset) (+ phase-tolerance 1.0e-9) phase-tolerance)]
    (<= (- tolerance) offset tolerance)))

(defn- rebase-outcome
  "Move one recent outcome's beat coordinates by a clock rebase offset."
  [entry offset]
  (let [shift #(if (number? %) (+ % offset) %)]
    (cond-> (-> entry
                (update :rebased-beats (fnil + 0) offset)
                (cond-> (contains? entry :at-beat) (update :at-beat shift)
                        (contains? entry :due-beat) (update :due-beat shift)))
      ;; A millisecond ramp's span is on the owner's clock, not the beat clock.
      (and (= :param/ramp (:op entry)) (not= :ms (:unit entry)))
      (cond-> (contains? entry :start) (update :start shift)
              (contains? entry :end) (update :end shift)))))

(defn rebase-clock
  "Apply a seek, loop or clock-source change. Relative waits and beat ramps keep
  their remaining musical time. :grid steps re-quantize to the next boundary
  from the new position. Absolute (:at) events before the new beat are
  reported missed and dropped, so a later return cannot fire them twice.

  Unless the owner marks a known :discontinuity?, a phase nudge (phase-nudge?,
  either direction) keeps the due beats of :grid and :at events. A forward
  nudge leaves crossed events due now; after a backward nudge each still fires
  once, when the transport reaches it again. Re-quantizing after a backward
  nudge just past a bar line would move a next-bar event onto that bar (#936).

  Recent outcomes are history on the old timeline. Their beat coordinates
  (:at-beat, :due-beat and a beat ramp's :start/:end) take the same shared
  offset as every other historical anchor (docs/clock-domains.md), so each
  stays as many beats behind the transport as it was and a consumer that
  places outcomes by beat still finds them in the past after a loop or seek.
  Their :time-ms and millisecond ramp spans keep their original instants. Each
  shifted entry accumulates the offset in :rebased-beats. The missed outcomes
  recorded here happen at the new position, at the transport's time."
  [model offset new-beat & {:keys [discontinuity?]}]
  (let [runs (get-in model [:event-subscribers :runs] [])
        meter (get-in model [:transport :meter])
        now (get-in model [:transport :time-ms] (:time-ms model))
        nudge? (and (not discontinuity?) (phase-nudge? offset))
        step #(get (:steps %) (:index %))
        grid? #(and (= :absolute (:anchor %)) (contains? (step %) :grid))
        missed? #(and (= :absolute (:anchor %)) (not (grid? %)) (not nudge?) (< (:due-beat %) new-beat))
        rebased-runs (into [] (comp (remove missed?)
                                    (map #(cond
                                            (and (grid? %) (not nudge?))
                                            (assoc % :due-beat (grid-beat (:grid (step %)) new-beat meter))
                                            (= :absolute (:anchor %)) %
                                            :else (cond-> (update % :due-beat + offset)
                                                    (get-in % [:event :time :beat])
                                                    (update-in [:event :time :beat] + offset)))))
                           runs)
        model (cond-> model
                (and (seq (get-in model [:event-subscribers :recent])) (not (zero? offset)))
                (update-in [:event-subscribers :recent] (partial mapv #(rebase-outcome % offset))))
        model (reduce #(remember %1 (run-entry %1 %2 :missed {:reason :clock-discontinuity} now))
                      model (filter missed? runs))]
    (-> model
        (assoc-in [:event-subscribers :runs] rebased-runs)
        (settle-groups now)
        (update :event-subscribers
                (fn [s] (cond-> (-> s (dissoc :line) (holds/rebase offset))
                          (not nudge?) (dissoc :launch-lines-evicted-through)
                          (and (not nudge?) (seq (:launch-lines s)))
                          (update :launch-lines select-keys (into #{} (comp (filter launch-slots) (map (comp double :due-beat))) rebased-runs))
                          (seq (:ramps s))
                          (update :ramps (partial mapv #(if (= :beats (:unit %))
                                                          (cond-> (-> % (update :start + offset) (update :end + offset))
                                                            (:due-start %) (update :due-start + offset))
                                                          %)))))))))

(defn hold-clock
  "Keep millisecond ramps where they were across held-ms of stopped transport.
  Beat ramps and waits already stand still with the transport beat."
  [model held-ms]
  (if (seq (get-in model [:event-subscribers :ramps]))
    (update-in model [:event-subscribers :ramps]
               (partial mapv #(if (= :ms (:unit %))
                                (cond-> (-> % (update :start + held-ms) (update :end + held-ms))
                                  (:due-start-ms %) (update :due-start-ms + held-ms))
                                %)))
    model))

(defn restart
  "Drop pending work, ramps, outcomes and performer holds for a new epoch."
  [model]
  (cond-> model (:event-subscribers model) (update :event-subscribers #(-> (assoc % :runs [] :ramps [] :recent [])
                                                                         (dissoc :holds :line :launch-lines
                                                                                 :launch-lines-evicted-through)))))

(defn restore [s instance-ids]
  (letfn [(rekey-ids [ids] (mapv #(get instance-ids % %) ids))
          (rekey [action] (cond-> action (and (instance-target? action) (contains? (:select action) :ids))
                           (update-in [:select :ids] rekey-ids)))
          (rekey-run [run]
            (cond-> (update run :steps (partial mapv rekey))
              (and (:targets run) (instance-target? (get (:steps run) (:index run)))) (update :targets rekey-ids)))]
    ;; Holds follow a performer's hands on the live session; a restored show starts untouched.
    (cond-> (-> (dissoc s :holds :line)
                (update :subscribers #(mapv (fn [d] (update d :actions (partial mapv rekey))) %))
                (update :runs #(into [] (comp (remove :waiting?) (map rekey-run)) %)))
      (seq (:ramps s))
      (update :ramps (partial mapv (fn [ramp] (cond-> (dissoc ramp :crossings) ; recomputed against the restored schema
                                                (get-in ramp [:destination :instance-id])
                                                (update-in [:destination :instance-id] #(get instance-ids % %)))))))))

;; Projection ----------------------------------------------------------------

(defn- action-summary [action]
  (cond-> (select-keys action [:param :variable :to :over :curve :value :select :macro-id :at :in :grid :delay])
    (destination-target action) (assoc :target (destination-target action))
    (= :auto/configure (:op action)) (assoc :enabled? (true? (get-in action [:request :enabled?])))
    (:select action) (update :select select-keys [:ids :categories :page-id :pick])))

(defn- upcoming-entry [run]
  (let [action (get (:steps run) (:index run))
        scheduled (:scheduled run)
        yielded (get-in run [:yields :entries])]
    (merge (action-summary action)
           (cond-> {:event-id (run-event-id run) :posting-id (:id run) :origin (if scheduled :scheduled :subscriber)
                    :op (:op action) :category (get categories (:op action))
                    :due-beat (double (:due-beat run)) :anchor (or (:anchor run) :relative)
                    :step (:index run) :steps (count (:steps run))
                    :source (if scheduled (:source scheduled) (run-source run))}
             (:label scheduled) (assoc :label (:label scheduled))
             (:intent scheduled) (assoc :intent (:intent scheduled))
             (:group scheduled) (assoc :group (:group scheduled))
             (:on-failure scheduled) (assoc :on-failure (:on-failure scheduled))
             (:until-beat scheduled) (assoc :until-beat (:until-beat scheduled))
             (:guard scheduled) (assoc :guard (:guard scheduled))
             (:check scheduled) (assoc :check (:check scheduled))
             (:rank scheduled) (assoc :rank (:rank scheduled))
             (:optional scheduled) (assoc :optional true)
             (:late-beats scheduled) (assoc :late-beats (:late-beats scheduled))
             (:posted-beat scheduled) (assoc :posted-beat (:posted-beat scheduled))
             (:timing-revision scheduled) (assoc :timing-revision (:timing-revision scheduled))
             (seq yielded) (assoc :yielded yielded)
             (:subscriber run) (assoc :subscriber-id (:subscriber run))))))

(defn upcoming
  "Pending scheduled events whose action is op, in due order, as the schedule
  view lists them."
  [model op]
  (into [] (comp (filter #(and (:scheduled %) (= op (:op (get (:steps %) (:index %)))))) (map upcoming-entry))
        (sort-by (juxt :due-beat :id) (:runs (state model)))))

(defn- exact-launch-cue [model {:keys [steps waiting? targets offset]} action]
  (let [ids (get-in action [:select :ids])]
    (when (and (= 1 (count steps)) (not waiting?) (= 1 (count ids))
               (= ids (if targets (subvec targets offset) (candidates model action))))
      (get-in model [:registry :cues (first ids)]))))

(defn- explicit-launch-scope [model cue effect]
  (if (contains? cue :selector)
    (let [selector (:selector cue)]
      (when (= 1 (count (:fixture-ids selector)))
        (try
          (capability/program {:definition effect :targets (targets/resolve-ids model selector)})
          (catch clojure.lang.ExceptionInfo _ nil))))
    effect))

(defn- one-head-launch? [model by-id run action]
  (when-let [cue (exact-launch-cue model run action)]
    (let [effect (registry/cue-effect (:registry model) cue)
          program (explicit-launch-scope model cue effect)
          ids (:targets program)
          outputs (registry/output-entries (:outputs effect))
          head (when (= 1 (count ids)) (get @by-id (first ids)))
          overrides (merge {} (:params cue) (:saved-params cue) (:params (launch-options action)))]
      (and head
           (musical-definition? cue) (musical-definition? effect)
           (not (or (shader/shader? effect) (:layer effect)))
           (not-any? (comp video/video-output? :value) outputs)
           (some (fn [{:keys [targets]}] (or (nil? targets) (some #{(:id head)} targets))) outputs)
           (empty? (capability/launch-conflicts {:definition program} true [head]))
           (empty? (params/validate-values (:params effect {}) overrides))))))

(defn validate-launch-unit-cost
  "Validate optional trusted calibration for launch-forecast. Returns the input."
  [{:keys [value unit provenance] :as unit-cost}]
  (when (some? unit-cost)
    (check (and (only-keys? unit-cost #{:value :unit :provenance})
                (#{:nanoseconds :microseconds :milliseconds} unit)
                (registry/finite-number? value) (not (neg? value))
                (registry/finite-number? (* scheduled-limit (double value)))
                (or (nil? provenance) (and (map? provenance) (registry/data? provenance))))
           "Expected a finite nonnegative launch cost in nanoseconds, microseconds or milliseconds" {}))
  unit-cost)

(defn launch-forecast
  "Read the pending agent cue launches in one committed model, grouped by
  their recorded due beat. A supported launch selects a single explicit
  registered cue with fixture outputs to a single patched head via a fixture
  ID selector or authored effect target. Dynamic targeting, shader, video and
  native-layer launches count as unestimated events.

  Supply a measured :value per supported launch with :unit :nanoseconds,
  :microseconds or :milliseconds and optional portable :provenance. Each beat's
  :estimated-cost covers the counted launches using that measurement. It is
  nil without a measurement or on beats with only unestimated events. The
  estimate covers the costs captured in the caller's measurement. Selectors and
  definitions can change before playback and one beat can span owner cycles.
  Reading this projection leaves the queue and RNG intact."
  ([model] (launch-forecast model nil))
  ([model unit-cost]
   (let [{:keys [value]} (validate-launch-unit-cost unit-cost)
         by-id (delay (into {} (map (juxt :id identity)) (get-in model [:rig :fixtures])))
         beats (reduce (fn [beats {:keys [scheduled due-beat steps index] :as run}]
                         (let [action (get steps index)]
                           (if (and scheduled (agent-source? (:source scheduled)) (= :cue/launch (:op action)))
                             (let [count-key (if (one-head-launch? model by-id run action)
                                               :launch-count :unestimated-event-count)]
                               (update-in beats [(double due-beat) count-key] (fnil inc 0)))
                             beats)))
                       (sorted-map) (:runs (state model)))]
     {:revision (:revision model) :epoch (:epoch model) :unit-cost unit-cost
      :beats (mapv (fn [[beat {:keys [launch-count unestimated-event-count]
                              :or {launch-count 0 unestimated-event-count 0}}]]
                     {:due-beat beat :launch-count launch-count :unestimated-event-count unestimated-event-count
                      :estimated-cost (when (and unit-cost (pos? launch-count)) (*' launch-count value))})
                   beats)})))

(defn- ramp-view [ramp]
  (-> (select-keys ramp [:event-id :posting-id :label :intent :group :source :category :destination :from :to :curve :handover :handover-decay
                         :unit :over :started-ms])
      (assoc :start (double (:start ramp)) :end (double (:end ramp)))))

(defn schedule-view
  "Stable projection shared by Studio, Push, REPL and agents (docs/scheduler.md).
  It changes only when the schedule changes; consumers derive a ramp's live
  progress from :start/:end and the transport beat (or :time-ms for :ms)."
  [model]
  (let [s (state model)
        {:keys [beat bpm meter playing?]} (:transport model)]
    {:beat (double (or beat 0)) :bpm bpm :playing? (boolean playing?)
     :meter (time/normalize-meter meter)
     :upcoming (mapv upcoming-entry (sort-by (juxt :due-beat :id) (:runs s)))
     :ramps (mapv ramp-view (:ramps s []))
     :recent (vec (:recent s []))
     ;; Destinations a performer holds against agents (#854).
     :holds (holds/projection model)}))

(defn ramp-progress
  "Read-time [progress value] for a ramp at the model's current clock."
  [model ramp]
  (sample-ramp model ramp (get-in model [:transport :beat] 0) (:time-ms model 0)))

(defn- short-destination [{:keys [target instance-id param variable]}]
  (case target
    :param (str instance-id "/" (name param))
    :opacity (str instance-id "/opacity")
    :variable (str "var/" (name variable))
    :instance (str instance-id "/end")
    (name target)))

(defn- round3 [x] (if (number? x) (/ (Math/round (* 1000.0 (double x))) 1000.0) x))

(defn- compact-outcome [{:keys [event-id status reason code yielded]}]
  (let [why (or reason code)
        separate-code? (and reason code)]
    (cond-> [event-id status]
      (or why (seq yielded)) (conj why)
      (or separate-code? (seq yielded))
      (conj (when (seq yielded) (mapv #(short-destination (:destination %)) yielded)))
      separate-code? (conj code))))

(defn compact-view
  "Low-token read-back for agents planning a phrase ahead. Positions are
  zero-based transport beats; see :legend. Upcoming events and holds list at
  most 64 each; :holds-total counts the holds when there are more."
  [model]
  (let [{:keys [beat meter upcoming recent bpm] held :holds} (schedule-view model)
        bpb (:beats-per-bar meter)]
    (cond->
     {:legend {:upcoming [:due-beat :event-id :op :label] :ramps [:event-id :destination :progress :value :to :end]
              :recent [:event-id :status :reason :yielded :code] :holds [:destination :until-beat]}
     :beat (round3 beat) :bar (long (Math/floor (/ beat bpb))) :beats-per-bar bpb :bpm bpm
     :upcoming (mapv (fn [{:keys [due-beat event-id op label]}] (cond-> [(round3 due-beat) event-id op] label (conj label)))
                     (take 64 upcoming))
     :ramps (mapv (fn [r] (let [[p value] (ramp-progress model r)]
                            [(:event-id r) (short-destination (:destination r)) (round3 p)
                             (if (vector? value) (mapv round3 value) (round3 value)) (:to r) (round3 (:end r))]))
                  (get-in model [:event-subscribers :ramps]))
     :recent (mapv compact-outcome (take-last 8 recent))
     ;; A touched control's hold has no end yet: :touched until it is released.
     :holds (mapv (fn [{:keys [destination until-beat]}]
                    [(short-destination destination) (if until-beat (round3 until-beat) :touched)])
                  (take 64 held))}
      (> (count held) 64) (assoc :holds-total (count held)))))
