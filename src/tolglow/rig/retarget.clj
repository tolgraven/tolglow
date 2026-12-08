(ns tolglow.rig.retarget
  "Retarget recorded agent decisions onto a reference rig (#858).

  A decision addresses cues, categories and groups, so it means the same on
  another rig once the cues it names do. Retargeting lifts the source show's
  cues to fixture roles (tolglow.rig.roles): a cue whose fixtures are exactly
  one role on the source rig becomes a cue on that role, with no fixture ID in
  it, and resolves through the ordinary target narrowing on the target rig.

  The policy is report, do not substitute, and what cannot be carried stays
  dark. A cue on a fixture set no role matches, a world-space aim, volume or
  position, or a role the target lacks becomes a dark slot: a cue with the
  same ID, categories and parameters that writes to no head. The decisions'
  tool calls keep naming it, so an auto plan picks exactly as often as on the
  source and a dropped cue's turns stay dark instead of passing to the cues
  that were carried. A carried cue whose source footprint exceeds a
  configuration's :max-lit is held dark in that configuration the same way.
  For a patch-wide cue, the footprint is its predicted standalone emission
  on the source patch. An unavailable source forecast is also held dark under
  a cap. The forecast uses stored cue parameters and fixed launch overrides at
  the source model's snapshot. The live planner also accounts for per-turn
  variation and concurrent looks. A call that names fixtures or instances is refused.
  Every one of these is listed with its reason. Signals, capability
  substitution and in-role fixture assignment
  belong to cross-rig translation (#861, #883) and are not attempted here.

    (require '[tolglow.rig.retarget :as retarget]
             '[tolglow.rehearsal.passage :as passage]
             '[tolglow.rehearsal.agent-script :as script])
    (def p (passage/club 670))
    (def decisions (mapv #(script/suggestion p %) (range (count (:sections p)))))
    (def record (retarget/retarget (passage/model (:bpm p)) :movers-pars decisions))
    (println (retarget/summary record))   ; every refused or held item, with reasons
    (retarget/target-model (retarget/prepare (passage/model (:bpm p)) :movers-pars))

  The record holds no fixture ID, address or position of either rig. Its
  :digest is afterglow.runtime.replay/digest of everything else, so the same
  inputs give the same digest. tolglow.rehearsal.retarget replays a
  retargeted rehearsal take through the real show owner."
  (:require [afterglow.render.frame :as render]
            [afterglow.runtime.replay :as replay]
            [clojure.string :as str]
            [tolglow.automation.prediction :as prediction]
            [tolglow.automation.sections :as sections]
            [tolglow.compiler :as compiler]
            [tolglow.data :as data]
            [tolglow.event-subscribers :as events]
            [tolglow.lighting-budget :as budget]
            [tolglow.lighting-capacity :as capacity]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]
            [tolglow.spatial.targets :as targets]))

(def schema "tolglow-retarget/1")

(defn- label [x] (cond (keyword? x) (subs (str x) 1) (string? x) x :else (str x)))

(defn- by-label [a b] (compare (label a) (label b)))

;; What must never leave the source rig ---------------------------------------

(def ^:private identifier-keys
  "Keys whose values name fixtures, heads, pixel layouts or groups."
  #{:targets :fixture-ids :fixture-id :head-id :pixel-layout-id :reference-id :strip-id :members})

(defn- identifier-values
  "Every keyword or string in x held under an identifier key, as text."
  [x]
  (into (sorted-set)
        (comp (filter #(and (map-entry? %) (identifier-keys (key %))))
              (mapcat #(tree-seq coll? seq (val %)))
              (filter #(or (keyword? %) (string? %)))
              (map label))
        (tree-seq coll? seq x)))

(defn- rig-identifiers
  "Labels of everything that names a physical thing on rig: fixture, head and
  pixel layout IDs."
  [rig]
  (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?) (map label))
        (:fixtures rig)))

(defn- vec3? [v] (and (vector? v) (= 3 (count v)) (every? number? v)))

(defn- point [v] (mapv double v))

(defn- position-param?
  "A parameter that holds a place in world space rather than a colour."
  [schema]
  (and (map? schema)
       (not= :color (:type schema))
       (or (#{:vector :position :point :vec3} (:type schema))
           (vec3? (:default schema)))))

(defn- source-positions
  "Every world position the source show holds: fixture and volume :position
  values, and the defaults and cue values of position parameters."
  [model]
  (let [registry (:registry model)
        effects (vals (:effects registry))
        position-keys (fn [effect] (set (keep (fn [[k s]] (when (position-param? s) k)) (:params effect))))]
    (into #{}
          (map point)
          (concat
           (for [entry (tree-seq coll? seq (select-keys model [:rig :registry]))
                 :when (and (map-entry? entry) (= :position (key entry)) (vec3? (val entry)))]
             (val entry))
           (for [effect effects [_ schema] (:params effect) :when (position-param? schema)
                 :let [d (:default schema)] :when (vec3? d)]
             d)
           (for [cue (vals (:cues registry))
                 :let [effect (registry/cue-effect registry cue) keys (position-keys effect)]
                 [k v] (merge (:params cue) (:saved-params cue)) :when (and (keys k) (vec3? v))]
             v)))))

(defn- positions-in
  "Numeric triples in x equal to one of positions, skipping colours."
  [positions x]
  (letfn [(walk [x]
            (cond
              (map? x) (mapcat (fn [[k v]]
                                 (cond (#{:color :palette} k) []
                                       (and (map? v) (= :color (:type v))) []
                                       :else (walk v)))
                               x)
              (vec3? x) (when (positions (point x)) [x])
              (coll? x) (mapcat walk x)
              :else []))]
    (vec (walk x))))

;; Roles --------------------------------------------------------------------------

(defn- role-of
  "The role whose members on the source are exactly heads, preferring a role
  without an ordinal, or nil."
  [role-groups heads]
  (let [wanted (set heads)]
    (->> role-groups
         (filter (fn [[_ members]] (= wanted (set members))))
         (map key)
         (sort-by (juxt #(boolean (:ordinal (roles/parse %))) label))
         first)))

(defn- overlapping [role-groups heads]
  (let [heads (set heads)]
    (vec (sort-by label (for [[r members] role-groups :when (some heads members)] r)))))

(defn- world-space
  "Why effect is tied to source space, or nil."
  [effect]
  (cond
    (contains? effect :spatial-volume) "a spatial volume placed in source metres"
    (some (comp position-param? val) (:params effect)) "a position parameter in source metres"
    (some #(= :aim (:attribute %)) (registry/output-entries (:outputs effect))) "aims at a point in source metres"
    (some #(and (map? %) (#{:position :surface-uv} (:op %))) (tree-seq coll? seq (:outputs effect)))
    "samples head positions in source metres"))

;; Lifting cues ---------------------------------------------------------------------

(defn- patch-wide-source-count
  "Measure a cue in isolation using the source patch and the planner's forecast."
  [source {:keys [patch meter budget]} cue params]
  (try
    (let [candidate (assoc (select-keys cue [:id :effect-id]) :prediction-launch {:params params})
          frame (prediction/frame source patch [candidate] (:time-ms source 0.0) (:standby-block budget))]
      (when-not (::prediction/failed? frame)
        (let [frame (if budget (budget/apply-frame budget frame) frame)]
          (count (filter pos? (capacity/local-brightnesses meter (:universes frame)))))))
    (catch clojure.lang.ExceptionInfo e
      ;; The source may reject a cue that validates as portable. Its footprint is unknown.
      (when-not (:ack (ex-data e)) (throw e)))))

(defn- lift-cue
  "A lifted cue, effect, role and source count, or {:refused reason-map}."
  [{:keys [source role-groups target-groups ids source-count]} cue]
  (let [registry (:registry source)
        effect (registry/cue-effect registry cue)
        selector (:selector cue)
        subject {:kind :cue :id (:id cue)}
        refuse (fn [reason & {:as more}] {:refused (merge subject {:reason reason} more)})]
    (cond
      (nil? effect) (refuse :missing-effect)
      (world-space effect) (refuse :world-space :detail (world-space effect))
      (:volume-id selector) (refuse :world-space :detail "selects a volume in source space")
      (or (:show-control? effect) (:show-control? cue)) (refuse :show-control)
      (some #(contains? % :targets) (registry/output-entries (:outputs effect))) (refuse :named-fixtures)
      :else
      (let [heads (cond (= :all selector) :all
                        (map? selector) (try (targets/resolve-ids source selector) (catch clojure.lang.ExceptionInfo _ ::unknown))
                        (some? (:targets effect)) (vec (:targets effect))
                        :else :untargeted)
            role (when (sequential? heads) (role-of role-groups heads))
            lifted-effect (dissoc effect :targets)
            lifted-cue (cond-> (dissoc cue :selector)
                         role (assoc :selector (roles/selector role))
                         (= :all heads) (assoc :selector :all))
            leftover (filter ids (identifier-values [lifted-cue lifted-effect]))]
        (cond
          (= ::unknown heads) (refuse :unknown-selector)
          (and (sequential? heads) (nil? role))
          (refuse :no-matching-role :heads (count heads) :overlaps (overlapping role-groups heads))
          (seq leftover) (refuse :fixture-reference :count (count leftover))
          (and role (not (contains? target-groups (keyword (name role))))) (refuse :role-absent :role role)
          :else {:cue lifted-cue :effect lifted-effect :role role
                 :source-count (if (sequential? heads) (count heads) (memoize (partial source-count cue)))})))))

(defn- neutral [attribute]
  (case attribute
    :color [0.0 0.0 0.0]
    (:aim :direction) [0.0 0.0 1.0]
    0.0))

(defn- dark-slot
  "A cue with id that keeps cue's categories, parameters (less any position)
  and duration but writes to no head, with its effect, or nil when none
  validates."
  [registry cue id effect-id]
  (let [effect (registry/cue-effect registry cue)
        params (into {} (remove (comp position-param? val)) (:params effect))
        attributes (or (seq (distinct (map :attribute (registry/output-entries (:outputs effect))))) [:dimmer])
        dark-effect (cond-> {:id effect-id :version 1 :targets []
                             :categories (vec (registry/definition-categories effect))
                             :outputs (into {} (map (fn [a] [a (neutral a)])) attributes)}
                      (seq params) (assoc :params params)
                      (:duration effect) (assoc :duration (:duration effect)))
        dark-cue (cond-> (merge (select-keys cue [:auto? :categories :category :priority])
                                {:id id :effect-id effect-id})
                   (map? (:params cue)) (assoc :params (select-keys (:params cue) (keys params))))]
    (when (and effect
               (empty? (compiler/definition-errors :effects dark-effect {:publication? true}))
               (empty? (compiler/definition-errors :cues dark-cue {:publication? true})))
      {:effect dark-effect :cue dark-cue})))

(defn- suffixed-id [id suffix]
  (let [text (str (label id) suffix)]
    (if (string? id) text (keyword text))))

(defn- unused-id [taken base]
  (some #(when-not (taken (label %)) %)
        (cons base (map #(suffixed-id base (str "-" %)) (iterate inc 2)))))

(defn- lift-definitions [{:keys [source] :as env}]
  (reduce (fn [acc source-cue]
            (let [{:keys [refused cue effect role source-count]} (lift-cue env source-cue)
                  prior (get-in acc [:effects (:id effect)])]
              (cond
                refused (-> acc (update :report conj refused) (update :refused conj (:id source-cue)))
                (and prior (not= prior effect))
                (-> acc (update :report conj {:kind :cue :id (:id source-cue) :reason :effect-revision-conflict})
                    (update :refused conj (:id source-cue)))
                :else (-> acc (assoc-in [:effects (:id effect)] effect) (assoc-in [:cues (:id cue)] cue)
                          (assoc-in [:source-counts (label (:id cue))] source-count)
                          (cond-> role (update :roles conj role))))))
          {:effects (sorted-map-by by-label) :cues (sorted-map-by by-label)
           :roles (sorted-set-by by-label) :source-counts {} :refused [] :report []}
          (sort-by (comp label :id) (vals (get-in source [:registry :cues])))))

(defn- check-on-target
  "Drop lifted cues whose definitions do not validate; they become refused."
  [lifted]
  (reduce (fn [acc [id cue]]
            (let [effect (get-in lifted [:effects (:effect-id cue)])
                  errors (concat (compiler/definition-errors :effects effect {:publication? true})
                                 (compiler/definition-errors :cues cue {:publication? true}))]
              (if (seq errors)
                (-> acc (update :cues dissoc id) (update :refused conj id)
                    (update :report conj {:kind :cue :id id :reason :invalid-on-target
                                          :messages (mapv :message errors)}))
                acc)))
          lifted (:cues lifted)))

(defn- dark-slots
  "Dark slots for every refused cue (under its own ID, with a new effect ID)
  and, for :max-lit, a held-dark twin of every carried cue (new cue and effect
  IDs ending in -held-dark)."
  [registry {:keys [refused cues] :as lifted}]
  (let [taken-cues (set (map label (keys (:cues registry))))
        taken-effects (into (set (map label (keys (:effects registry)))) (map label (keys (:effects lifted))))
        slot (fn [[cues effects out] [kind source-id]]
               (let [suffix (if (= :dark kind) "-dark" "-held-dark")
                     effect-id (unused-id effects (keyword (str (label source-id) suffix)))
                     id (if (= :dark kind) source-id (unused-id cues (keyword (str (label source-id) suffix))))
                     made (dark-slot registry (get-in registry [:cues source-id]) id effect-id)]
                 [(conj cues (label id)) (conj effects (label effect-id))
                  (cond-> out made (assoc-in [kind (label source-id)] made))]))
        [_ _ out] (reduce slot [taken-cues taken-effects {}]
                          (concat (map (fn [id] [:dark id]) refused)
                                  (map (fn [id] [:twin id]) (keys cues))))]
    (assoc lifted :dark (:dark out) :twins (:twin out))))

(defn- target-model-of [target]
  (if (keyword? target) (reference/model target) target))

(defn- definition-names [registry kind]
  (into (into #{} (map label) (keys (get registry kind)))
        (keep (fn [[k id]] (when (= kind k) (label id)))) (keys (:versions registry))))

(defn- place-definitions
  "Keep destination definitions and their history. Reuse an equivalent current
  definition, or allocate a stable target ID for an occupied name."
  [registry kind definitions]
  (let [current (group-by (comp label :id) (vals (get registry kind)))
        occupied (definition-names registry kind)
        equivalent (fn [id definition]
                     (let [[existing :as entries] (get current id)]
                       (when (and (= 1 (count entries))
                                  (= (dissoc existing :id :version) (dissoc definition :id :version)))
                         existing)))
        original (into #{} (map (comp label :id)) definitions)]
    (first
     (reduce (fn [[placed reserved] {:keys [id] :as definition}]
               (let [name (label id)
                     target (or (equivalent name definition)
                                (when (occupied name)
                                  (let [taken? #(or (reserved %) (and (occupied %) (not (equivalent % definition))))
                                        alias (unused-id taken? (suffixed-id id "-retarget"))]
                                    (or (equivalent (label alias) definition) (assoc definition :id alias))))
                                definition)]
                 [(assoc placed id target) (conj reserved (label (:id target)))]))
             [{} original] definitions))))

(defn- place-lifted
  [registry source-registry {:keys [effects cues dark twins]}]
  (let [used (set (map :effect-id (vals cues)))
        effects (vec (keep (fn [[id effect]] (when (used id) effect)) effects))
        slots (concat (vals dark) (vals twins))
        placed-effects (place-definitions registry :effects (into effects (map :effect) slots))
        placed-cues (->> (into (vec (vals cues)) (map :cue) slots)
                         (mapv (fn [{:keys [effect-id effect-version] :as cue}]
                                 (let [effect (placed-effects effect-id)]
                                   (cond-> (assoc cue :effect-id (:id effect))
                                     effect-version (assoc :effect-version (:version effect))))))
                         (place-definitions registry :cues))
        targets (fn [placed] (into {} (map (fn [[id definition]] [(label id) (:id definition)])) placed))
        direct-effects (keep (fn [{:keys [id version]}]
                               (let [source (get-in source-registry [:effects id])]
                                 ;; A bare effect launch uses the current effect and has no cue role.
                                 (when (and (= version (:version source)) (nil? (:targets source))) id)))
                             effects)
        place-slot (fn [{:keys [effect cue]}]
                     {:effect (placed-effects (:id effect)) :cue (placed-cues (:id cue))})]
    {:definitions {:effects (mapv (comp placed-effects :id) effects)
                   :cues (mapv placed-cues (keys cues))}
     :cue-targets (targets placed-cues)
     :effect-targets (targets (select-keys placed-effects (map :id effects)))
     :effect-launch-targets (targets (select-keys placed-effects direct-effects))
     :target-names {:cues (into (definition-names registry :cues) (map (comp label :id)) (vals placed-cues))
                    :effects (into (definition-names registry :effects) (map (comp label :id)) (vals placed-effects))}
     :dark (update-vals dark place-slot)
     :twins (update-vals twins place-slot)}))

(defn prepare
  "Lift source-model's cues onto target: a reference rig ID or a show model.
  Returns the context retarget-decision and target-model use."
  [source-model target]
  (let [target-model (target-model-of target)
        source-rig (:rig source-model)
        role-map (roles/role-map source-rig)
        ids (into (rig-identifiers source-rig) (rig-identifiers (:rig target-model)))
        source (assoc source-model :instances {} :assignments [])
        source-plan (delay (let [patch (render/compile-patch (:fixtures source-rig))
                                 meter (capacity/prepare patch)]
                             {:patch patch
                              :meter meter
                              :budget (when (budget/enabled? source)
                                        (budget/prepare-frame-context nil source patch meter))}))
        lifted (->> (lift-definitions {:source source-model :role-groups (:groups role-map)
                                       :target-groups (roles/groups (:rig target-model)) :ids ids
                                       :source-count (fn [cue params] (patch-wide-source-count source @source-plan cue params))})
                    check-on-target
                    (dark-slots (:registry source-model)))
        held (set (keys (:dark lifted)))
        report (mapv #(if (and (= :cue (:kind %)) (held (label (:id %)))) (assoc % :held :dark) %) (:report lifted))]
    (merge (place-lifted (:registry target-model) (:registry source-model) lifted)
     {:source {:roles (:source role-map) :class (:class (reference/classify source-rig))}
     :target (cond-> {:class (:class (reference/classify (:rig target-model)))}
               (keyword? target) (assoc :reference target))
     :target-model target-model
     :source-cues (into {} (map (fn [id] [(label id) id])) (keys (get-in source-model [:registry :cues])))
     :source-effect-ids (into #{} (map label) (keys (get-in source-model [:registry :effects])))
     :source-pages (:pages source-model)
     :identifiers ids
     :positions (source-positions source-model)
     :roles {:used (vec (:roles lifted))
             :absent (vec (sort-by label (distinct (keep #(when (= :role-absent (:reason %)) (:role %)) report))))}
     :source-counts (:source-counts lifted)
     :carried (into #{} (map (comp label :id)) (vals (:cues lifted)))
     :report report})))

;; Decisions -------------------------------------------------------------------

(defn- scope-ids
  "The cue IDs an auto scope names on the source, or nil for an unknown form."
  [ctx scope]
  (cond
    (or (nil? scope) (#{:all "all"} scope)) (vec (sort-by label (vals (:source-cues ctx))))
    (some? (or (:page-id scope) (get scope "page-id")))
    (let [id (or (:page-id scope) (get scope "page-id"))
          pages (:source-pages ctx)
          page (or (get pages id) (some (fn [[key page]] (when (= (label key) (label id)) page)) pages))]
      (vec (if (map? page) (or (:cue-ids page) (vals (:cells page))) page)))
    :else (or (:cue-ids scope) (get scope "cue-ids"))))

(defn- source-cap [config]
  (when-some [limit (:max-lit config)]
    {:limit limit :params (get-in config [:launch :params])}))

(defn- wire-target [source-id target-id]
  (if (= (label source-id) (label target-id)) source-id
      (if (string? source-id) (label target-id) target-id)))

(defn destination-cue-id
  "Return the registered target ID for a carried or held-dark source cue."
  [ctx cue-id]
  (get (:cue-targets ctx) (label cue-id)))

(defn- place
  "How cue-id plays on the target under limit: [:carried id], [:dark id],
  [:twin id] (over the cap), [:unavailable id] (unavailable source forecast)
  or [:dropped]. A held cue with no valid twin has no target ID."
  [ctx {:keys [limit params]} cue-id]
  (let [l (label cue-id)
        carried? (contains? (:carried ctx) l)
        twin (get-in ctx [:twins l :cue :id])
        target (destination-cue-id ctx cue-id)
        capped? (and carried? (some? limit))
        source-count (when capped?
                       (let [count-source (get-in ctx [:source-counts l])]
                         (if (fn? count-source) (count-source params) count-source)))]
    (cond
      (and capped? (nil? source-count)) [:unavailable twin]
      (and source-count (> source-count limit)) [:twin twin]
      carried? [:carried (wire-target cue-id target)]
      (get-in ctx [:dark l]) [:dark (wire-target cue-id target)]
      :else [:dropped])))

(defn- retarget-scope
  "[scope reports lit?] for an auto scope under limit; scope is nil when it
  names nothing the target can hold."
  [ctx where cap scope]
  (let [ids (scope-ids ctx scope)
        limit (:limit cap)
        placed (map #(vector % (place ctx cap %)) ids)
        of (fn [k] (vec (keep (fn [[id [p]]] (when (= k p) id)) placed)))
        kept (vec (keep (fn [[_ [_ id]]] id) placed))
        converted? (not (and (map? scope) (or (contains? scope :cue-ids) (contains? scope "cue-ids"))))
        reports (cond-> []
                  (seq (of :dark)) (conj (assoc where :reason :slot-held-dark :cues (of :dark)))
                  (seq (of :twin)) (conj (assoc where :reason :exceeds-max-lit-on-source :max-lit limit :cues (of :twin)))
                  (seq (of :unavailable)) (conj (assoc where :reason :source-lit-count-unavailable
                                                       :max-lit limit :cues (of :unavailable)))
                  (seq (of :dropped)) (conj (assoc where :reason :cue-not-carried :cues (of :dropped)))
                  (and converted? (seq kept)) (conj (assoc where :reason :scope-listed)))]
    [(when (seq kept) {:cue-ids kept}) reports (boolean (seq (of :carried)))]))

(defn retarget-auto
  "Retarget auto configuration arguments, returning [arguments reports]."
  [ctx where {:keys [configuration] :as arguments}]
  (if (false? (:enabled? configuration))
    [arguments []]
    (let [cap (when-not (:captured-auto? ctx) (source-cap configuration))
          source-scope (:scope configuration)
          [scope top-reports top-lit?] (retarget-scope ctx where cap source-scope)
          sections (:sections configuration)
          results (mapv (fn [i {:keys [config] :as section}]
                          (let [where (assoc where :section (:id section i))
                                effective (sections/effective-config configuration section)
                                section-cap (when-not (:captured-auto? ctx) (source-cap effective))]
                            (if (or (contains? config :scope) (not= section-cap cap))
                              (let [[s r lit?] (retarget-scope ctx where section-cap (:scope effective))]
                                [(when s (assoc-in section [:config :scope] s)) r lit? (nil? s)])
                              [section [] top-lit? false])))
                        (range) sections)
          hold (fn [reports]
                 [(cond-> {:configuration {:enabled? false}} (contains? arguments :at) (assoc :at (:at arguments)))
                  (conj reports (assoc where :reason :held-dark :detail "nothing in scope plays on the target; auto is disabled"))])]
      (cond
        (or (nil? scope) (some #(nth % 3) results))
        (hold (into top-reports (mapcat second) results))
        :else
        (let [reports (into top-reports (mapcat second) results)
              lit? (or top-lit? (some #(nth % 2) results))]
          [(assoc arguments :configuration
                  (cond-> (assoc configuration :scope scope)
                    (seq sections) (assoc :sections (mapv first results))))
           (cond-> reports (not lit?) (conj (assoc where :reason :all-slots-dark)))])))))

(defn- instance-addressed? [event]
  ;; A registry :action/run addresses no instance (#1326); lowering it here,
  ;; without its :action, would throw.
  (and (not (#{:action/run "action/run"} (:op event)))
       (events/instance-target? (events/normalize-action (select-keys event [:op :target])))))

(defn- source-instance-reference?
  [ctx event]
  (or (some? (:instance-id event))
      (when (instance-addressed? event)
        ;; Canonical selectors can name either a running instance or an authored definition.
        (some (fn [id]
                (let [id (label id)]
                  (and (not (contains? (:source-cues ctx) id))
                       (not (contains? (:source-effect-ids ctx) id)))))
              (get-in event [:select :ids])))))

(defn- launch-event
  "[event reports] for one scheduled event or launch_cue arguments; event is
  nil when it is refused."
  [ctx where source event]
  (let [where (cond-> where (:id event) (assoc :event (:id event)))
        cue-id (:cue-id event)
        selector (get-in event [:launch :selector])
        [placed _] (when cue-id (place ctx nil cue-id))]
    (cond
      (#{:macro/run :macro/stop} (keyword (:op event))) [nil [(assoc where :reason :macro-not-carried)]]
      (source-instance-reference? ctx event) [nil [(assoc where :reason :instance-reference)]]
      (= :dropped placed) [nil [(assoc where :reason :cue-not-carried :cues [cue-id])]]
      (some? (get-in event [:launch :targets])) [nil [(assoc where :reason :named-fixtures)]]
      (= :dark placed)
      ;; A held-dark launch has no fixture selection to resolve.
      [(cond-> event (some? selector) (update :launch dissoc :selector))
       [(assoc where :reason :slot-held-dark :cues [cue-id])]]
      (map? selector)
      (let [heads (try (targets/resolve-ids source selector) (catch clojure.lang.ExceptionInfo _ nil))
            role (when (seq heads) (role-of (:groups (roles/role-map (:rig source))) heads))]
        (if (and role (contains? (roles/groups (get-in ctx [:target-model :rig])) (keyword (name role))))
          [(assoc-in event [:launch :selector] (roles/selector role)) []]
          [nil [(assoc where :reason (if role :role-absent :no-matching-role))]]))
      :else [event []])))

(defn- instance-selector-target [ctx id]
  (let [name (label id)
        cue (get-in ctx [:cue-targets name])
        effect (get-in ctx [:effect-targets name])]
    (cond
      (and cue effect (not= (label cue) (label effect))) ::ambiguous
      (and cue (nil? effect) (contains? (get-in ctx [:target-names :effects]) (label cue))) ::ambiguous
      (and effect (nil? cue) (contains? (get-in ctx [:target-names :cues]) (label effect))) ::ambiguous
      :else (or cue effect))))

(defn- target-event
  "Keep the logged address on a carried definition. Canonical instance
  selectors match both cues and effects, so refuse an ambiguous alias."
  [ctx where source event]
  (let [[event reports] (launch-event ctx where source event)]
    (if-not event
      [nil reports]
      (let [where (cond-> where (:id event) (assoc :event (:id event)))
            op (keyword (:op event))
            instance? (instance-addressed? event)
            cue-target (partial get (:cue-targets ctx))
            effect-target (partial get (if instance? (:effect-targets ctx) (:effect-launch-targets ctx)))
            cue (some-> (:cue-id event) label cue-target)
            effect (some-> (:effect-id event) label effect-target)
            select-ids (get-in event [:select :ids])
            select-target (case op
                            :cue/launch (comp cue-target label)
                            :effect/launch (comp effect-target label)
                            (when instance? (partial instance-selector-target ctx)))
            mapped (when (and select-target (seq select-ids)) (mapv select-target select-ids))
            shorthand (when instance? (or (:cue-id event) (:effect-id event)))
            failure (cond
                      (and (:effect-id event) (nil? effect)) :effect-not-carried
                      (or (some #{::ambiguous} mapped)
                          (and shorthand (= ::ambiguous (instance-selector-target ctx shorthand))))
                      :ambiguous-destination-selector
                      (some nil? mapped) (if (= :effect/launch op) :effect-not-carried :cue-not-carried))]
        (if failure
          [nil (conj reports (assoc where :reason failure))]
          [(cond-> event
             cue (update :cue-id wire-target cue)
             effect (update :effect-id wire-target effect)
             mapped (assoc-in [:select :ids] (mapv wire-target select-ids mapped)))
           reports])))))

(defn- source-launch
  "Freeze the scheduler's source candidates before mapping IDs.
  First keeps its source winner. Candidate order must stay stable."
  [ctx where source event scoped?]
  (let [action (try (->> (events/normalize-action (dissoc (data/normalize-json event) :id :label :intent :group :on-failure :until :guard :check :rank :optional :late-beats))
                         events/validate-action
                         (events/resolve-references source))
                    (catch clojure.lang.ExceptionInfo _ nil))
        op (:op action)
        pick (get-in action [:select :pick] :random)
        effect? (= :effect/launch op)
        mapping (if effect? (:effect-launch-targets ctx) (:cue-targets ctx))
        candidates (when action (events/candidates source action))
        selected (if (= :first pick) (take 1 candidates) candidates)
        carried (filterv #(contains? mapping (label %)) selected)
        omitted (filterv #(not (contains? mapping (label %))) selected)
        mapped (mapv (comp mapping label) carried)
        dark (when-not effect? (filterv #(contains? (:dark ctx) (label %)) carried))
        selector? (some? (get-in event [:launch :selector]))
        explicit-ids (when-not scoped? (into {} (map (juxt label identity)) (get-in event [:select :ids])))
        reports (cond-> []
                  (seq omitted) (conj (assoc where :reason (if effect? :effect-not-carried :cue-not-carried)
                                              (if effect? :effects :cues) omitted)))]
    (cond
      (nil? candidates) [nil [(assoc where :reason :invalid-source-selector)]]
      (empty? candidates) [nil [(assoc where :reason :empty-source-selector)]]
      (and (= :random pick) (seq omitted))
      [nil (conj reports (assoc where :reason :selector-choice-not-portable))]
      (empty? carried) [nil reports]
      (> (count carried) events/selector-limit)
      [nil (conj reports (assoc where :reason :selector-candidate-limit :count (count carried)))]
      (not= mapped (vec (sort-by pr-str mapped)))
      [nil (conj reports (assoc where :reason :selector-order-not-portable))]
      (and selector? (seq dark) (not= (count dark) (count carried)))
      [nil (conj reports (assoc where :reason :mixed-dark-launch-selector :cues dark))]
      :else [(cond-> (assoc event :select (assoc (select-keys (:select action) [:pick])
                                                :ids (mapv #(get explicit-ids (label %) %) carried)))
               (and selector? (seq dark)) (update :launch dissoc :selector))
             (cond-> reports (seq dark) (conj (assoc where :reason :slot-held-dark :cues dark)))])))

(defn- scheduled-event [ctx where source event]
  (let [where (cond-> where (:id event) (assoc :event (:id event)))
        op (keyword (:op event))
        scoped? (some #(contains? (:select event) %) [:categories :page-id])
        shorthand? (some some? ((juxt :cue-id :effect-id :instance-id) event))]
    (cond
      (= :auto/configure op)
      (if (map? (:request event))
        (let [[args reports] (retarget-auto ctx where {:configuration (:request event)})]
          [(assoc event :request (:configuration args)) reports])
        [nil [(assoc where :reason :invalid-auto-request)]])

      (and (instance-addressed? event) (or scoped? (and (not shorthand?) (empty? (get-in event [:select :ids])))))
      ;; The source's active instances at the future schedule line are unknown.
      [nil [(assoc where :reason :instance-scope-not-portable)]]

      (and (#{:cue/launch :effect/launch} op) (or scoped? (not shorthand?)))
      (let [[narrowed reports] (source-launch ctx where source event scoped?)]
        (if narrowed
          (let [[event placement-reports] (target-event ctx where source narrowed)]
            [event (into reports placement-reports)])
          [nil reports]))

      :else (target-event ctx where source event))))

(def ^:private read-only-tools #{"inspect_show" "inspect_schedule" "inspect_lighting"})

(defn- retarget-call [ctx source decision-id {:keys [id name arguments] :as call}]
  (let [where {:kind :call :decision decision-id :call (or id name) :tool name}
        [arguments reports]
        (case name
          "configure_auto" (retarget-auto ctx where arguments)
          "schedule_events" (let [results (mapv #(scheduled-event ctx where source %) (:events arguments))
                                  kept (into [] (keep first) results)
                                  reports (vec (mapcat second results))]
                              (if (seq kept)
                                [(assoc arguments :events kept) reports]
                                [nil (conj reports (assoc where :reason :no-event-carried))]))
          "launch_cue" (target-event ctx where source arguments)
          "cancel_scheduled" (if (some? (get-in arguments [:destination :instance-id]))
                               [nil [(assoc where :reason :instance-reference)]]
                               [arguments []])
          ("stop_instance" "set_parameter") [nil [(assoc where :reason :instance-reference)]]
          ;; A registry action carries no show IDs (#1326).
          "run_action" [arguments []]
          (if (read-only-tools name)
            (if (and (= "inspect_lighting" name) (some? (:group-id arguments)))
              [(dissoc arguments :group-id) [(assoc where :reason :group-filter-dropped)]]
              [arguments []])
            [nil [(assoc where :reason :unsupported-tool)]]))
        leftover (when arguments (seq (filter (:identifiers ctx) (identifier-values arguments))))
        placed (when (and arguments (not leftover)) (seq (positions-in (:positions ctx) arguments)))]
    (cond
      leftover [nil (conj reports (assoc where :reason :fixture-reference :count (count leftover)))]
      placed [nil (conj reports (assoc where :reason :world-space :detail "names a position in source metres"))]
      :else [(when arguments (assoc call :arguments arguments)) reports])))

(defn retarget-decision
  "{:decision {:id :calls} :report [...]} for decision ({:id or :run-id,
  :calls [{:id :name :arguments}]}) retargeted with ctx from prepare."
  [ctx source decision]
  (let [decision-id (or (:id decision) (:run-id decision))
        results (mapv #(retarget-call ctx source decision-id %) (:calls decision))]
    {:decision {:id decision-id :calls (into [] (keep first) results)}
     :report (vec (mapcat second results))}))

(defn retarget-suggestion
  "A recorded agent suggestion (tolglow.rehearsal.agent-script/suggestion)
  with its calls retargeted, for replay through the same agent path."
  [ctx source suggestion]
  (assoc suggestion :calls (get-in (retarget-decision ctx source suggestion) [:decision :calls])))

(defn- all-definitions [{:keys [definitions dark twins]}]
  (let [slots (concat (vals dark) (vals twins))]
    {:effects (into (vec (:effects definitions)) (map :effect) slots)
     :cues (into (vec (:cues definitions)) (map :cue) slots)}))

(defn target-model
  "The target show model with the lifted effects and cues and every dark
  slot published. Existing destination definitions and their versions are
  preserved. Occupied names use the IDs chosen in prepare."
  [ctx]
  (let [{:keys [effects cues]} (all-definitions ctx)]
    (as-> (:target-model ctx) m
      (reduce #(update %1 :registry registry/publish :effects %2) m effects)
      (reduce #(update %1 :registry registry/publish :cues %2) m cues))))

(defn- check-private [ctx record]
  (let [ids (seq (filter (:identifiers ctx) (identifier-values record)))
        places (seq (positions-in (:positions ctx) record))]
    (when (or ids places (some #(and (map-entry? %) (#{:position :spatial-volume} (key %))) (tree-seq coll? seq record)))
      (throw (ex-info "A retargeted record would carry rig identifiers or source positions"
                      {:identifiers (count ids) :positions (count places)})))
    record))

(defn retarget
  "The retargeted record for decisions made on source-model, onto target (a
  reference rig ID or a show model)."
  [source-model target decisions]
  (let [ctx (prepare source-model target)
        results (mapv #(retarget-decision ctx source-model %) decisions)
        {:keys [effects cues]} (all-definitions ctx)
        record {:schema schema
                :vocabulary (:version roles/vocabulary)
                :signature-version reference/signature-version
                :source (:source ctx)
                :target (:target ctx)
                :roles (:roles ctx)
                :definitions {:effects (vec (sort-by (comp label :id) effects))
                              :cues (vec (sort-by (comp label :id) cues))
                              :dark (vec (sort-by label (map (comp :id :cue) (concat (vals (:dark ctx)) (vals (:twins ctx))))))}
                :decisions (mapv :decision results)
                :report (into (vec (:report ctx)) (mapcat :report) results)}]
    (check-private ctx (assoc record :digest (replay/digest record)))))

(defn summary
  "One line per report entry, for the REPL and a review."
  [record]
  (str/join "\n" (for [{:keys [kind id decision call section reason cues role held]} (:report record)]
                   (str (clojure.core/name kind) " " (label (or id call)) (when decision (str " in " decision))
                        (when section (str " section " (label section)))
                        ": " (clojure.core/name reason)
                        (when role (str " " (label role)))
                        (when held " (held dark)")
                        (when (seq cues) (str " (" (str/join ", " (map label cues)) ")"))))))
