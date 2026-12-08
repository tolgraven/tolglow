(ns tolglow.spatial
  "Show-owned spatial bindings, event delivery and query inputs. Physics and
  emitted light contacts come from Afterglow; durable show state contains data only."
  (:require [afterglow.control.model :as control]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.operator-owned :as operator-owned]
            [afterglow.reactive :as graph]
            [afterglow.render.frame :as render]
            [afterglow.runtime.events :as staging]
            [afterglow.spatial :as physics]
            [afterglow.spatial.field :as field]
            [afterglow.time :as time]
            [tolglow.autopilot.signal :as signal]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.capability :as capability]
            [tolglow.effects.prefabs :as prefabs]
            [tolglow.rig.surfaces :as surfaces]
            [tolglow.spatial.actions :as actions]
            [tolglow.spatial.cues :as cues]
            [tolglow.spatial.sampling :as sampling]
            [tolglow.spatial.targets :as targets]))

(def state-path [:extensions ::world])

(defn body [context [_ id]] (get-in @(:db context) [:variables :spatial :signals id]))

(defn scene [context _] (get-in @(:db context) [:variables :spatial :signals] {}))

(defn members [context [_ id]] (get-in @(:db context) [:variables :spatial :members id] #{}))

(defn register! [system existing]
  (let [ids (into #{} (map (juxt :kind :id)) (:registrations existing))]
    (doseq [[id handler parent] [[:spatial/scene scene #'scene] [:spatial/body body #'body] [:spatial/members members #'members]]
            :when (not (ids [:sub id]))]
      (graph/reg-sub! system id handler {:kind :sub :id id :implementation {:type :var :symbol (str (symbol parent))}}))))

(defn settings [s]
  (when-not (and (map? s) (every? #{:enabled? :run-when :bounds :gravity :volumes :bindings} (keys s))
                 (boolean? (:enabled? s false)) (#{:demand :enabled} (:run-when s :demand)))
    (throw (ex-info "Invalid spatial show settings" {:settings s})))
  (physics/validate! (select-keys s [:bounds :gravity :volumes]))
  (actions/validate-bindings! (:bindings s {}))
  (doseq [[id volume] (:volumes s) :when (contains? volume :radius-source)]
    (when-not (and (#{:ball :sphere} (:shape volume)) (signal/valid? (:radius-source volume)))
      (throw (ex-info "A radius source needs a numeric signal on a sphere or ball" {:volume-id id}))))
  s)

(defn edit-settings [current patch]
  (settings
    (reduce (fn [s k]
              (if-not (contains? patch k) s
                (let [changes (get patch k)]
                  (when-not (map? changes) (throw (ex-info "Edit spatial entries by ID" {:key k})))
                  (assoc s k (reduce-kv (fn [entries id spec]
                                         (if (nil? spec) (dissoc entries id) (assoc entries id spec)))
                                       (get current k {}) changes)))))
            (merge current patch) [:volumes :bindings])))

(defn- consumes-events? [subscriber]
  (let [{:keys [type category]} (:match subscriber)]
    (and (:enabled? subscriber true) (or (nil? category) (= :spatial category))
         (or (nil? type) (= "spatial" (namespace type))))))

(defn- scene-config [settings model clock]
  (let [config (select-keys settings [:bounds :gravity :volumes])
        bounds (:bounds config physics/default-bounds)
        room-radius (* 0.5 (reduce min (map - (:max bounds) (:min bounds))))]
    (reduce-kv (fn [c id {:keys [radius-source shape]}]
                 (if (some? radius-source)
                   (assoc-in c [:volumes id :radius]
                             (max (if (= :ball shape) (min room-radius 1.0e-6) 0.0)
                                  (min (if (= :ball shape) room-radius Double/MAX_VALUE)
                                       (signal/value model radius-source {:start-clock clock})))) c))
               config (:volumes config))))

(defn selection-members
  "A launch can select fixtures even before anyone watches the volume. Sampling
  uses the last simulated instant without advancing bodies or dispatching events."
  [model payload now]
  (let [members (get-in model [:variables :spatial :members])
        launch (:launch payload)
        selector (or (:selector launch) (when-not (contains? launch :targets)
                                          (get-in model [:registry :cues (:cue-id payload) :selector])))
        settings (get-in model [:settings :spatial])]
    (cond
      (not (and (:volume-id selector) (#{:cue/launch :effect/launch} (:op payload)))) members
      (some? (get-in model [:variables :spatial :signals (:volume-id selector) :cue-id]))
      (select-keys members [(:volume-id selector)])
      (not (:enabled? settings)) {}
      :else
      (let [id (targets/volume-id (:volumes settings) (:volume-id selector))
            volume (get-in settings [:volumes id])]
        (cond
          (nil? volume) {}
          (= :hdr (:shape volume)) (select-keys members [id])
          :else
          (let [prior (get-in model state-path)
                clock (assoc (time/frame-clock model) :time-ms now :epoch (:epoch model))
                config (scene-config (assoc settings :volumes {id volume}) (assoc model :time-ms now) (or (:start-clock prior) (signal/origin model clock)))
                body (get-in prior [:bodies id])
                saved (when body {:bodies {id body}})]
            (:members (physics/advance (physics/rebase saved clock) config clock (get-in model [:rig :fixtures]) {}))))))))

(def ^:dynamic *prepared-launches*
  "Admission work a show owner prepared ahead of quantised launches (#918),
  bound for its own cycle only: {:lookup (fn [command-id]) returning a
  prepare-launch result, a keyword saying why there is none (:not-ready,
  :unpreparable) or nil for a launch nobody prepared, :outcome (fn
  [command-id outcome])}. Unbound, as in every other caller, launches are
  admitted inline."
  nil)

(defn- launch-selector [model {:keys [launch cue-id]}]
  (or (:selector launch) (when-not (contains? launch :targets) (get-in model [:registry :cues cue-id :selector]))))

(defn- launch-basis
  "What target resolution reads besides the command: the show epoch, the
  rig and the cue, compared by identity, and for group selectors the scene
  group membership and the rig's declared fixture roles (#858), compared by
  value (scene feedback rewrites the maps; a role edit can keep the fixtures)."
  [model command]
  (let [selector (launch-selector model command)]
    [(:epoch model) (get-in model [:rig :fixtures]) (get-in model [:registry :cues (:cue-id command)])
     (when (and (map? selector) (contains? selector :group-id))
       [(update-vals (get-in model [:extensions :tolglow.lighting-scenes/control :groups] {}) :fixture-ids)
        (get-in model [:rig :roles])])]))

(defn- launch-key
  "What resolution and the capability verdict read from the command itself.
  Launch parameters are left out: admission reads them inline, so a host may
  still set them as the launch fires (a staged cue does, #477)."
  [command]
  (-> (select-keys command [:op :cue-id :effect-id :launch])
      (update :launch #(not-empty (dissoc % :params)))))

(defn- launched-definition [model {:keys [op cue-id effect-id]}]
  (if (= :cue/launch op)
    (when-let [{:keys [effect-id effect-version]} (get-in model [:registry :cues cue-id])]
      (if effect-version
        (or (get-in model [:registry :versions [:effects effect-id effect-version]])
            (let [current (get-in model [:registry :effects effect-id])]
              (when (= effect-version (:version current)) current)))
        (get-in model [:registry :effects effect-id])))
    (get-in model [:registry :effects effect-id])))

(defn prepare-launch
  "Work out ahead, from a committed `model`, what admitting a quantised
  launch of `command` reads only from its rig, scene groups and cue (#918):
  the resolved launch targets and the capability verdict for the effect the
  cue runs now. Nil when admission reads more than that (a volume selector
  follows moving bodies; a retried command ID returns its receipt) or when
  resolution fails; inline admission then does all of it, and reports any
  error. `index` is a delay of the rig index, shared by a batch."
  ([model command] (prepare-launch model command (delay (capability/rig-index (get-in model [:rig :fixtures])))))
  ([model command index]
   (let [id (:command-id command)
         selector (launch-selector model command)
         definition (launched-definition model command)]
     (when (and (#{:cue/launch :effect/launch} (:op command)) (some? id) (map? definition)
                (nil? (get-in model [:control :history id]))
                (not (and (map? selector) (contains? selector :volume-id))))
       (when-let [scoped (try (targets/resolve-command model command (get-in model [:variables :spatial :members]))
                              (catch clojure.lang.ExceptionInfo _ nil))]
         {:command-id id :basis (launch-basis model command) :key (launch-key command)
          ;; resolve-command adds exactly these two launch fields when it resolves a selector.
          :resolved (when-not (identical? scoped command) (select-keys (:launch scoped) [:selector :targets]))
          :verdict (capability/launch-verdict definition (get-in scoped [:launch :targets]) scoped
                                              (get-in model [:rig :fixtures]) index)})))))

(defn- basis-current? [[epoch fixtures cue members] [epoch' fixtures' cue' members']]
  (and (= epoch epoch') (identical? fixtures fixtures') (identical? cue cue') (= members members')))

(defn- resolution-current?
  "True when a prepare-launch result's target resolution read exactly what
  admitting `command` against `model` reads."
  [prepared model command]
  (and (nil? (get-in model [:control :history (:command-id command)]))
       (= (:key prepared) (launch-key command))
       (basis-current? (:basis prepared) (launch-basis model command))))

(defn prepared-stale?
  "True when target resolution or the capability verdict from a
  prepare-launch attempt needs to be worked out again."
  [prepared model command]
  (or (not (resolution-current? prepared model command))
      (not (identical? (get-in prepared [:verdict :definition]) (launched-definition model command)))))

(defn launch-inputs
  "Model inputs that can change the work for a waiting grid launch (#918).
  They can be compared before the worker finishes, even for an attempt that
  could not resolve a cue, definition or group."
  [model command]
  [(launch-basis model command) (launched-definition model command)])

(defn same-launch-inputs?
  "Compare the inputs captured for two attempts at the same waiting launch."
  [[basis definition] [previous-basis previous-definition]]
  (and (basis-current? basis previous-basis) (identical? definition previous-definition)))

(defn- prepared-launch
  "The launch of `command` as prepared ahead (#918), when the owner bound
  one and everything it read is unchanged: {:command scoped :verdict v}.
  Otherwise nil, and the launch is admitted inline."
  [model command]
  (when-let [{:keys [lookup outcome]} *prepared-launches*]
    (when-let [id (when (#{:cue/launch :effect/launch} (:op command)) (:command-id command))]
      (let [ahead (lookup id)]
        (cond
          (nil? ahead) nil
          (keyword? ahead) (do (outcome id ahead) nil)
          (resolution-current? ahead model command)
          {:command (if-let [{:keys [selector targets]} (:resolved ahead)]
                      (update command :launch assoc :selector selector :targets targets)
                      command)
           :verdict (:verdict ahead)}
          :else (do (outcome id :stale) nil))))))

(defn- note-prepared!
  "Count the admission outcome after the capability check."
  [command scoped admitted verdict]
  (let [instance (get-in admitted [:model :instances (get-in admitted [:ack :instance-id])])]
    ((:outcome *prepared-launches*) (:command-id command)
     (cond
       (or (not= :accepted (get-in admitted [:ack :status])) (nil? instance)) :rejected
       (capability/verdict-applies? verdict instance scoped (get-in admitted [:model :rig :fixtures])) :installed
       :else :verdict-stale))))

(defn- note-refused! [command-id]
  (when-let [{:keys [lookup outcome]} *prepared-launches*]
    (when (and (some? command-id) (some? (lookup command-id)))
      (outcome command-id :refused))))

(defn- captured [model effect]
  (if (contains? effect :imported-prefabs) effect (prefabs/capture (prefabs/catalog model) effect)))

(defn- pinned-effect-errors
  "A show from an older owner may keep a superseded effect revision that does
  not compile (#703). A cue that pins it could launch it, and `persistence`
  refuses such a show, so the pin is an error at the cue's :effect-version."
  [model {:keys [effect-id effect-version]}]
  (let [effect (get-in model [:registry :versions [:effects effect-id effect-version]])]
    (when (and effect (not= effect-version (get-in model [:registry :effects effect-id :version])))
      (when-let [errors (not-empty (compiler/definition-errors :effects (captured model effect)))]
        [{:path [:effect-version] :effect-errors errors
          :message (str "Pinned effect revision " effect-version " does not compile: " (:message (first errors)))}]))))

(def ^:dynamic *checked*
  "A publication the owner has already checked (`tolglow.show.publication/check`):
  {:captured definition :errors period-errors}. `publication-errors` reuses its
  verdict for that definition instead of validating and compiling it again
  (#784). Bound only by the owner around its own command, never from a payload."
  nil)

;; Bound only by the show owner around its own command, never from a payload.
(def ^:dynamic *owner-checked*
  "The command envelope the show owner has already passed through
  `operator-owned/refusal` against this model with this source. `apply-command`
  skips its own check for that identical envelope (#940)."
  nil)

(defn- publication-errors
  "Tolglow's definition checks for a new :registry/publish or :cue/put, which
  Afterglow's structural publish does not run: the definition must validate, an
  effect must compile and a cue may not pin a revision that does not, so no
  saved show can hold a definition `persistence` refuses (#703). Replays of a
  recorded command keep their original receipt."
  [model {:keys [op kind definition cue command-id]}]
  (when (nil? (get-in model [:control :history command-id]))
    (let [[kind definition] (case op :registry/publish [kind definition] :cue/put [:cues cue] nil)]
      (when (map? definition)
        (let [definition (cond->> definition (= :effects kind) (captured model))
              checked *checked*]
          (not-empty (or (not-empty (if (and checked (= definition (:captured checked)))
                                      (:errors checked)
                                      (compiler/definition-errors kind definition {:publication? true})))
                         (when (= :cues kind) (pinned-effect-errors model definition)))))))))

(defn apply-command
  "Resolve a cue's selected fixture scope on every Tolglow control surface,
  including subscriber callbacks, composition steps and simulated admissions.
  Every such launch also passes the synchronized aim path launch checks and
  stretches a musical arrival the current tempo makes too fast for the heads.
  Explicit targets that name a head lacking a written attribute are refused,
  and heads the capability filter skips are reported (#688).
  A :registry/publish or :cue/put whose definition fails Tolglow validation or
  compilation, or a cue pinning an effect revision that does not compile, is
  rejected with code :invalid-definition and the errors' definition paths."
  ([model command] (apply-command model command nil))
  ([model command authority]
   (if-let [owned (when-not (identical? command *owner-checked*) (operator-owned/refusal model command))]
     ;; Every Tolglow surface reaches here: subscribers, macro slots, scene
     ;; drafts, audio returns and the show owner itself (#479).
     {:model model :events []
      :ack (merge (select-keys model [:show-id :epoch :revision]) {:command-id (:command-id command)} owned)}
   (if-not (#{:cue/launch :effect/launch} (:op command))
     (if-let [errors (publication-errors model command)]
       (control/apply-domain-command
        model command
        (fn [_ _] (throw (ex-info (:message (first errors))
                                  {:control/error :invalid-definition :details {:errors errors}}))))
       (if authority (control/apply-command model command authority)
           (control/apply-command model command)))
     (let [refusal (when-not (get-in model [:control :history (:command-id command)])
                     (aim-paths/launch-problem model command aim-paths/*committed-values*))
           ahead (when-not refusal (prepared-launch model command))
           prepared (cond
                      refusal
                      (let [[code message] refusal]
                        (note-refused! (:command-id command))
                        {:ack (merge (select-keys model [:show-id :epoch :revision])
                                     {:command-id (:command-id command) :status :rejected :code code :message message})})
                      ahead {:command (:command ahead)}
                      :else
                      (try
                        (let [members (selection-members model command (:time-ms command (:time-ms model)))]
                          {:command (targets/resolve-command model command members)})
                        (catch clojure.lang.ExceptionInfo error
                          {:ack (merge (select-keys model [:show-id :epoch :revision])
                                       {:command-id (:command-id command) :status :rejected :code :invalid-target
                                        :message (ex-message error) :details (ex-data error)})})))]
       (if-let [scoped (:command prepared)]
         (let [result (control/apply-command model scoped)
               verdict (:verdict ahead)
               admitted (capability/admit-launch model scoped result verdict)
               id (get-in admitted [:ack :instance-id])
               selector (get-in scoped [:launch :selector])
               ;; A group blackout's mask follows the selector its launch used (#479).
               admitted (cond-> admitted
                          (and id selector (get-in admitted [:model :instances id :definition :blackout-mask?]))
                          (assoc-in [:model :instances id :selector] selector))]
           (when ahead (note-prepared! command scoped admitted verdict))
           (targets/remember (aim-paths/stretch-launch admitted model scoped) scoped))
         {:model model :events [] :ack (:ack prepared)}))))))

(defn- stage [model events]
  (reduce (fn [m e] (staging/collect m :spatial {:kind :volume :id (:volume-id e)} [e])) model events))

(defn clear-session [model]
  (cond-> model
    (get-in model cues/run-path) (update :extensions dissoc (last cues/run-path))
    (get-in model state-path) (update :extensions dissoc ::world)
    (get-in model actions/run-path) (update :extensions dissoc (last actions/run-path))
    (get-in model [:variables :spatial]) (update :variables dissoc :spatial)))

(defn restore [model ids epoch]
  (cond-> (cues/restore (actions/restore model ids epoch) ids)
    (get-in model state-path) (assoc-in (conj state-path :epoch) epoch)))

(defn- venue-optics [rig]
  (let [{:keys [width height depth]} (merge {:width 12 :height 5 :depth 10} (:room rig))]
    {:range-m (Math/hypot (Math/hypot width depth) height)
     :surfaces (surfaces/receivers rig)}))

(defn- optical-observations [before model]
  (let [rig (:rig model)
        prior (get-in before [:spatial-cache :optics])
        cached (when (identical? rig (:rig prior)) prior)
        previous (when (and (= (get-in before [:model :epoch]) (:epoch model))
                            (identical? (get-in before [:model :rig]) rig))
                   (:output before))
        extinction (get-in previous [:atmosphere :extinction-per-m] 0.0)
        venue (or (:venue cached) (venue-optics rig))
        options (if (and cached (= extinction (:extinction cached))) (:options cached)
                    (field/prepare-observations (assoc venue :extinction-per-m extinction)))
        compact (:compact previous)
        order (:target-order compact)
        index (when compact
                (if (identical? order (get-in cached [:index :order])) (:index cached)
                    (render/compact-index order)))
        frame (if (and compact (nil? (:values previous)))
                (field/compact-observations options index compact)
                (assoc options :values (:values previous)))]
    {:cache {:rig rig :venue venue :extinction extinction :options options :index index}
     :frame frame}))

(defn- live-settings [original active previous]
  (if (empty? active)
    original
    (let [overlays (into {} (keep (fn [[id {:keys [volume]}]] (when volume [id volume]))) active)
          settings (-> (if (:enabled? original) original (select-keys original [:bounds :gravity]))
                       (assoc :enabled? true :run-when :enabled)
                       (update :volumes merge overlays))]
      (if (= settings previous) previous settings))))

(defn- volume-errors [model fields now]
  (for [[key {:keys [instance-id error]}] (:views fields)
        :when (and error (not= error (get-in model [:variables :spatial :signals key :error])))]
    {:type :spatial/invalid-volume :volume-id key :instance-id instance-id :time-ms now :message error}))

(defn- optical-volume? [volume]
  (some #{:beam :aimable} (:selection volume)))

(defn- optical-sampler [rig frame active]
  (if (next (filter (comp optical-volume? :volume) (vals active)))
    (field/sampler rig frame)
    #(field/sample % rig frame)))

(defn- linked-controls [model before]
  (let [view (:modulation-view before)
        fields (get-in before [:parameter-samples :spatial-overrides])]
    (if (and (seq fields) (= (:epoch model) (get-in before [:model :epoch])))
      (let [authored-sources #(get-in % [:instances %2 :definition :spatial-volume :sources])
            retain (fn [indexed id values]
                     (let [current (authored-sources model id)
                           prior (authored-sources (:model before) id)]
                       (reduce-kv (fn [m param value]
                                    (if (and (contains? current param) (= (current param) (get prior param)))
                                      (assoc-in m [id param] value) m))
                                  indexed values)))]
        (assoc view :linked-overrides (reduce-kv retain (:overrides view {}) fields)))
      view)))

(defn- candidate-fields
  "The fields of the spatial cues if the engine accepts this frame's pending
  hot reloads, or nil when they would read as the committed fields do. A cue
  differs when its own revision is pending or when its sources read samples
  that follow another cue's revision. They reuse this frame's bodies, members
  and leases, which follow the revisions the cues run, and commit nothing."
  [model before now candidates candidate-view old-cache fields physical sample]
  (when (or (seq candidates) (and candidate-view (not= candidate-view (:modulation-view before))))
    (let [view (linked-controls model (assoc before :modulation-view candidate-view))
          active (cues/volumes (assoc model :time-ms now) view (:settings old-cache) candidates)
          candidate (cues/frame-fields (assoc model :time-ms now) active physical sample)
          inputs #(into {} (remove (comp empty? val)) (select-keys % [:groups :overrides :aims]))]
      (when (not= (inputs candidate) (inputs fields)) candidate))))

(defn advance
  "Advance the show's volumes for one frame. The optional field sampler from
  tolglow.spatial.sampling splits a large patch across its workers and returns
  the fields of the serial path.

  Every cue reads the definition it runs, so the model this commits is the
  one a show without pending hot reloads commits. `candidates` names the
  instances whose pending revision the engine attempts this frame, and
  `candidate-view`, given only while some reload is pending, is the
  modulation view of the frame that accepts every one. `:candidate-fields`
  are the frame inputs and masks for that outcome, or nil when they equal the
  committed `:fields`, which serve the frame that keeps the running
  revisions. `:candidate-view` is the `[:variables :spatial]` view of that
  outcome; the owner publishes it with `accept-candidate` if the engine
  accepts it. Member leases,
  bodies, contacts and events follow an accepted revision from the next frame."
  [model before now graph command & [sampler {:keys [candidates candidate-view]}]]
  (let [original (get-in model [:settings :spatial])
        old-cache (:spatial-cache before)
        active (cues/volumes (assoc model :time-ms now) (linked-controls model before) (:settings old-cache))
        model (cues/reconcile model active now command)
        s (live-settings original active (:settings old-cache))
        prior (get-in model state-path)
        clock (assoc (time/frame-clock model) :time-ms now :epoch (:epoch model))]
    (cond
      (not (:enabled? s))
      (if (or prior (get-in model actions/run-path))
        (let [result (physics/advance prior {} clock [] {})]
          {:model (-> (actions/apply-frame model result {} now command) (stage (:events result)) clear-session)})
        {:model model})

      (and (not= :enabled (:run-when s)) (not-any? #(:enabled? % true) (vals (:bindings s)))
           (not-any? consumes-events? (get-in model [:event-subscribers :subscribers]))
           (not (graph/demanded? graph #{:spatial/scene :spatial/body :spatial/members})))
      ;; A removed binding must still relinquish its ownership on this tick.
      {:model (if (get-in model actions/run-path)
                (actions/apply-frame model {:members {} :signals {} :events []} {} now command) model)
       :cache {:suspended? true}}

      :else
      (let [fixtures (get-in model [:rig :fixtures])
            rig (if (identical? fixtures (:fixtures old-cache)) (:rig old-cache) (physics/prepare-rig fixtures))
            start (or (get-in prior [:start-clock]) (signal/origin model clock))
            dynamic? (if (identical? s (:settings old-cache)) (:dynamic? old-cache)
                         (boolean (some :radius-source (vals (:volumes s)))))
            scene (if (and (identical? s (:settings old-cache)) (not dynamic?)) (:scene old-cache)
                    (physics/prepare (if dynamic? (scene-config s (assoc model :time-ms now) start) s)))
            contacts (when (and (= (:epoch model) (get-in before [:model :epoch]))
                                (identical? fixtures (get-in before [:model :rig :fixtures])))
                       (get-in before [:output :hdr-contacts]))
            prior (if (and prior (:suspended? old-cache)) (physics/rebase prior clock) prior)
            result (physics/advance prior scene clock rig contacts)
            observations (delay (optical-observations before model))
            optical-sample (delay (optical-sampler rig (:frame @observations) active))
            split? (sampling/parallel? sampler (count fixtures))
            kept (let [cached (:slices old-cache)]
                   (when (and cached (identical? rig (:rig cached)) (= (:partitions sampler) (:parts cached)))
                     cached))
            slices (delay (or kept (sampling/partition-rig fixtures rig (:partitions sampler))))
            split-optical (delay (mapv #(optical-sampler (:rig %) (:frame @observations) active)
                                       (:optical @slices)))
            sample (fn [volume]
                     (cond
                       (and split? (:sliced? @slices))
                       (sampling/sample sampler @slices volume (when (optical-volume? volume) @split-optical))
                       (optical-volume? volume) (@optical-sample volume)
                       :else (field/positions volume rig)))
            ;; Sampling is a pure function of the volume within one frame. While
            ;; a reload is pending, a candidate volume equal to a committed one
            ;; reuses its fields instead of sampling the patch again.
            sample (if-not candidate-view sample
                     (let [sampled (volatile! {})]
                       (fn [volume]
                         (if-let [hit (find @sampled volume)] (val hit)
                           (let [fields (sample volume)] (vswap! sampled assoc volume fields) fields)))))
            fields (when (seq active) (cues/frame-fields (assoc model :time-ms now) active result sample))
            candidate (candidate-fields model before now candidates candidate-view old-cache
                                        fields result sample)
            events (into (:events result) (volume-errors model fields now))
            ;; Invalid candidate volumes are reported if the engine accepts
            ;; their revision; their view then carries the error, so the next
            ;; frame would not report it again.
            candidate-events (when candidate (vec (remove (set events) (volume-errors model candidate now))))
            signal-view (fn [fields events]
                          (cond-> (assoc (select-keys result [:members :signals :dropped-ms]) :events events)
                            fields (update :signals #(merge-with merge % (:views fields)))
                            fields (update :members merge (:members fields))))
            view (signal-view fields events)
            model (-> model (assoc-in state-path (assoc (:state result) :start-clock start))
                      (assoc-in [:variables :spatial] view) (stage events))]
        {:model (actions/apply-frame model result (:bindings s {}) now command)
         :fields fields
         :candidate-fields candidate
         :candidate-view (when candidate (signal-view candidate (into events candidate-events)))
         :candidate-events candidate-events
         :cache (cond-> {:fixtures fixtures :rig rig :settings s :dynamic? dynamic? :scene scene}
                  (realized? observations) (assoc :optics (:cache @observations))
                  (or kept (realized? slices)) (assoc :slices @slices))
         :observe-hdr? (boolean (some #(= :hdr (:shape %)) (vals (:volumes s))))}))))

(defn accept-candidate
  "The model of a frame whose engine pass accepted the pending reloads behind
  `advance`'s candidate fields: publish their view and stage the invalid
  volume events only that outcome reports."
  [model {:keys [candidate-view candidate-events]}]
  (if candidate-view
    (-> model (assoc-in [:variables :spatial] candidate-view) (stage candidate-events))
    model))

(defn on-contact
  "Build a descriptor for show/register-event-subscriber! or reg-event-subscriber!.
  The callback gets the committed event, fixture ID, volume ID and show context."
  [id type match actions]
  {:id id :match (merge match {:category :spatial :type type}) :actions (vec actions)})
