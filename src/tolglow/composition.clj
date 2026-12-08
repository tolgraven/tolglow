(ns tolglow.composition
  "Pure bridge from reusable slot editors to owned control-model instances.
  The host supplies milliseconds and, for beat sequences, transport :beat/:bpm.
  No clock, transport or output is started by loading this namespace."
  (:require [afterglow.control.instance-order :as instance-order]
            [tolglow.spatial :as spatial]
            [afterglow.render.layers :as layers]
            [afterglow.time :as time]
            [clojure.string :as str]
            [tolglow.authoring.card-layout :as card-layout]
            [tolglow.registry :as registry]
            [tolglow.composition.sequence :as sequence]
            [tolglow.composition.sequence-edit :as sequence-edit]
            [tolglow.composition.macro :as macro]))

(defn- fail! [path message]
  (throw (ex-info message {:errors [{:path path :message message}]})))

(defn- identifier? [id]
  (or (keyword? id) (and (string? id) (not (str/blank? id)))))

(defn- positive-time? [duration]
  (and (registry/finite-number? duration) (pos? duration)))

(defn- sequence-spec [definition]
  (merge (select-keys definition [:max-transitions])
         {:steps (:slots definition) :timebase (:timebase definition :beats)
          :mode (:loop definition :once) :seed (:seed definition 0)}))

(defn- validate-cue-slot! [model index slot]
  (let [cue (get-in model [:registry :cues (:cue-id slot)])
        effect (registry/cue-effect (:registry model) cue)
        launch (:launch slot {})
        mode (:mode launch :persistent)]
    (when-not (and cue effect)
      (fail! [:slots index] "Cue slot needs a registered cue/effect reference"))
    (when-not (and (map? (:params slot)) (map? launch)
                   (map? (:params launch {})) (#{:persistent :held :timed :one-shot} mode))
      (fail! [:slots index :launch] "Slot needs parameter maps and a supported launch mode"))
    (when (and (contains? slot :targets) (not= :previous (:targets slot)))
      (fail! [:slots index :targets] "Use :previous to include the targets of earlier layer members"))
    (when (contains? slot :transforms)
      (try (layers/validate-transforms! (:transforms slot))
           (catch clojure.lang.ExceptionInfo cause
             (fail! [:slots index :transforms] (.getMessage cause)))))
    (doseq [key [:duration-ms :duration-beats] :when (contains? slot key)]
      (when-not (positive-time? (get slot key))
        (fail! [:slots index key] "Slot duration must be positive and finite")))
    (doseq [[path duration] [[[:slots index :duration] (:duration slot)]
                             [[:slots index :launch :duration] (:duration launch)]]
            :when (some? duration)]
      (when (or (seq (time/validate-duration duration))
                (not (pos? (val (first duration)))))
        (fail! path "Duration needs one positive finite musical or millisecond value")))
    (when (and (contains? launch :duration-ms) (not (positive-time? (:duration-ms launch))))
      (fail! [:slots index :launch :duration-ms] "Launch duration must be positive and finite"))
    (when (and (#{:timed :one-shot} mode)
               (not (or (:duration launch) (:duration cue) (:duration effect)
                        (positive-time? (or (:duration-ms launch) (:duration-ms cue) (:duration-ms effect))))))
      (fail! [:slots index :launch :duration-ms] "Timed/one-shot launches need a declared duration"))
    (let [errors (registry/validate-params (:params effect {})
                                            (merge (:params cue {}) (:saved-params cue {}) (:params slot) (:params launch {})))]
      (when (seq errors)
        (throw (ex-info "Invalid slot parameter values"
                        {:errors (mapv #(update % :path (fn [path] (into [:slots index] path))) errors)}))))))

(defn- validate-slot! [model mode index slot]
  (when-not (and (map? slot) (identifier? (:id slot)))
    (fail! [:slots index :id] "Slot needs a stable ID"))
  (let [empty? (= :empty (:kind slot))]
    (when (and (= :macro mode) (or empty? (:muted? slot)))
      (fail! [:slots index] "Empty and muted steps require a sequence"))
    (when-not empty?
      (validate-cue-slot! model index slot))))

(defn- assign-slot-ids
  "Keep authored slot IDs. Give each unidentified slot the first free
  \"slot-N\" from its index, so adding after a deletion cannot collide.
  Taken IDs compare by name, matching the JSON boundary's keyword IDs."
  [slots]
  (let [taken (set (map sequence/step-key (keep :id slots)))]
    (first
     (reduce (fn [[result taken] [i slot]]
               (if (contains? slot :id)
                 [(conj result slot) taken]
                 (let [id (first (remove taken (map #(str "slot-" %) (iterate inc i))))]
                   [(conj result (assoc slot :id id)) (conj taken id)])))
             [[] taken] (map-indexed vector slots)))))

(defn- canonical-cards
  "Cards naming each slot by the slot's own ID, so a keyword ID from the JSON
  boundary and the stored string ID stay one value. Invalid entries are left
  for validation to report."
  [cards slots]
  (let [ids (into {} (map (juxt (comp card-layout/slot-key :id) :id)) slots)]
    (if (vector? cards)
      (mapv (fn [card]
              (if-let [id (and (map? card) (ids (card-layout/slot-key (:slot-id card))))]
                (assoc card :slot-id id)
                card))
            (card-layout/normalize cards))
      cards)))

(defn- slot-params
  "A function from a macro slot to the parameter IDs its cue's effect
  declares, nil when the slot names no registered cue (slot validation reports
  that)."
  [model]
  (fn [slot]
    (when-let [effect (registry/cue-effect (:registry model) (get-in model [:registry :cues (:cue-id slot)]))]
      (set (keys (:params effect))))))

(def projection-keys
  "Keys the compositions projection adds for views; a definition read back
  from a snapshot and saved again drops them."
  [:running? :playback :layer-id :member-slots])

(defn save
  "Validate and save a macro or sequence. New sequences default to one-beat slots.
  :duration maps support beats, bars, phrases and explicit milliseconds. Slot overrides and
  cue references validate before a new model is returned. A macro's optional
  :cards arrange its member cards (`tolglow.authoring.card-layout`): a save
  that omits :cards keeps the saved cards whose slot still names the same cue,
  and an explicit `:cards nil` clears them. A card's :pins are named as its
  member's effect names its parameters, and pins whose parameter that effect
  no longer declares are dropped, so a stale pin never refuses a save or a
  load. Running executions retain their captured definition; restart
  explicitly to use an edited one, or edit a running sequence's steps with
  `edit-step`."
  [model definition]
  (when-not (and (map? definition) (registry/data? definition)
                 (identifier? (:id definition)) (#{:macro :sequence} (:mode definition))
                 (vector? (:slots definition)) (seq (:slots definition))
                 (every? map? (:slots definition))
                 (#{:ms :beats} (:timebase definition :beats)))
    (fail! [] "Composition needs portable data, an ID, mode, timebase and nonempty slot vector"))
  (let [opacity (get definition :opacity 1)]
    (when-not (and (registry/finite-number? opacity) (<= 0 opacity 1))
      (fail! [:opacity] "Layer opacity must be between zero and one")))
  (when (and (contains? definition :cards) (not= :macro (:mode definition)))
    (fail! [:cards] "Only a macro arranges its cards; other effects keep standard slots"))
  (let [definition (apply dissoc definition projection-keys)
        timebase (:timebase (sequence/normalize-spec {:steps (:slots definition)
                                                        :timebase (:timebase definition)}))
        duration {:duration (if (= :beats timebase) {:beats 1} {:ms 1000})}
        slots (mapv (fn [i slot]
                      (merge {:params {}}
                             (when (and (= :sequence (:mode definition))
                                        (not-any? #(contains? slot %) [:duration :duration-ms :duration-beats])) duration) slot))
                    (range) (assign-slot-ids (:slots definition)))
        saved (get-in model [:compositions (:id definition)])
        cards (card-layout/prune-pins
               slots
               (if (contains? definition :cards)
                 (canonical-cards (:cards definition) slots)
                 (when (= :macro (:mode definition))
                   (card-layout/carry (:slots saved) (:cards saved) slots)))
               (slot-params model))
        definition (cond-> (-> definition (assoc :timebase timebase :slots slots) (dissoc :cards))
                     (and (some? cards) (not (and (sequential? cards) (empty? cards)))) (assoc :cards cards))]
    (when-let [errors (card-layout/errors (:mode definition) slots (:cards definition))]
      (throw (ex-info "Invalid macro cards" {:errors errors})))
    (doseq [[i slot] (map-indexed vector slots)] (validate-slot! model (:mode definition) i slot))
    (if (= :sequence (:mode definition))
      (let [errors (sequence/validate-sequence (sequence-spec definition))]
        (when (seq errors) (throw (ex-info "Invalid sequence" {:errors errors}))))
      (macro/launch-plan (:id definition) slots))
    (-> model (assoc-in [:compositions (:id definition)] definition) (update :revision inc))))

(defn append-macro-cue
  "Append a cue slot to an existing saved macro in the current model. Running
  executions keep the definition they captured at launch."
  [model macro-id cue-id]
  (let [definition (get-in model [:compositions macro-id])
        slots (:slots definition)]
    (when-not (= :macro (:mode definition))
      (fail! [:macro-id] "Choose an existing saved macro"))
    (let [used-ids (into #{} (map :id) slots)
          slot-id (first (remove used-ids (map #(str "slot-" %) (iterate inc (count slots)))))]
      (save model (update definition :slots conj {:id slot-id :cue-id cue-id})))))

(def card-changes
  "The forms of a :composition-cards change; a command sends exactly one."
  [:cards :resize :move :pin :pins])

(defn set-cards
  "Change a saved macro's card arrangement (#795). The change is one of
  `{:cards [{:slot-id :size :pins} ...]}` (the whole arrangement in card
  order, or nil to return every member card to the default size in slot
  order), `{:resize {:slot-id :size}}`, `{:move {:slot-id :offset}}`,
  `{:pin {:slot-id :parameter :pinned?}}` (pin one parameter on a member's
  small card after its current pins, or unpin it with `:pinned? false`) or
  `{:pins {:slot-id :pins [...]}}` (replace that member's pins; nil or empty
  clears them). A resize, move or pin applies to the arrangement the show
  holds now, so edits from Studio, the REPL and a controller never overwrite
  each other with a stale copy. Validated like a save. A pin the command
  introduces must name a parameter of its member's effect, while pins the
  effect has since dropped are pruned from the other cards, so they never
  block an edit; running executions keep launching their slots in slot
  order."
  [model macro-id change]
  (let [definition (get-in model [:compositions macro-id])
        {:keys [slots]} definition
        params-of (slot-params model)
        ;; Pins whose parameter the member's effect has since dropped are
        ;; pruned, not refused: they never block an edit of any card.
        cards (card-layout/prune-pins slots (:cards definition) params-of)
        forms (filter #(contains? change %) card-changes)
        form (first forms)]
    (when-not (= :macro (:mode definition))
      (fail! [:id] "Choose an existing saved macro"))
    (when-not (= 1 (count forms))
      (fail! [] "Send exactly one of :cards, :resize, :move, :pin or :pins"))
    (when-not (or (= :cards form) (map? (get change form)))
      (fail! [form] "Name the card's :slot-id and the change"))
    (let [{:keys [slot-id size offset parameter pins]} (when-not (= :cards form) (get change form))
          pinned? (get-in change [:pin :pinned?] true)]
      (when (and (not= :cards form)
                 (not-any? #(= (card-layout/slot-key slot-id) (card-layout/slot-key (:id %))) slots))
        (fail! [form :slot-id] "A card names a slot of this macro"))
      ;; Only the pins this command introduces must name a parameter of the
      ;; member's effect.
      (let [own (some->> (some #(when (= (card-layout/slot-key slot-id) (card-layout/slot-key (:id %))) %) slots)
                         params-of (keep card-layout/pin-key) set)
            unknown? #(and own (not (contains? own (card-layout/pin-key %))))]
        (when (and (= :pin form) pinned? (some? (card-layout/pin-key parameter)) (unknown? parameter))
          (fail! [:pin :parameter] "A pin names a parameter of this member's effect"))
        (when (and (= :pins form) (vector? pins))
          (when-let [j (first (keep-indexed #(when (unknown? %2) %1) pins))]
            (fail! [:pins :pins j] "A pin names a parameter of this member's effect"))))
      (let [next (case form
                   :cards (:cards change)
                   :resize (if-let [size (card-layout/size size)]
                             (card-layout/resize slots cards slot-id size)
                             (fail! [:resize :size] "A card size is :small, :medium or :large"))
                   :move (if (integer? offset)
                           (card-layout/move slots cards slot-id offset)
                           (fail! [:move :offset] "A move needs a whole number of places"))
                   :pin (cond
                          (nil? (card-layout/pin-key parameter))
                          (fail! [:pin :parameter] "A pin names a parameter of this member's effect")
                          (not (boolean? pinned?))
                          (fail! [:pin :pinned?] "Pinned is true or false")
                          :else (card-layout/pin slots cards slot-id parameter pinned?))
                   :pins (if (or (nil? pins) (vector? pins))
                           (card-layout/set-pins slots cards slot-id pins)
                           (fail! [:pins :pins] "Pins are a vector of the member's parameter IDs")))
            next (canonical-cards next slots)]
        ;; An explicit :cards replace refuses a pin its member's effect does
        ;; not declare; the other forms checked theirs above, and a save
        ;; checks shape and prunes stale pins.
        (when (= :cards form)
          (when-let [errors (card-layout/errors :macro slots next {:params-of params-of})]
            (throw (ex-info "Invalid macro cards" {:errors errors}))))
        (save model (assoc definition :cards next))))))

(defn- time! [time-ms]
  (when-not (and (registry/finite-number? time-ms) (not (neg? time-ms)))
    (fail! [:time-ms] "Composition time must be finite and nonnegative"))
  time-ms)

(defn- owned-tokens [model execution]
  (->> (keys (:composition-tokens model))
       (filter #(= (:owner-id execution) (first %)))
       (sort-by pr-str) vec))

(defn- discard-execution [model id execution]
  (-> model
      (update :composition-tokens #(apply dissoc % (owned-tokens model execution)))
      (update :composition-runs dissoc id)))

(def max-faults
  "Recent refused composition launches kept in :composition-faults."
  32)

(defn- perform [model time-ms definition requester intent]
  (let [token (:token intent) id (get-in model [:composition-tokens token])
        launch? (= :composition/launch (:op intent))
        command (cond-> {:op (if launch? :cue/launch :instance/end)
                         :command-id (str "composition:" (pr-str token) ":" (name (:op intent)))
                         ;; The run's requester decides whether an operator-owned slot may launch (#479).
                         :source (cond-> {:adapter :composition :session-id (:owner-id intent)}
                                   (map? requester) (assoc :requested-by requester))
                         :show-id (:show-id model) :epoch (:epoch model) :time-ms time-ms}
                  launch? (assoc :cue-id (:cue-id intent) :launch (:launch intent))
                  launch? (assoc-in [:source :native-layer]
                                    (merge {:id (:owner-id intent) :member (:member intent)
                                            :opacity (:opacity definition 1)}
                                           (select-keys (get-in definition [:slots (:member intent)]) [:transforms :targets])))
                  (not launch?) (assoc :instance-id id))]
    (if (and (not launch?) (not (get-in model [:instances id])))
      (update model :composition-tokens dissoc token)
      (let [{:keys [model ack]} (spatial/apply-command model command)]
        (cond
          ;; A refused slot launch is a recorded fault; the run keeps playing.
          (and launch? (= :rejected (:status ack)))
          (update model :composition-faults
                  (fn [faults] (vec (take-last max-faults
                                               (conj (vec faults)
                                                     (merge (select-keys ack [:code :message])
                                                            {:type :composition/launch-refused :owner-id (:owner-id intent)
                                                             :member (:member intent) :cue-id (:cue-id intent)
                                                             :epoch (:epoch model) :time-ms time-ms}))))))

          (= :rejected (:status ack)) (throw (ex-info "Composition command rejected" {:ack ack}))
          launch? (assoc-in model [:composition-tokens token] (:instance-id ack))
          :else (update model :composition-tokens dissoc token))))))

(defn stop
  "Release only this execution's captured instance IDs, then discard its tokens.
  Stale executions from an earlier show epoch are discarded without commands."
  [model id time-ms]
  (time! time-ms)
  (if-let [execution (get-in model [:composition-runs id])]
    (let [stale? (not= (:epoch execution (:epoch model)) (:epoch model))
          intents (when-not stale?
                    (mapv #(hash-map :op :composition/release :token % :owner-id (:owner-id execution))
                          (owned-tokens model execution)))
          stopped (reduce #(perform %1 time-ms (:definition execution) (:requested-by execution) %2) model intents)]
      (-> (discard-execution stopped id execution) (update :revision inc)))
    model))

(defn- transport-clock [model time-ms]
  {:time-ms time-ms :beat (get-in model [:transport :beat])
   :bpm (get-in model [:transport :bpm]) :meter (get-in model [:transport :meter]) :playing? (get-in model [:transport :playing?] true)})

(defn start
  "Start a saved definition, replacing only its previous owned execution.
  Macro slots launch immediately. Sequences launch on advance; starting while
  paused waits for transport play. Beat sequences require host transport beat.
  `requester` is the source that started the run: slot launches carry it, so an
  automated run cannot launch an operator-owned cue (#479)."
  ([model id time-ms] (start model id time-ms nil))
  ([model id time-ms requester]
  (time! time-ms)
  (let [definition (get-in model [:compositions id])]
    (when-not definition (fail! [:id] "Composition does not exist"))
    (doseq [[i slot] (map-indexed vector (:slots definition))]
      (validate-slot! model (:mode definition) i slot))
    (let [model (stop model id time-ms)
          owner (str (:epoch model) ":" (:revision model) ":" (pr-str id))
          spec (sequence-spec definition)
          sequence? (= :sequence (:mode definition))
          playing? (get-in model [:transport :playing?] true)
          clock (if (= :beats (:timebase spec)) (transport-clock model time-ms) time-ms)
          initial (when sequence? (sequence/initial-state spec clock owner))
          plan (when-not sequence? (macro/launch-plan owner (:slots definition)))
          model (if plan (reduce #(perform %1 time-ms definition requester %2) model (:intents plan)) model)
          run (cond-> {:owner-id owner :epoch (:epoch model) :definition definition :started-at-ms time-ms
                        :playback {:kind (:mode definition) :playing? (if sequence? playing? true)
                                   :started? (not sequence?) :slot-count (count (:slots definition))}}
                sequence? (assoc :spec spec :state initial
                                 :clock {:last-time-ms time-ms :logical-time-ms time-ms :playing? playing?})
                (map? requester) (assoc :requested-by requester))]
      (-> model
          (assoc-in [:composition-runs id] run)
          (update :revision inc))))))

(defn- advance-clock [model execution time-ms]
  (let [previous (:clock execution)
        playing? (get-in model [:transport :playing?] true)
        _ (when (< time-ms (:last-time-ms previous))
            (fail! [:time-ms] "Composition clock cannot move backwards"))
        delta (- time-ms (:last-time-ms previous))
        logical (+ (:logical-time-ms previous) (if (:playing? previous) delta 0))
        next {:last-time-ms time-ms :logical-time-ms logical :playing? playing?}]
    (when-not (registry/finite-number? logical)
      (fail! [:time-ms] "Composition logical time exceeds finite milliseconds"))
    {:clock next
     :sample (if (= :beats (get-in execution [:spec :timebase]))
               (transport-clock model time-ms) {:time-ms logical :playing? playing?})}))

(defn advance
  "Advance every owned sequence at explicit host time. Beat phase comes directly
  from model transport :beat; tempo changes affect estimates, not beat history.
  Millisecond sequences accumulate only intervals whose preceding transport state
  was playing, so pause/resume cannot burst through skipped wall-clock steps.
  Runs expose :playback with current slot/cue/index/phase and remaining time."
  [model time-ms]
  (time! time-ms)
  (reduce
   (fn [model [id execution]]
     (cond
       (not= (:epoch execution (:epoch model)) (:epoch model))
       (-> (discard-execution model id execution) (update :revision inc))

       (:spec execution)
       (let [spec (:spec execution)
             {:keys [clock sample]} (advance-clock model execution time-ms)
             {:keys [state intents done? step phase remaining-ms remaining-beats]}
             (sequence/advance spec (:state execution) sample)
             waiting? (and (not (:playing? clock)) (not (get-in execution [:playback :started?])))
             intents (if waiting? [] intents)
             state (if waiting? (:state execution) state)
             model (reduce #(perform %1 time-ms (:definition execution) (:requested-by execution) %2) model intents)]
         (if done? (discard-execution model id execution)
             (assoc-in model [:composition-runs id]
                       (assoc execution :state state :clock clock
                              :playback {:kind :sequence :timebase (:timebase spec :ms)
                                         :playing? (:playing? clock) :started? (not waiting?)
                                         :slot-count (count (:steps spec)) :index (when-not (:vacated? state) (:step-index state))
                                         :slot-id (:id step) :cue-id (:cue-id step)
                                         :step-kind (when step (:kind step :cue)) :muted? (boolean (:muted? step))
                                         :phase (some-> phase double)
                                         :remaining-ms (when (:playing? clock) (some-> remaining-ms double))
                                         :remaining-beats (some-> remaining-beats double) :done? done?}))))

       :else model)) model (sort-by (comp pr-str key) (:composition-runs model))))

(def step-ops
  "The step edits a :composition-step command names by :op."
  #{:set-muted :add-empty :delete :set-duration :copy :set-param})

(defn- fresh-step-id
  "The first \"step-N\" from the sequence's length that no given slot uses."
  [definition slots]
  (let [taken (set (map (comp sequence/step-key :id) slots))]
    (first (remove taken (map #(str "step-" %) (iterate inc (count (:slots definition))))))))

(defn- edit-steps [definition {:keys [op step-id after-id new-id muted? duration param value]}]
  (case op
    :set-muted (if (= (boolean muted?) (boolean (:muted? (sequence-edit/select-step definition step-id))))
                 definition
                 (sequence-edit/toggle-muted definition step-id))
    :add-empty (sequence-edit/add-empty-step definition after-id new-id)
    :delete (sequence-edit/delete-step definition step-id)
    :set-duration (sequence-edit/set-duration definition step-id duration)
    :set-param (sequence-edit/set-param definition step-id param value)
    ;; A copy of the step, with its content and mute, after :after-id (else itself).
    :copy (sequence-edit/paste-step definition (or after-id step-id) new-id (sequence-edit/copy-step definition step-id))))

(defn- attempt-edit
  "The edited definition, or the refusal when the step (or a new step's ID)
  does not fit this copy; other failures throw."
  [definition edit]
  (try {:definition (edit-steps definition edit)}
       (catch clojure.lang.ExceptionInfo cause
         (if (#{:unknown-step :duplicate-step-id :invalid-step-clipboard :not-a-cue-step} (:code (ex-data cause)))
           {:refusal cause}
           (throw cause)))))

(defn- retargeted-playback
  "Playback naming the run's step right after an edit, before the next advance."
  [playback spec state]
  (let [vacated? (:vacated? state)
        step (when (and (:started? playback) (not vacated?))
               (get-in spec [:steps (:step-index state)]))]
    (assoc playback :slot-count (count (:steps spec))
           :index (when-not vacated? (:step-index state))
           :slot-id (:id step) :cue-id (:cue-id step)
           :step-kind (when step (:kind step :cue)) :muted? (boolean (:muted? step)))))

(defn edit-step
  "Edit one step of a saved sequence by its stable ID and, when the sequence
  is running, its live run, without a restart (#554). The edit is
  `{:op :set-muted :step-id :muted? bool}`, `{:op :add-empty :after-id id}`
  (nil after-id appends; optional :new-id, else the first free \"step-N\"),
  `{:op :delete :step-id}`, `{:op :set-duration :step-id :duration {...}}`
  in the sequence's clock domain, `{:op :copy :step-id :after-id}` (a
  copy of the step after after-id, else right after itself; optional
  :new-id), or `{:op :set-param :step-id :param :value}` on a cue step,
  validated against its cue's effect like a save (a playing step takes it
  the next time it starts). Push, Studio and the REPL share it.

  The saved definition validates like a save. The run takes the same edit
  on the definition it captured, so saved but unrestarted edits stay out of
  playback. A step that only one of the two has is edited there alone:
  :saved? and :live? say which took it, and :live-refusal says why the run
  did not. A command neither copy accepts is refused. See
  `tolglow.composition.sequence/retarget` for timing. Returns
  {:model :step-id :saved? :live? :live-refusal}."
  [model id edit time-ms]
  (time! time-ms)
  (let [definition (get-in model [:compositions id])
        op (:op edit)]
    (when-not (= :sequence (:mode definition))
      (fail! [:id] "Choose an existing saved sequence"))
    (when-not (step-ops op)
      (fail! [:op] "Step edit is :set-muted, :add-empty, :delete, :set-duration, :copy or :set-param"))
    (when (and (= :set-param op) (not (keyword? (:param edit))))
      (fail! [:param] "Name the parameter by keyword"))
    (when (and (= :set-muted op) (not (boolean? (:muted? edit))))
      (fail! [:muted?] "Muted is true or false"))
    (let [run (get-in model [:composition-runs id])
          running? (and (:spec run) (= (:epoch run) (:epoch model)))
          edit (cond-> edit (and (#{:add-empty :copy} op) (nil? (:new-id edit)))
                 (assoc :new-id (fresh-step-id definition (concat (:slots definition)
                                                                  (when running? (get-in run [:definition :slots]))))))
          saved-edit (attempt-edit definition edit)
          run-edit (when running? (attempt-edit (:definition run) edit))
          _ (when (and (:refusal saved-edit) (or (nil? run-edit) (:refusal run-edit)))
              (throw (:refusal saved-edit)))
          edited (:definition saved-edit)
          ;; An edit that changes nothing (muting a muted step) leaves the model as it was.
          saved (if (or (nil? edited) (= edited definition)) model (save model edited))
          captured (:definition run-edit)
          ;; Save validates the saved copy; the run's step, whose cue may differ, is checked here.
          _ (when (and (= :set-param op) captured)
              (let [slots (:slots captured)
                    index (first (keep-indexed #(when (= (sequence/step-key (:step-id edit)) (sequence/step-key (:id %2))) %1) slots))]
                (validate-cue-slot! model index (nth slots index))))
          live-refusal (cond (not running?) nil
                             (:refusal run-edit) (.getMessage ^Exception (:refusal run-edit))
                             (empty? (:slots captured)) "A running sequence keeps at least one step")
          live (cond (or (not running?) live-refusal) nil
                     (= captured (:definition run)) run
                     :else (let [spec (sequence-spec captured)
                                 state (sequence/retarget (:spec run) spec (:state run))]
                             (assoc run :definition captured :spec spec :state state
                                    :playback (retargeted-playback (:playback run) spec state))))]
      (cond-> {:model (cond-> saved live (assoc-in [:composition-runs id] live))
               :step-id (if (#{:add-empty :copy} op) (:new-id edit) (:step-id edit))
               :saved? (some? edited) :live? (some? live)}
        live-refusal (assoc :live-refusal live-refusal)))))

(defn- declared-params
  "Only parameters the cue's effect still declares: an effect reload may have dropped one."
  [model cue-id params]
  (select-keys params (keys (:params (registry/cue-effect (:registry model) (get-in model [:registry :cues cue-id]))))))

(defn running-slots
  "Macro slots for the running cue instances, in render order: one
  {:cue-id :params} per instance with a registered cue, holding the
  instance's current values of the parameters its effect declares.
  :instance-ids narrows it to those instances. Returns {:slots :skipped
  :missing}: running instances without a registered cue, and wanted IDs
  that are not running."
  ([model] (running-slots model nil))
  ([model instance-ids]
   (let [wanted (when instance-ids (set instance-ids))
         running (->> (vals (:instances model))
                      (filter #(and (= :running (:phase %)) (or (nil? wanted) (wanted (:id %)))))
                      (sort instance-order/render-instance-comparator))
         captured (filter #(get-in model [:registry :cues (:cue-id %)]) running)]
     {:slots (mapv (fn [instance] {:cue-id (:cue-id instance) :params (declared-params model (:cue-id instance) (:params instance))})
                   captured)
      :skipped (mapv :id (remove (set captured) running))
      :missing (vec (remove (set (map :id running)) instance-ids))})))

(defn capture-macro
  "Save the running cues as a macro (#546): one slot per running cue
  instance, in render order, with the instance's current values of the
  parameters its effect declares. The slots launch persistently; launch
  mode, targets, transforms, opacity and gain are not captured. :instance-ids narrows the
  capture to those instances (still in render order). Instances without a
  registered cue are skipped. An existing composition with this :id is kept
  unless :replace? is true. Nothing running changes. Returns {:model :id
  :slot-count :skipped}."
  [model {:keys [id name instance-ids replace?]}]
  (when-not (identifier? id)
    (fail! [:id] "Name the macro to capture into"))
  (when (and (some? name) (not (string? name)))
    (fail! [:name] "A macro name is text"))
  (when (and (some? instance-ids) (not (and (sequential? instance-ids) (every? string? instance-ids))))
    (fail! [:instance-ids] "Instance IDs are a list of running instance IDs"))
  (when (and (contains? (:compositions model) id) (not (true? replace?)))
    (fail! [:id] "A composition already uses this ID; choose another or replace it"))
  (let [{:keys [slots skipped missing]} (running-slots model instance-ids)]
    (when (seq missing)
      (fail! [:instance-ids] (str "Not running: " (str/join ", " missing))))
    (when (empty? slots)
      (fail! [] "No running cue to capture"))
    {:model (save model (cond-> {:id id :mode :macro :slots slots} name (assoc :name name)))
     :id id :slot-count (count slots) :skipped skipped}))

(defn capture-recording
  "Save the cues a surface recorded (#1447, Push 3 Record) as a macro under
  the first free :push-recording-N ID, named \"Push recording N\": the
  instances of instance-ids still running, as capture-macro saves them.
  Recorded instances that ended before Record stopped are left out and
  reported in :ended. Returns {:model :id :slot-count :skipped :ended}."
  [model {:keys [instance-ids]}]
  (when-not (and (sequential? instance-ids) (every? string? instance-ids))
    (fail! [:instance-ids] "Instance IDs are a list of running instance IDs"))
  (let [{:keys [missing slots]} (running-slots model instance-ids)
        live (vec (remove (set missing) instance-ids))
        _ (when (empty? live)
            (fail! [:instance-ids] "No recorded cue is still running"))
        _ (when (empty? slots)
            (fail! [:instance-ids] "No recorded launch has a cue in the registry"))
        n (first (remove #(contains? (:compositions model) (keyword (str "push-recording-" %))) (iterate inc 1)))
        result (capture-macro model {:id (keyword (str "push-recording-" n)) :name (str "Push recording " n)
                                     :instance-ids live})]
    (assoc result :ended missing)))

(defn save-draft
  "Save a macro drafted on a surface (#546) under the first free
  :push-macro-N ID, named \"Push macro N\". Each slot is {:cue-id :params};
  a cue deleted since it was drafted is dropped and reported in :skipped, and
  parameters its effect no longer declares are dropped. Nothing launches.
  Returns {:model :id :slot-count :skipped}."
  [model {:keys [slots]}]
  (when-not (and (sequential? slots) (every? #(and (map? %) (identifier? (:cue-id %))
                                                    (or (nil? (:params %)) (map? (:params %))))
                                             slots))
    (fail! [:slots] "A draft is a list of {:cue-id :params} slots"))
  (let [registered? #(get-in model [:registry :cues (:cue-id %)])
        kept (mapv (fn [{:keys [cue-id params]}] {:cue-id cue-id :params (declared-params model cue-id (or params {}))})
                   (filter registered? slots))
        _ (when (empty? kept)
            (fail! [:slots] "No drafted cue is still registered"))
        n (first (remove #(contains? (:compositions model) (keyword (str "push-macro-" %))) (iterate inc 1)))
        id (keyword (str "push-macro-" n))]
    {:model (save model {:id id :name (str "Push macro " n) :mode :macro :slots kept})
     :id id :slot-count (count kept) :skipped (mapv :cue-id (remove registered? slots))}))
