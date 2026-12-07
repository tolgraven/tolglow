(ns tolglow.automation.arbitration
  "Arbitration between agent proposal sources (#827), a pure function.

  `arbitrate` takes the admitted proposals for one planning window (from
  tolglow.integrations.proposer/propose!), the committed snapshot they were
  checked against, the operator's lanes, an incumbent ledger and a seed, and
  returns one conflict-free batch of schedule events, the agent incumbents it
  replaces, the updated ledger and a decision record with a reason code for
  every proposal and every trimmed event. Nothing here posts, reads a clock or
  runs on the frame owner.

  Each event is reduced to claims: a resource and a span of transport beats.

    [:param <cue> <param>]  param/set (due to window end), param/ramp (due to ramp end)
    [:opacity <cue>]        opacity writes, as for parameters
    [:variable <name>]      variable/set (due to window end)
    [:launch <cue>]         cue/launch on its line
    [:mood]                 auto/configure on its line

  Two claims conflict when they name one resource over overlapping spans.

  Decisions, in order, each recorded with a code:

    1 :not-allowed      master, blackout or output ops; a muted source
    2 :human-held       a held destination or a lane kept by me or nobody
                        (an optional event is :trimmed instead)
    3 :human-scheduled  conflicts with a human's or a subscriber's scheduled
                        event, which is never displaced
    4 :incumbent        conflicts with this or another agent's scheduled event
                        that it does not beat by the margin, or one inside the
                        lock horizon
    5 :below-floor      score under the floor
    6 :outranked        loses a conflict group, or its source already won one
                        alternative this window (by score, then seeded tie-break)
    8 :accepted         merged into the batch

  Remaining (#827): fixture-head shadowing through outputs and targets,
  palette clashes, hard limits and the full critic. The default score is the
  proposer's own confidence; pass :score to supply a critic. Dominance is
  #828's."
  (:require [afterglow.time :as time]
            [tolglow.automation.launch-params :as launch-params]
            [tolglow.automation.random :as random]
            [tolglow.event-subscribers :as subscribers]))

(def defaults
  "Margin a newcomer needs over an agent incumbent, the lock horizon in beats
  (incumbents due sooner are never replaced) and the score floor."
  {:margin 0.2 :lock-beats 4.0 :floor 0.25})

(defn- id
  "Identifiers as text, keeping a keyword's namespace (:param/ramp is \"param/ramp\")."
  [x]
  (cond (keyword? x) (subs (str x) 1) (nil? x) nil :else (str x)))

;; Claims ---------------------------------------------------------------------------

(defn- instance-cue
  "The cue an instance-addressed destination belongs to, so instance and cue
  forms of one destination are the same resource. An instance the snapshot
  does not know is :unknown, which every closed lane closes."
  [model instance-id]
  (or (id (get-in model [:instances instance-id :cue-id]))
      (id (some (fn [[k v]] (when (= (id k) (id instance-id)) (:cue-id v))) (:instances model)))
      :unknown))

(defn- selected-cues
  "Cue IDs an event's selection names: its IDs, plus every cue in a selected
  category."
  [model select]
  (let [cats (set (map id (:categories select)))]
    (vec (distinct
          (concat (map id (:ids select))
                  (when (seq cats)
                    (for [[k cue] (sort-by (comp id key) (get-in model [:registry :cues]))
                          :let [effect (get-in model [:registry :effects (:effect-id cue)])]
                          :when (some cats (map id (launch-params/cue-categories effect cue)))]
                      (id k))))))))

(defn- destination-resources [model {:keys [target param variable instance-id]} cue-ids]
  (case (id target)
    "param" (if instance-id [[:param (instance-cue model instance-id) (id param)]]
                (mapv (fn [c] [:param (id c) (id param)]) cue-ids))
    "opacity" (if instance-id [[:opacity (instance-cue model instance-id)]] (mapv (fn [c] [:opacity (id c)]) cue-ids))
    "variable" [[:variable (id variable)]]
    []))

(defn- beats [duration meter] (when (map? duration) (double (time/duration->beats duration meter))))

(defn event-due
  "The due beat a proposed event would have if posted on the snapshot's beat."
  [model event]
  (let [beat (double (get-in model [:transport :beat] 0))
        meter (get-in model [:transport :meter])]
    (double (first (subscribers/step-due event beat beat meter)))))

(def ^:private cue-ops
  "Ops that act on the selected cues as a whole: claimed as their launch line."
  #{"cue/launch" "effect/launch" "instance/end" "instance/kill" "instance/retry"})

(defn event-claims
  "Claims of one proposed (lowered) event, against snapshot model, in a window
  ending at window-end. An op whose resources cannot be worked out here
  (a macro, a scene) gets an [:opaque op] claim that any hold or closed lane
  refuses."
  [model window-end event]
  (let [op (id (:op event))
        meter (get-in model [:transport :meter])
        due (event-due model event)
        ids (selected-cues model (:select event))
        until (fn [over] (if-let [b (beats over meter)] (+ due b) (max due window-end)))
        claim (fn [resource end] {:resource resource :from due :to end})]
    (case op
      ("param/set" "param/ramp" "instance/opacity")
      (let [target (if (= op "instance/opacity") "opacity" (:target event))]
        (mapv #(claim % (until (when (= op "param/ramp") (:over event))))
              (destination-resources model (assoc event :target target) ids)))
      "variable/set" [(claim [:variable (id (:variable event))] (max due window-end))]
      "auto/configure" [(claim [:mood] due)]
      (if (cue-ops op)
        (mapv #(claim [:launch %] due) ids)
        [(claim [:opaque op] (max due window-end))]))))

(defn- incumbent-claims
  "Claims of the committed schedule: pending events and running ramps."
  [model window-end]
  (let [{:keys [upcoming ramps]} (subscribers/schedule-view model)
        meter (get-in model [:transport :meter])]
    (concat
     (for [{:keys [event-id op due-beat source select over] :as entry} upcoming
           :let [op (id op)
                 ids (selected-cues model select)
                 end (cond (= op "param/ramp") (+ due-beat (or (beats over meter) 0.0))
                           (#{"param/set" "instance/opacity" "variable/set"} op) (max due-beat window-end)
                           :else due-beat)
                 resources (case op
                             ("param/set" "param/ramp") (destination-resources model entry ids)
                             "instance/opacity" (destination-resources model (assoc entry :target :opacity) ids)
                             "variable/set" [[:variable (id (:variable entry))]]
                             "auto/configure" [[:mood]]
                             (if (cue-ops op) (mapv (fn [c] [:launch c]) ids) [[:opaque op]]))]
           resource resources]
       {:resource resource :from due-beat :to end :event-id event-id :source source})
     (for [{:keys [event-id destination start end source]} ramps
           resource (destination-resources model destination [])]
       {:resource resource :from start :to end :event-id event-id :source source}))))

(defn- overlap?
  "One resource over overlapping spans. Spans that only touch (a ramp ending
  on the beat the next write starts) do not overlap; instants on one beat do."
  [a b]
  (and (= (:resource a) (:resource b))
       (let [instant? (fn [c] (= (:from c) (:to c)))]
         (if (or (instant? a) (instant? b))
           (and (<= (:from a) (:to b)) (<= (:from b) (:to a)))
           (and (< (:from a) (:to b)) (< (:from b) (:to a)))))))

;; Lanes and holds ------------------------------------------------------------------

(defn- held-resources [model]
  (into #{} (mapcat #(destination-resources model (:destination %) []))
        (:holds (subscribers/schedule-view model))))

(defn- cue-categories [model cue-id]
  (let [cue (some (fn [[k v]] (when (= (id k) cue-id) v)) (get-in model [:registry :cues]))
        effect (when cue (get-in model [:registry :effects (:effect-id cue)]))]
    (into #{} (map id) (when cue (launch-params/cue-categories effect cue)))))

(defn- closed-lane
  "The lane that closes resource to agents: the most restrictive of the lanes
  that touch it (nobody over me over agent). A lane is
  {:owner :me|:agent|:nobody} with :category, :cue-id or :variable. An opaque
  claim or an unknown instance is touched by every lane."
  [model lanes resource]
  (let [[kind a] resource
        unresolved? (or (= :opaque kind) (= :unknown a))
        cats (when (and (#{:param :opacity :launch} kind) (not unresolved?)) (cue-categories model a))
        touching (filter (fn [{:keys [category cue-id variable]}]
                           (or unresolved?
                               (and category (contains? cats (id category)))
                               (and cue-id (#{:param :opacity :launch} kind) (= (id cue-id) a))
                               (and variable (= kind :variable) (= (id variable) a))))
                         lanes)
        owners (set (map :owner touching))]
    (cond (owners :nobody) :nobody (owners :me) :me :else nil)))

;; Scoring and order ----------------------------------------------------------------

(defn- default-score [_model proposal]
  [(double (or (:confidence proposal) 0.0)) [:confidence]])

(defn- agent-source? [source] (= "agent" (id (:adapter source))))

(def ^:private forbidden-ops #{"master/set" "blackout/set" "output/arm" "output/disarm"})

(defn- event-required? [proposal event]
  (let [group (some #(when (= (:group %) (:label event)) %) (:groups proposal))]
    (not (or (true? (:optional? group)) (true? (:optional group))))))

(defn- key-of [d] (:index d))

(defn arbitrate
  "Decide one window. Inputs:

    :proposals  admitted proposals, each with :source (the requesting source,
                {:adapter :session-id}), :id, :confidence, :events, :groups
    :model      the committed snapshot they were checked against
    :window     {:to-beat b} (the window's end)
    :lanes      [{:owner :me|:agent|:nobody :category|:cue-id|:variable …}]
    :muted      set of sources (by {:adapter :session-id}) to ignore
    :ledger     {event-id score} for agent incumbents still scheduled; an agent
                incumbent missing from it counts as 0.5
    :seed       integer; ties break on a seed derived from it and the window
    :options    overrides of `defaults`; :score (fn [model proposal]) -> [score reasons]

  Returns {:events [...] :cancel [event-id …] :ledger {...} :decisions [...]}.
  Each decision is {:source :proposal :code :score :reasons :conflicts :trimmed}.
  The result depends only on these inputs."
  [{:keys [proposals model window lanes muted ledger seed options]
    :or {lanes [] muted #{} ledger {}}}]
  (let [{:keys [margin lock-beats floor score]} (merge defaults {:score default-score} options)
        beat (double (get-in model [:transport :beat] 0))
        window-end (double (or (:to-beat window) beat))
        held (held-resources model)
        incumbents (vec (incumbent-claims model window-end))
        tie-seed (random/derive-seed (long (or seed 0)) :arbitration (:show-id model) (:epoch model) window-end)
        tie (fn [p] (second (random/next-random (random/derive-seed tie-seed (id (get-in p [:source :adapter]))
                                                                     (str (get-in p [:source :session-id])) (str (:id p))))))
        ;; Steps 1 and 2 per proposal: drop or trim.
        screened
        (for [[index p] (map-indexed vector (map #(cond-> % (nil? (:source %)) (assoc :source (get-in % [:basis :source])))
                                                  proposals))]
          (let [src (:source p)
                [s reasons] (score model p)
                s (if (number? s) (double s) 0.0)
                base {:index index :source src :proposal (:id p) :score s :reasons reasons}]
            (cond
              (contains? (set muted) (select-keys src [:adapter :session-id]))
              (assoc base :code :not-allowed :why :muted)
              (some #(forbidden-ops (id (:op %))) (:events p))
              (assoc base :code :not-allowed :why :authoritative-op)
              :else
              (let [blocked (fn [e] (some (fn [{:keys [resource]}]
                                            (or (when (held resource) :held)
                                                (when (and (= :opaque (first resource)) (seq held)) :held)
                                                (when-let [o (closed-lane model lanes resource)] o)))
                                          (event-claims model window-end e)))
                    kept (remove blocked (:events p))
                    lost (filter blocked (:events p))]
                (if (or (some #(event-required? p %) lost) (and (seq lost) (empty? kept)))
                  (assoc base :code :human-held :conflicts (mapv #(select-keys % [:id :op]) lost))
                  (assoc base :code :candidate
                         ;; The owner would number an ID-less event itself; naming
                         ;; it here lets the ledger follow it.
                         :p (assoc p :events (vec (map-indexed (fn [j e] (cond-> e (nil? (:id e)) (assoc :id (str (or (:id p) "proposal") "-" j))))
                                                               kept)))
                         :trimmed (mapv :id lost)
                         :claims (vec (mapcat #(event-claims model window-end %) kept))))))))
        ;; Steps 3 and 4: incumbents.
        against-incumbents
        (for [d screened]
          (if-not (= :candidate (:code d)) d
            (let [hits (for [c (:claims d) i incumbents :when (overlap? c i)] i)
                  human (filter #(not (agent-source? (:source %))) hits)
                  agent-hits (filter #(agent-source? (:source %)) hits)
                  locked (filter #(< (:from %) (+ beat lock-beats)) agent-hits)
                  unbeaten (filter #(< (:score d) (+ (double (get ledger (:event-id %) 0.5)) margin)) agent-hits)]
              (cond
                (seq human) (assoc d :code :human-scheduled :conflicts (vec (distinct (map :event-id human))))
                (seq locked) (assoc d :code :incumbent :why :lock-horizon :conflicts (vec (distinct (map :event-id locked))))
                (seq unbeaten) (assoc d :code :incumbent :why :margin :conflicts (vec (distinct (map :event-id unbeaten))))
                :else (assoc d :replaces (vec (distinct (map :event-id agent-hits))))))))
        ;; Step 5: floor.
        floored (for [d against-incumbents]
                  (if (and (= :candidate (:code d)) (< (:score d) floor)) (assoc d :code :below-floor) d))
        ;; Step 6: greedy in score order with a seeded tie-break; one per source.
        order (sort-by (fn [d] [(- (:score d)) (tie (:p d))]) (filter #(= :candidate (:code %)) floored))
        resolved (loop [[d & more] order accepted [] sources #{} out {}]
                   (if-not d
                     out
                     (let [clash (some (fn [a] (when (some (fn [c] (some #(overlap? c %) (:claims a))) (:claims d)) a)) accepted)
                           src (select-keys (:source d) [:adapter :session-id])]
                       (cond
                         (contains? sources src)
                         (recur more accepted sources (assoc out (key-of d)
                                                             (assoc d :code :outranked :why :one-per-source)))
                         clash
                         (recur more accepted sources (assoc out (key-of d)
                                                             (assoc d :code :outranked :conflicts [(:proposal clash)])))
                         :else
                         (recur more (conj accepted d) (conj sources src)
                                (assoc out (key-of d) (assoc d :code :accepted)))))))
        decisions (mapv (fn [d] (let [d (get resolved (key-of d) d)]
                                  (dissoc d :p :claims :index)))
                        floored)
        winners (filter #(= :accepted (:code %)) (map #(get resolved (key-of %) %) floored))
        cancel (vec (distinct (mapcat :replaces winners)))
        events (vec (mapcat (comp :events :p) winners))]
    {:events events
     :cancel cancel
     :ledger (merge (apply dissoc ledger cancel)
                    (into {} (for [w winners e (:events (:p w)) :when (:id e)] [(:id e) (:score w)])))
     :decisions decisions}))
