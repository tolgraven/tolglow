(ns tolglow.rig.cue-intent
  "Project the authored fixture writes of a saved cue registry into fixture roles."
  (:require [afterglow.runtime.engine :as engine]
            [afterglow.runtime.replay :as replay]
            [tolglow.effects.prefabs :as prefabs]
            [tolglow.registry :as registry]
            [tolglow.rig.geometry :as geometry]
            [tolglow.rig.roles :as roles]
            [tolglow.rig.surfaces :as surfaces]
            [tolglow.spatial.targets :as targets]))

(def schema "tolglow-cue-intent/2")

(defn- role-index [groups]
  ;; `roles/groups` includes synthetic base groups for declared ordinals.
  ;; Attribute each head to its most specific role so it gets counted once.
  (into {}
        (for [[role heads] (sort-by (fn [[role]] [(boolean (:ordinal (roles/parse role))) role]) groups)
              head heads]
          [head role])))

(defn- coverage [{:keys [groups role-by-head]} heads]
  (let [counts (frequencies (map role-by-head heads))]
    (cond-> {:roles (into (sorted-map)
                          (for [[role n] (dissoc counts nil)]
                            [role (if (= n (count (groups role))) :whole :partial)]))}
      (contains? counts nil) (assoc :unmapped? true))))

(defn- selection [model fixture-ids effect selector]
  (let [volume? (or (:volume-id selector) (:spatial-volume effect))
        selected (when selector
                   (try
                     (targets/resolve-ids model selector)
                     (catch clojure.lang.ExceptionInfo _ ::unresolved)))
        narrowed (engine/launch-program effect (when-not (or (:volume-id selector) (= ::unresolved selected))
                                                 selected))]
    (cond
      (= ::unresolved selected) {:selection :unresolved-selector :heads #{}}
      :else {:selection (cond volume? :dynamic
                              (:targets narrowed) :fixed
                              :else :patch)
             :heads (if-let [ids (:targets narrowed)] (into #{} (filter fixture-ids) ids) fixture-ids)
             :unbounded-volume? (and volume? (nil? (:targets narrowed)))})))

(defn- writes [effect heads default-heads transform-heads]
  (concat
   (for [output (registry/output-entries (:outputs effect))]
     {:kind :output :entry (assoc (select-keys output [:attribute :value]) :blend (or (:blend output) :replace))
      :heads (if-let [ids (:targets output)] (into #{} (filter heads) ids) default-heads)})
   (for [transform (get-in effect [:layer :transforms])]
     {:kind :transform :entry transform :heads transform-heads})
   (when (get-in effect [:spatial-volume :aim-at-volume?])
     [{:kind :volume-aim :entry {:attribute :aim} :heads default-heads}])))

(def ^:private group-tolerance
  "A length within this fraction of its heads' extent means \"across the group\"."
  0.15)

(def ^:private surface-tolerance
  "Metres from a surface that still count as a point on it."
  0.05)

(defn- spatial? [schema] (and (map? schema) (= :m (:unit schema))))

(defn- point? [schema value]
  (and (surfaces/xyz? value) (#{:position :point} (:semantic/type schema))))

(defn- length
  "A length in metres: a number, or a size vector's longest side."
  [value]
  (cond (number? value) (double value)
        (surfaces/xyz? value) (double (apply max (map abs value)))))

(defn- distance [a b] (Math/sqrt (reduce + (map #(let [d (- (double %1) (double %2))] (* d d)) a b))))

(defn- group-extent
  "The heads' extent along their principal axis, in metres: the distance
  between the two heads farthest apart, found by two farthest-point passes
  (exact for a line of heads, close for a matrix)."
  [positions]
  (when (seq positions)
    (let [farthest (fn [p] (apply max-key #(distance p %) positions))
          a (farthest (first positions))
          b (farthest a)]
      (distance a b))))

(defn- room-surfaces
  "Surfaces a point can lie on: the rig's own first, then the room's when it
  has one. A rig without a room has no floor or walls to stand on."
  [rig]
  (let [own (set (map :id (:surfaces rig)))]
    (cond->> (sort-by #(not (own (:id %))) (surfaces/receivers rig))
      (not (contains? rig :room)) (filter #(own (:id %))))))

(defn- surface-of
  "The room surface a point lies on, within `surface-tolerance`. A rig's own
  surface is reported as :own-surface: its name belongs to the venue."
  [rig point]
  (let [own (set (map :id (:surfaces rig)))]
    (some (fn [surface]
            (when-let [n (:n (try (surfaces/surface-axes surface) (catch Exception _ nil)))]
              (let [offset (reduce + (map * n (mapv - point (:point surface))))
                    projected (mapv - point (mapv #(* offset %) n))]
                (when (and (<= (abs offset) surface-tolerance) (surfaces/on-surface? surface projected))
                  (if (own (:id surface)) :own-surface (:id surface))))))
          (room-surfaces rig))))

(defn- derived-frame
  "The frame rule of the cross-rig spec (section 4, IR2). A length close to
  its heads' extent is group-relative; a point on a room surface is
  surface-relative; another point is room-relative when the rig has a room.
  A scalar that may go negative is a coordinate, not a length, so it never
  reads as group-relative. Everything else is rig-relative."
  [rig extent schema value]
  (cond
    (point? schema value) (if-let [surface (surface-of rig value)]
                            {:frame :surface :reason :on-surface :surface surface}
                            (if (contains? rig :room)
                              {:frame :room :reason :in-room}
                              {:frame :rig :reason :no-room}))
    (and (length value) (not (neg? (double (or (first (:bounds schema)) 0)))) extent (pos? extent)
         (<= (abs (- (length value) extent)) (* group-tolerance extent)))
    {:frame :group :reason :group-extent}
    :else {:frame :rig :reason :default}))

(defn- frame-rows
  "Each metre-valued parameter's frame: derived by rule, or the operator's
  declared frame from the cue's `:intent` with the derived one beside it."
  [rig positions schemas values declared]
  (let [extent (group-extent positions)]
    (into (sorted-map)
          (for [[k schema] schemas
                :when (spatial? schema)
                :let [derived (derived-frame rig extent schema (get values k))]]
            [k (if-let [frame (get declared k)]
                 {:frame frame :reason :declared :derived (:frame derived)}
                 derived)]))))

(defn- write-program [model effect]
  (let [effect (if (contains? effect :imported-prefabs)
                 effect
                 (prefabs/capture (prefabs/catalog model) effect))]
    (select-keys effect [:blocks :prefabs :imported-prefabs :envelope :keyframes :reactive :shader])))

(defn- cue-intent [{:keys [model fixture-ids] :as context} cue]
  (if-let [effect (registry/cue-effect (:registry model) cue)]
    (let [{:keys [heads selection unbounded-volume?]} (selection model fixture-ids effect (:selector cue))
          inherited? (and (nil? (:selector cue)) (= :previous (get-in effect [:layer :targets])))
          default-heads (if unbounded-volume? #{} heads)
          transform-heads (if (and inherited? (nil? (:targets effect))) #{} default-heads)
          writes (vec (writes effect heads default-heads transform-heads))]
      (merge {:cue-id (:id cue)
              :selection (cond (= :unresolved-selector selection) selection
                               (empty? writes) :no-fixture-writes
                               inherited? :dynamic
                               :else selection)
              :attributes (into (sorted-set) (map (comp :attribute :entry)) writes)}
             (when (seq writes)
               (let [values (registry/resolve-params (:params effect) (merge (:params cue) (:saved-params cue)))
                     written (into #{} (mapcat :heads) writes)
                     declared (get-in cue [:intent :frames])
                     frames (frame-rows (:rig model) (keep (:positions context) written) (:params effect) values declared)
                     unmatched (into (sorted-set) (remove frames) (keys declared))]
                 (cond-> {:write-digest (replay/digest
                                         {:writes (mapv (fn [{:keys [kind entry heads]}] [kind entry (coverage context heads)]) writes)
                                          :parameters values
                                          :program (write-program model effect)})}
                   (seq frames) (assoc :frames frames)
                   (seq unmatched) (assoc :unmatched-frames unmatched))))
             (select-keys (:intent cue) [:pin :note])
             (coverage context (into #{} (mapcat :heads) writes))))
    {:cue-id (:id cue) :selection :missing-effect :attributes #{} :roles {}}))

(defn analyze
  "Analyze the current cue definitions in an immutable show model. A pinned
  cue uses the same effect revision as its ordinary launch. Each row gives its
  authored attributes and whole or partial roles. Dynamic selectors only
  report roles imposed by fixed target restrictions. Unresolved selectors
  and heads without an assigned or proposed role are visible in the row.

  The digest covers this projection, including the authored write programs
  and effective cue parameters via :write-digest. The write digest includes
  local or captured materials, authored reactive bindings and shader source.
  The exported fields include cue
  IDs, roles, attributes and classification. Fixture IDs, addresses, positions
  and the authored expression bodies are never copied into the record.

    (require '[tolglow.rig.cue-intent :as intent] '[tolglow.showcase :as showcase])
    (intent/analyze (showcase/model))

  `:frames` gives each metre-valued parameter its frame (IR2): `:group`,
  `:surface`, `:room` or `:rig`, with the rule's reason. A cue's declared
  intent, `:intent {:frames {param frame} :pin :keep-exactly|:may-drop :note
  \"…\"}`, is show data saved with the cue; a declared frame replaces the
  derived one, which stays beside it as `:derived`. A declared frame naming
  no metre parameter of the effect is listed in `:unmatched-frames`. A point
  on one of the rig's own surfaces reads `:own-surface`, since its name is
  the venue's.

  This operation reads the saved registry and rig only. It does not evaluate
  frames, sample signals or resolve performance-time launch overrides."
  [model]
  (let [{:keys [source vocabulary groups]} (roles/role-map (:rig model))
        context {:model model :groups groups :role-by-head (role-index groups)
                 :fixture-ids (into #{} (map :id) (get-in model [:rig :fixtures]))
                 :positions (into {} (keep (fn [f] (when-let [p (geometry/fixture-position f)] [(:id f) p])))
                                  (get-in model [:rig :fixtures]))}
        record {:schema schema :role-vocabulary vocabulary :role-source source
                :cues (->> (vals (get-in model [:registry :cues]))
                           (sort-by (juxt (comp string? :id) (comp str :id)))
                           (mapv (partial cue-intent context)))}]
    (assoc record :digest (replay/digest record))))
