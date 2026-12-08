(ns tolglow.rig.cue-intent
  "Project the authored fixture writes of a saved cue registry into fixture roles."
  (:require [afterglow.runtime.engine :as engine]
            [afterglow.runtime.replay :as replay]
            [tolglow.effects.prefabs :as prefabs]
            [tolglow.registry :as registry]
            [tolglow.rig.roles :as roles]
            [tolglow.spatial.targets :as targets]))

(def schema "tolglow-cue-intent/1")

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
     {:kind :output :entry (assoc (select-keys output [:attribute :value :opacity :premultiplied?]) :blend (or (:blend output) :replace))
      :heads (if-let [ids (:targets output)] (into #{} (filter heads) ids) default-heads)})
   (for [transform (get-in effect [:layer :transforms])]
     {:kind :transform :entry transform :heads transform-heads})
   (when (get-in effect [:spatial-volume :aim-at-volume?])
     [{:kind :volume-aim :entry {:attribute :aim} :heads default-heads}])))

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
               {:write-digest (replay/digest
                               {:writes (mapv (fn [{:keys [kind entry heads]}] [kind entry (coverage context heads)]) writes)
                                :parameters (registry/resolve-params (:params effect)
                                                                     (merge (:params cue) (:saved-params cue)))
                                :program (write-program model effect)})})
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

  This operation reads the saved registry and rig only. It does not evaluate
  frames, sample signals or resolve performance-time launch overrides."
  [model]
  (let [{:keys [source vocabulary groups]} (roles/role-map (:rig model))
        context {:model model :groups groups :role-by-head (role-index groups)
                 :fixture-ids (into #{} (map :id) (get-in model [:rig :fixtures]))}
        record {:schema schema :role-vocabulary vocabulary :role-source source
                :cues (->> (vals (get-in model [:registry :cues]))
                           (sort-by (juxt (comp string? :id) (comp str :id)))
                           (mapv (partial cue-intent context)))}]
    (assoc record :digest (replay/digest record))))
