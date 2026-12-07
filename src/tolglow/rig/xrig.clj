(ns tolglow.rig.xrig
  "The translation record, tolglow-xrig/1 (#887, spec
  docs/research/native-agent/cross-rig.md section 3, \"The translation
  record\" and \"Replay\"; schema resources/schemas/xrig-1.schema.json).

  A translation is partly judgement, so its product is a record: every
  decision with a stable ID, the digest of exactly what it read, its class,
  candidates, default, choice, actor and the decisions it depends on. Applying
  the record to the source show and the target rig gives the same show every
  time, with no model call and no clock.

    (require '[tolglow.rig.xrig :as xrig] '[tolglow.showcase :as showcase])
    (def source (showcase/model))
    (def r (xrig/record source :movers-pars-pixels))
    (= (get-in r [\"result\" \"digest\"])
       (:digest (xrig/apply-record source :movers-pars-pixels r)))
    (def r2 (xrig/choose r \"d-role-overhead.beam\" \"to:back.beam\"))
    (xrig/stale r2 source :movers-pars-pixels)          ; the choice's dependants
    (xrig/refresh r2 source :movers-pars-pixels)        ; derived again
    (xrig/counterfactual r source :movers-pars-pixels other-rules)

  The record is JSON-shaped data (string keys) so it validates and exports as
  it is. \"signals\" is the signal plan (tolglow.rig.signal-plan, #886): one
  decision per live signal the show depends on, against the target's signal
  inventory (opts :signals, saved under target.inventory when asserted). Look
  distances stay empty until the look measure (#890) exists; model decisions
  (#888) name their tolglow-agent-log/1 record under \"log\".

  Everything here is pure."
  (:require [afterglow.control.pages :as pages]
            [afterglow.runtime.replay :as replay]
            [clojure.string :as str]
            [tolglow.rig.signal-plan :as signal-plan]
            [tolglow.rig.translate :as translate]))

(def schema-id "tolglow-xrig/1")

(def ^:private classes {:resolved "deterministic" :open "judgement" :blocked "operator"})

(defn- label [x] (cond (keyword? x) (subs (str x) 1) (string? x) x (nil? x) nil :else (str x)))

(defn- jsonish
  "Plain JSON data: keywords as strings without the colon, map keys as
  strings, sets as sorted arrays."
  [x]
  (cond (map? x) (into (sorted-map) (map (fn [[k v]] [(label k) (jsonish v)])) x)
        (set? x) (vec (sort (map jsonish x)))
        (sequential? x) (mapv jsonish x)
        (keyword? x) (label x)
        (ratio? x) (double x)
        :else x))

(def ^:private decision-keys
  #{:decision-id :kind :id :version :param :rule :resolution :reason :inputs :depends :by
    :default :candidates :chosen :cue-id :facet})

(defn- decision
  "One record decision from a translate decision."
  [d]
  (let [detail (apply dissoc d decision-keys)]
    (cond-> {"id" (:decision-id d)
             "kind" (label (:kind d))
             "subject" (jsonish (vec (remove nil? [(:kind d) (:id d) (:version d) (or (:param d) (:facet d))])))
             "rule" (label (:rule d))
             "class" (classes (:resolution d))
             "resolution" (label (:resolution d))
             "reason" (label (:reason d))
             "inputs" (:inputs d)
             "depends" (vec (:depends d))
             "by" (label (:by d))}
      (:candidates d) (assoc "default" (:default d)
                             "candidates" (mapv (fn [c] {"id" c}) (:candidates d))
                             "chosen" (:chosen d))
      (seq detail) (assoc "detail" (jsonish detail)))))

(defn- document
  "The parts of a show document a result digest covers."
  [model]
  (select-keys model [:show-id :rig :registry :settings :pages :variables :assignments :compositions]))

(defn result-digest
  "The digest of a translated show document."
  [model]
  (replay/digest (document model)))

(defn- choices
  "Every decision in record not taken by the rules, as translate choices."
  [record]
  (into {} (for [d (get record "decisions")
                 :when (and (contains? d "chosen") (not= "rule" (get d "by")))]
             [(get d "id") {:chosen (get d "chosen") :by (keyword (get d "by"))}])))

(defn- rule-table [record rules]
  (let [rules (or rules translate/rules)]
    (when (and record (not= (:id rules) (get-in record ["translator" "rules"])))
      (throw (ex-info "The record was made under another rule table; pass it as :rules"
                      {:record (get-in record ["translator" "rules"]) :rules (:id rules)})))
    rules))

(defn- asserted-signals
  "The operator's signal inventory saved in record, as opts :signals, or nil
  when the record derived it from the target."
  [record]
  (when (get-in record ["target" "inventory" "asserted"])
    (get-in record ["target" "inventory" "signals"])))

(defn- build
  [source-model target {:keys [policy rules signals choices] :as opts} result]
  (let [{:keys [model] rec :record} result
        inventory (signal-plan/inventory target signals)
        signals (signal-plan/plan source-model inventory (:id rules) choices)
        dropped (into #{} (keep #(when (= "lost" (get % "chosen")) (second (get % "subject")))) (:drops result))
        ;; A dropped cue's own decisions no longer stand for anything.
        decisions (-> (into [] (remove #(and (= "cue" (get % "kind")) (dropped (str (second (get % "subject"))))))
                            (map decision (:decisions rec)))
                      (into (:decisions signals))
                      (into (:drops result)))
        already-lost (into #{} (keep #(when (= :cue (:kind %)) (label (:id %)))) (:lost rec))
        role-ds (filter #(= "role" (get % "kind")) decisions)
        source-digest (replay/digest (document source-model))
        target-digest (:rig (:target rec))
        policy (merge {:seed 0 :weights {} :pins []} policy)]
    {"schema" schema-id
     "id" (str "xr-" (subs (replay/digest [source-digest target-digest (:id rules)]) 0 12))
     "source" {"artifact" "show" "show_id" (label (:show-id source-model)) "digest" source-digest
               "rig" {"digest" (get-in rec [:source :rig]) "class" nil}}
     "target" {"rig" {"digest" target-digest "class" (label (get-in rec [:target :reference]))}
               "signals" (signal-plan/inventory-digest inventory)
               "inventory" {"asserted" (:asserted? inventory)
                            "signals" (into (sorted-map) (map (fn [[id kind]] [id (label kind)])) (:signals inventory))}}
     "translator" {"rules" (:id rules) "look" nil}
     "policy" (jsonish policy)
     "roles" (into (sorted-map)
                   (for [d role-ds]
                     [(second (get d "subject"))
                      (get-in d ["detail" "target-role"])]))
     "decisions" decisions
     "signals" (:signals signals)
     "report" {"lost" (into (jsonish (:lost rec))
                            (for [d (:drops result) :when (and (= "lost" (get d "chosen"))
                                                               (not (already-lost (second (get d "subject")))))]
                              {"kind" "cue" "id" (second (get d "subject")) "reason" "dropped-by-operator"}))
               "stretched" [] "skipped" [] "stand_ins" (:stand-ins signals)
               "unfollowed_source_heads" (:unfollowed-source-heads rec)
               "unused_target_heads" (:unused-target-heads rec)}
     "result" {"digest" (result-digest model)}}))

(def ^:private drop-prefix "d-drop-cue-")

(defn drop-decision-id
  "The record ID of the operator's decision to drop a cue on purpose (XO2)."
  [cue-id]
  (str drop-prefix (label cue-id)))

(defn- dropped-cues
  "Source cue IDs the record's choices drop, sorted, each with its choice."
  [source-model choices]
  (let [by-decision (into {} (map (fn [id] [(drop-decision-id id) id])) (keys (get-in source-model [:registry :cues])))]
    (sort-by (comp label key)
             (for [[decision choice] choices
                   :when (str/starts-with? decision drop-prefix)
                   :let [cue-id (by-decision decision)]
                   :when cue-id]
               [cue-id choice]))))

(defn- without-cue
  "model without cue-id, as the shared :cue/delete leaves it: out of the
  registry, the recent page and every page cell."
  [model cue-id]
  (-> model
      (update-in [:registry :cues] dissoc cue-id)
      (pages/forget-cue cue-id)
      (update :pages translate/carried-pages (dissoc (get-in model [:registry :cues]) cue-id))))

(defn- drop-decisions
  "The translated model with the cues the operator dropped removed, and one
  operator decision per drop choice (kept or lost)."
  [source-model model rules choices]
  (reduce (fn [acc [cue-id {:keys [chosen by]}]]
            (cond-> (update acc :decisions conj
                            {"id" (drop-decision-id cue-id) "kind" "drop" "subject" ["cue" (label cue-id)]
                             "rule" "XO2" "class" "operator" "resolution" "resolved"
                             "reason" (if (= "lost" chosen) "dropped-by-operator" "kept-by-operator")
                             "inputs" (replay/digest {:rules (:id rules) :cue (get-in source-model [:registry :cues cue-id])})
                             "depends" [] "by" (label (or by :human))
                             "default" "keep" "candidates" [{"id" "keep"} {"id" "lost"}] "chosen" chosen})
              (= "lost" chosen) (update :model without-cue cue-id)))
          {:model model :decisions []}
          (dropped-cues source-model choices)))

(defn- translated
  "translate/translate plus the operator's drops: {:model :record :drops}."
  [source-model target {:keys [rules choices] :as opts}]
  (let [result (translate/translate source-model target opts)
        {:keys [model decisions]} (drop-decisions source-model (:model result) rules choices)]
    (assoc result :model model :drops decisions)))

(defn drop-cue
  "record with cue-id dropped on purpose by an operator (XO2): an operator
  decision whose choice is \"lost\", the result marked stale. `refresh` then
  derives the show without the cue; choosing \"keep\" on the decision brings
  it back. at is an optional timestamp string."
  ([record cue-id] (drop-cue record cue-id nil))
  ([record cue-id at]
   (let [id (drop-decision-id cue-id)
         d (cond-> {"id" id "kind" "drop" "subject" ["cue" (label cue-id)] "rule" "XO2" "class" "operator"
                    "resolution" "resolved" "reason" "dropped-by-operator" "inputs" (replay/digest [:pending id])
                    "depends" [] "by" "human" "default" "keep"
                    "candidates" [{"id" "keep"} {"id" "lost"}] "chosen" "lost"}
             at (assoc "at" at))]
     (-> record
         (update "decisions" (fn [ds] (conj (vec (remove #(= id (get % "id")) ds)) d)))
         (assoc-in ["result" "stale"] true)))))

(defn derive-record
  "Translate source-model onto target under opts (:choices, :rules, :policy,
  :signals the operator's signal inventory, see tolglow.rig.signal-plan) and
  return {:model :record}, the record in tolglow-xrig/1."
  [source-model target {:keys [rules] :as opts}]
  (let [rules (or rules translate/rules)
        result (translated source-model target (assoc (dissoc opts :signals) :rules rules))]
    {:model (:model result) :record (build source-model target (assoc opts :rules rules) result)}))

(defn record
  "The tolglow-xrig/1 record of translating source-model onto target (a
  reference rig ID or a show model) with the rules alone. opts: :policy
  {:seed :weights :pins}, :rules (a rule table, default translate/rules)."
  ([source-model target] (record source-model target {}))
  ([source-model target opts] (:record (derive-record source-model target opts))))

(defn valid-saved-state?
  "Structure of a record saved in a show (the full check is the schema)."
  [r]
  (and (map? r) (= schema-id (get r "schema")) (string? (get r "id"))
       (vector? (get r "decisions"))
       (every? #(and (map? %) (string? (get % "id")) (string? (get % "inputs"))) (get r "decisions"))
       (string? (get-in r ["result" "digest"]))))

(defn translate-show
  "The translated show with its record saved beside it, under
  [:extensions translate/record-key], so it is in every save and full
  backup. The record does not change the result digest."
  ([source-model target] (translate-show source-model target {}))
  ([source-model target opts]
   (let [{:keys [model record]} (derive-record source-model target opts)]
     (assoc-in model [:extensions translate/record-key] record))))

(defn saved-record
  "The translation record saved in a show, or nil."
  [model]
  (get-in model [:extensions translate/record-key]))

(defn apply-record
  "Pure apply: the show record describes, from source-model and target alone.
  Calls no model and reads no clock. Returns {:model :digest}."
  ([source-model target record] (apply-record source-model target record {}))
  ([source-model target record {:keys [rules]}]
   (let [rules (rule-table record rules)
         {:keys [model]} (translated source-model target {:rules rules :choices (choices record)})]
     {:model model :digest (result-digest model)})))

(defn translate-run-record
  "run-record (tolglow.integrations.live-runs) translated as record says:
  its rules and choices, so a take's launch follows the same role
  assignment as the show apply-record gives. A take whose cue the record
  drops or loses is removed and listed. Returns {:run-record :decisions :lost}."
  [source-model target record run-record]
  (let [rules (rule-table record nil)
        cues (set (keys (get-in (:model (translated source-model target {:rules rules :choices (choices record)}))
                                [:registry :cues])))
        result (translate/translate-run-record source-model target run-record {:rules rules :choices (choices record)})
        dropped (into (sorted-map) (remove (comp cues :cue-id val)) (get-in result [:run-record :takes]))]
    (-> result
        (update-in [:run-record :takes] #(apply dissoc % (keys dropped)))
        (update-in [:run-record :take-order] #(if (map? %) (into (empty %) (remove (comp (set (keys dropped)) val)) %) %))
        (update :lost into (for [[id t] dropped] {:kind :take :id id :cue-id (:cue-id t) :reason :cue-dropped})))))

(defn- by-id [record] (into {} (map (juxt #(get % "id") identity)) (get record "decisions")))

(defn- dependants
  "Every decision that depends on id, directly or through others."
  [record id]
  (let [children (reduce (fn [m d] (reduce #(update %1 %2 (fnil conj #{}) (get d "id")) m (get d "depends")))
                         {} (get record "decisions"))]
    (loop [todo [id] seen #{}]
      (if-let [x (first todo)]
        (let [new (remove seen (get children x))]
          (recur (into (vec (rest todo)) new) (into seen new)))
        seen))))

(defn choose
  "Set decision id to candidate choice by hand: the decision records a human
  actor and every decision that depends on it, and the result, are marked
  stale. at is an optional timestamp string; nothing here reads a clock."
  ([record id choice] (choose record id choice nil))
  ([record id choice at]
   (let [d (get (by-id record) id)]
     (when-not d (throw (ex-info "No such decision" {:id id})))
     (when-not (some #(= choice (get % "id")) (get d "candidates"))
       (throw (ex-info "Not a candidate of this decision" {:id id :choice choice
                                                           :candidates (mapv #(get % "id") (get d "candidates"))})))
     (let [stale (dependants record id)]
       (-> record
           (update "decisions" (fn [ds] (mapv (fn [x]
                                                (cond (= id (get x "id"))
                                                      (cond-> (assoc x "chosen" choice "by" "human")
                                                        at (assoc "at" at))
                                                      (stale (get x "id")) (assoc x "stale" true)
                                                      :else x))
                                              ds)))
           (assoc-in ["result" "stale"] true)
           (cond-> (= "signal" (get d "kind")) (signal-plan/rebind id choice)))))))

(defn stale
  "IDs of the decisions in record that no longer stand for target: those
  marked stale, those whose inputs digest changed (a fixture they read moved,
  say) and those that appeared or went away. Sorted."
  ([record source-model target] (stale record source-model target {}))
  ([record source-model target {:keys [rules]}]
   (let [rules (rule-table record rules)
         {fresh :record} (derive-record source-model target {:rules rules :choices (choices record) :signals (asserted-signals record)})
         old (by-id record) new (by-id fresh)]
     (vec (sort (for [id (into (set (keys old)) (keys new))
                      :when (or (get-in old [id "stale"])
                                (not= (get-in old [id "inputs"]) (get-in new [id "inputs"])))]
                  id))))))

(defn refresh
  "record with every stale decision derived again for target and every other
  decision kept byte for byte, human choices included. A human choice whose
  candidate no longer exists falls back to the default."
  ([record source-model target] (refresh record source-model target {}))
  ([record source-model target {:keys [rules] :as opts}]
   (let [rules (rule-table record rules)
         {fresh :record} (derive-record source-model target {:rules rules :choices (choices record) :signals (asserted-signals record)})
         old (by-id record)
         again (set (stale record source-model target opts))]
     (assoc fresh
            "id" (get record "id")
            "policy" (get record "policy")
            ;; A decision someone chose is derived again too: its detail
            ;; follows the choice. Same inputs and choice, same bytes.
            "decisions" (vec (for [d (get fresh "decisions")
                                   :let [id (get d "id") was (get old id)]]
                               (cond (again id) (cond-> d
                                                  ;; A re-derived human choice keeps when and why.
                                                  (and was (not= "rule" (get was "by"))) (merge (select-keys was ["at" "log"])))
                                     (and was (not= "rule" (get was "by"))) (merge d (select-keys was ["at" "log"]))
                                     :else was)))))))

(defn- outcome [d] (dissoc d "inputs" "stale" "at"))

(defn counterfactual
  "The same decision points under another rule table: the IDs of decisions
  whose outcome (anything but the inputs digest) changes, plus those that
  appear or go away. The record's own choices are kept."
  [record source-model target other-rules]
  (let [{other :record} (derive-record source-model target {:rules other-rules :choices (choices record) :signals (asserted-signals record)})
        a (by-id record) b (by-id other)]
    (vec (sort (for [id (into (set (keys a)) (keys b))
                     :when (not= (some-> (get a id) outcome) (some-> (get b id) outcome))]
                 id)))))

(defn summary
  "One line per decision that is not deterministic, plus stale ones."
  [record]
  (str/join "\n" (for [d (get record "decisions")
                       :when (or (not= "deterministic" (get d "class")) (get d "stale"))]
                   (str (get d "id") " " (get d "class") " chosen=" (get d "chosen" "-") " by=" (get d "by")
                        (when (get d "stale") " stale")))))
