(ns tolglow.compiler.batch
  "Rig-specific declarative compiler producing owned typed contributions.
  Compiler plans are immutable; each evaluation owns its new result arrays."
  (:require [afterglow.render.ir :as ir]
            [afterglow.runtime :as runtime]
            [afterglow.runtime.faults :as faults]
            [afterglow.runtime.keyframes :as keyframes]
            [afterglow.runtime.reuse :as reuse]
            [afterglow.time :as time]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.blocks :as blocks]
            [tolglow.compiler.capability :as capability]
            [tolglow.compiler.gradient :as gradient]
            [tolglow.lighting-match :as matching]
            [tolglow.registry :as registry]))

(defn- fail! [path message & [data]]
  (throw (ex-info message (merge {:errors [{:path path :message message}]} data))))

(defn- coordinates? [size point]
  (and (vector? point) (= size (count point)) (every? registry/finite-number? point)))

(defn- valid-fixture? [{:keys [id position surface-uv] :or {position [0 0 0]} :as fixture}]
  (and (map? fixture) (some? id) (coordinates? 3 position)
       (or (nil? surface-uv) (coordinates? 2 surface-uv))))

(defn- validate-rig! [fixtures]
  (when-not (and (vector? fixtures) (every? valid-fixture? fixtures)
                 (= (count fixtures) (count (set (map :id fixtures)))))
    (fail! [:fixtures] "Batch compiler needs distinct fixture IDs, finite xyz positions and optional finite [u v] pairs")))

(defn- select-targets [fixtures selected {:keys [targets attribute] :as output}]
  ;; A head without the output's attribute is skipped, never faulted (#688).
  (let [targets (when (some? targets) (set targets))
        fixtures (filterv #(and (or (nil? selected) (contains? selected (:id %)))
                                (or (nil? targets) (contains? targets (:id %)))
                                (capability/capable? % attribute)) fixtures)]
    (when (seq fixtures)
      (cond-> (assoc output :target-ids (mapv :id fixtures) :positions (mapv #(:position % [0 0 0]) fixtures))
        (some :surface-uv fixtures) (assoc :surface-uvs (mapv :surface-uv fixtures))))))

(defn- flat-positions
  "Ordered world positions as one flat double[] of xyz triples. ir/evaluate-batch
  converts each coordinate with `double` on the vector path, so the values are
  the same doubles it would load from the authored vectors."
  ^doubles [positions]
  (let [n (count positions), flat (double-array (* 3 n))]
    (dotimes [i n]
      (let [point (nth positions i)]
        (dotimes [axis 3] (aset flat (+ (* 3 i) axis) (double (nth point axis))))))
    flat))

(defn- flat-surface-uvs
  "Ordered surface UVs as one flat double[] of pairs. An uncharted head takes its
  world x/y, as ir/evaluate-batch does for a nil entry."
  ^doubles [surface-uvs positions]
  (let [n (count surface-uvs), flat (double-array (* 2 n))]
    (dotimes [i n]
      (let [point (or (nth surface-uvs i) (nth positions i))]
        (dotimes [axis 2] (aset flat (+ (* 2 i) axis) (double (nth point axis))))))
    flat))

(def ^:private coordinate-slots
  ;; ir/evaluate-batch input slots: xyz at 0–2, then u and v at 3–4.
  {:position {:x 0 :y 1 :z 2} :surface-uv {:u 3 :v 4}})

(defn- coordinate-axes
  "Sorted input slots of the coordinates that a group's expressions read."
  [expressions]
  (into (sorted-set)
        (comp (mapcat #(tree-seq (fn [node] (and (map? node) (vector? (:args node)))) :args %))
              (keep #(get-in coordinate-slots [(:op %) (:axis %)])))
        (vals expressions)))

(defn- coordinate-classes
  "Group targets by the exact bits of the coordinates in `axes`, in order of
  first appearance. A field reads nothing else that differs between targets,
  so every member of a class evaluates to the same bits as its first member.
  Return nil when more than half of the targets are distinct: then sampling
  saves little and the indirection costs more than it removes."
  [axes ^doubles positions ^doubles uvs]
  (let [n (quot (alength positions) 3)
        limit (quot n 2)
        readers (mapv (fn [slot]
                        (cond (< slot 3) [positions 3 slot]
                              uvs [uvs 2 (- slot 3)]
                              :else [positions 3 (- slot 3)]))
                      axes)
        bits (fn [[^doubles values width offset] i]
               (Double/doubleToRawLongBits (aget values (+ (* (long width) (long i)) (long offset)))))
        ;; The common single-axis case keys on the bits alone (one boxed Long).
        tuple (if (= 1 (count readers))
                (let [reader (first readers)] (fn [i] (bits reader i)))
                (fn [i] (mapv #(bits % i) readers)))
        index (java.util.HashMap.)
        classes (int-array n)]
    (loop [i 0, firsts (transient [])]
      (cond
        (> (count firsts) limit) nil
        (< i n) (let [key (tuple i), known (.get index key)]
                  (if known
                    (do (aset classes i (int known)) (recur (inc i) firsts))
                    (let [class (count firsts)]
                      (.put index key (int class))
                      (aset classes i (int class))
                      (recur (inc i) (conj! firsts i)))))
        :else
        (let [firsts (persistent! firsts)
              k (count firsts)
              sample-positions (double-array (* 3 k))
              sample-uvs (when uvs (double-array (* 2 k)))]
          (dotimes [j k]
            (let [i (long (nth firsts j))]
              (System/arraycopy positions (* 3 i) sample-positions (* 3 j) 3)
              (when uvs (System/arraycopy uvs (* 2 i) sample-uvs (* 2 j) 2))))
          {:classes classes :positions sample-positions :surface-uvs sample-uvs :samples k})))))

(defn- expand-field
  "A fresh array over every target, copied from its class's sample."
  ^doubles [^doubles samples ^ints classes components]
  (let [n (alength classes), k (long components), out (double-array (* n k))]
    (dotimes [i n]
      (let [from (* k (aget classes i)), to (* k i)]
        (dotimes [c k] (aset out (+ to c) (aget samples (+ from c))))))
    out))

(defn- evaluate-classes
  "Evaluate once per coordinate class and expand to the group's own targets."
  [plan env {:keys [^ints classes positions surface-uvs]}]
  (let [sampled (ir/evaluate-batch plan env positions surface-uvs)]
    {:count (alength classes)
     :outputs (update-vals (:outputs sampled)
                           #(assoc % :values (expand-field (:values %) classes (:components %))))}))

(defn- output-groups [outputs {:keys [prepare-group bind-pure coordinate-classes?]}]
  ;; Group only consecutive, independent fields. Duplicate attributes force a
  ;; new layer, so replace/add/max order remains the scalar compiler's order.
  (let [groups (reduce (fn [groups {:keys [target-ids positions surface-uvs] :as output}]
                         (let [previous (peek groups)
                               compatible? (and previous (= (:blend previous) (:blend output))
                                                (= (:target-ids previous) target-ids)
                                                (not (contains? (:expressions previous) (:attribute output))))]
                           (if compatible?
                             (conj (pop groups) (assoc-in previous [:expressions (:attribute output)] (:expression output)))
                             (conj groups {:target-ids target-ids :positions positions :surface-uvs surface-uvs :blend (:blend output)
                                           :expressions {(:attribute output) (:expression output)}}))))
                       [] outputs)]
    (mapv (fn [{:keys [expressions positions surface-uvs] :as group}]
            (let [plan (ir/compile-batch expressions)
                  uvs (when (:surface-uv? plan) surface-uvs)]
              (if prepare-group
                (assoc group :prepared (if uvs (prepare-group expressions positions plan uvs)
                                         (prepare-group expressions positions plan)))
                (let [;; The numeric contract has already read the authored coordinates.
                      flat-uvs (when uvs (flat-surface-uvs uvs positions))
                      flat-xyz (flat-positions positions)
                      components (reduce + (map :components (:outputs plan)))
                      ;; Let the evaluator report its usual error above the component limit.
                      classes (when (and coordinate-classes? (<= (* (count positions) components) 4000000))
                                (when-let [axes (seq (coordinate-axes expressions))]
                                  (coordinate-classes axes flat-xyz flat-uvs)))
                      evaluate (if classes
                                 (fn [env] (evaluate-classes plan env classes))
                                 (fn [env] (ir/evaluate-batch plan env flat-xyz flat-uvs)))
                      inputs (into [] (comp (mapcat ir/input-paths)
                                            (remove #{[:position] [:surface-uv]}) (distinct)) (vals expressions))]
                  ;; finish-fields never writes to evaluated arrays, so the
                  ;; binding may retain and return them without a copy.
                  (assoc (dissoc group :positions :surface-uvs)
                         :samples (:samples classes)
                         :evaluate (if bind-pure
                                     (bind-pure {:pure? true :inputs inputs :shared-outputs? true} evaluate)
                                     evaluate))))))
          groups)))

(defn- finish-fields
  "Validate IR results before publication and scale envelope attributes.
  Evaluated arrays are read-only: a pure binding may retain them and return
  them again on a later frame or to another worker. A scaled attribute gets a
  new array that this frame owns; unscaled attributes keep the evaluated one."
  [outputs envelope-result envelope-attributes hdr?]
  (reduce-kv
   (fn [finished attribute {:keys [values] :as field}]
     (let [^doubles values values
           geometric? (contains? compiler/geometry-attributes attribute)
           emission-hdr? (and hdr? (compiler/hdr-attribute? attribute))
           scale (double (if (and envelope-result (contains? envelope-attributes attribute))
                           (:value envelope-result) 1.0))
           ^doubles scaled (when-not (== 1.0 scale) (double-array (alength values)))]
       (dotimes [index (alength values)]
         (let [value (* scale (aget values index))]
           (when-not (and (Double/isFinite value) (or geometric? (and (<= 0.0 value) (or emission-hdr? (<= value 1.0)))))
             (fail! [:outputs attribute :value]
                    (if geometric? "World coordinates must be finite"
                        "Computed fixture output must be finite and within [0,1]")))
           (when scaled (aset scaled index value))))
       (if scaled (assoc finished attribute (assoc field :values scaled)) finished)))
   outputs outputs))

(defn- contribution [{:keys [target-ids evaluate blend prepared expressions]} env envelope-result envelope-attributes hdr?]
  (let [batch {:target-ids target-ids :blend blend}]
    {:kind :batch
     :batch
     (if prepared
       (assoc batch :field-request
              {:group prepared :hdr? hdr? :env (dissoc env :state)
               :scales (when envelope-result
                         (into {} (for [attribute (keys expressions) :when (envelope-attributes attribute)]
                                    [attribute (:value envelope-result)])))})
       (let [result (evaluate env)]
         (merge (assoc result :outputs (finish-fields (:outputs result) envelope-result envelope-attributes hdr?))
                batch)))}))

(defn- floating-value? [value]
  (if (vector? value) (every? floating-value? value)
      (or (instance? Double value) (instance? Float value))))

(defn- double-value? [value]
  (if (vector? value) (every? double-value? value)
      (instance? Double value)))

(defn- exact-value? [value]
  (if (vector? value) (some exact-value? value)
      (or (ratio? value) (instance? java.math.BigDecimal value)
          (and (integer? value) (not (<= (- 9007199254740992) value 9007199254740992))))))

(defn- needs-scalar? [value arithmetic? look?]
  (if look?
    ;; Even a bare exact 0 or 1 can change a later opacity blend with an exact
    ;; scalar backdrop when represented as a double before rendering.
    (not (double-value? value))
    (or (exact-value? value) (and arithmetic? (not (floating-value? value))))))

(defn- coerces-position? [{:keys [op args]}]
  ;; The scalar IR passes these unary functions through double. For binary
  ;; arithmetic the floating literal must be an immediate sibling: a later
  ;; cast cannot repair rounded intermediate integer calculations.
  (or (#{:sin :cos :abs :floor :sqrt :pow} op)
      (and (#{:add :subtract :multiply :divide} op) (= 2 (count args))
           (some #(and (= :const (:op %)) (number? (:value %)) (floating-value? (:value %))) args))))

(defn- exact-coordinates? [op nodes arithmetic? points look?]
  (let [axis-index {:x 0 :y 1 :z 2 :u 0 :v 1}
        axis #(when (= op (:op %)) (axis-index (:axis %)))
        axes (into #{} (keep axis) nodes)
        exact-axes (when arithmetic?
                     (into #{} (comp (remove coerces-position?) (mapcat :args) (keep axis)) nodes))]
    (and (seq axes)
         (some (fn [p] (some #(needs-scalar? (nth p %) (contains? exact-axes %) look?) axes)) points))))

(defn- exact-position? [{:keys [nodes arithmetic? positions surface-uvs]} look?]
  (or (exact-coordinates? :position nodes arithmetic? positions look?)
      (exact-coordinates? :surface-uv nodes arithmetic?
                          (if surface-uvs (map #(or %1 %2) surface-uvs positions) positions) look?)))

(defn- numeric-contract [outputs look?]
  (let [expressions (mapv (fn [output]
                            (let [nodes (tree-seq #(and (map? %) (vector? (:args %))) :args (:expression output))]
                              {:nodes nodes :positions (:positions output) :surface-uvs (:surface-uvs output)
                               :arithmetic? (some #(not (#{:const :param :position :surface-uv :time :beat :bar :phrase :vec2 :vec3 :vec4} (:op %))) nodes)})) outputs)
        nodes (mapcat :nodes expressions)
        arithmetic-nodes (mapcat :nodes (filter :arithmetic? expressions))
        params (fn [nodes] (set (keep #(when (= :param (:op %)) (:key %)) nodes)))]
    {:parameter-keys (params nodes)
     :arithmetic-parameter-keys (params arithmetic-nodes)
     :clock-keys (set (keep #(case (:op %)
                             :time (if (= :absolute (:clock % :elapsed)) :time-ms :elapsed-ms)
                             (:beat :bar :phrase) (if (= :absolute (:clock % :elapsed)) :beat :elapsed-beats)
                             nil) nodes))
     :reasons (cond-> []
                (some (fn [{:keys [nodes arithmetic?]}]
                        (some #(needs-scalar? % arithmetic? look?)
                              (map :value (filter #(= :const (:op %)) nodes)))) expressions)
                (conj :exact-literal)
                (some #(exact-position? % look?) expressions)
                (conj :exact-position))}))

(defn- exact-environment? [{:keys [arithmetic-parameter-keys parameter-keys clock-keys]} env look?]
  (or (some (fn [key]
              (let [value (get-in env [:params key])]
                (needs-scalar? value (contains? arithmetic-parameter-keys key) look?))) parameter-keys)
      (some #(needs-scalar? (get env %) true look?) clock-keys)))

(defn- build-effect
  "Compile definition against a captured rig to the ordinary pure step contract.

  Numeric IR outputs, envelopes, stable-ID selectors and duplicate output layers
  use typed fields. World aim points and directions remain signed vec3 fields.
  Tweens use the scalar compiler. Integer-position arithmetic that can remain exact falls back;
  exact parameters or integer clocks select the scalar step for that frame.
  This conservative policy preserves scalar numeric semantics at byte boundaries.
  Unsupported expressions still fail normal validation; they
  are never executed as arbitrary code. Function metadata reports :backend and
  :fallback-reasons. Recompile when the rig or definition changes.

  CPU groups evaluate on flat coordinate arrays captured at compile time. A
  CPU group whose fields read at most half as many distinct coordinate tuples
  as it has targets evaluates once per tuple and copies the exact result to
  each target; metadata :coordinate-samples reports the tuple count per group.
  {:coordinate-classes? false} evaluates every target. It is a compiler test
  and benchmark switch (the plain oracle in one JVM), not a show option: the
  show compiles with the default.

  Responses work unchanged: (comp (compile-effect definition fixtures)
  response-middleware). The canonical model's parameters are not modified."
  ([definition fixtures] (build-effect definition fixtures {}))
  ([definition fixtures {:keys [enabled? prepare-group bind-pure coordinate-classes? ::look?]
                         :or {enabled? true coordinate-classes? true}}]
   (validate-rig! fixtures)
   (when-not (instance? Boolean enabled?) (fail! [:enabled?] "Batch selection must be boolean"))
   (when-not (instance? Boolean coordinate-classes?)
     (fail! [:coordinate-classes?] "Coordinate class selection must be boolean"))
   (let [definition (or (when (and enabled? (matching/active? definition))
                          (matching/static-definition definition fixtures (registry/output-entries (:outputs definition))))
                        definition)
         {:keys [schemas defaults gradients outputs selected block-plan envelope-fn envelope-attributes] :as plan} (compiler/compile-plan definition)
         selected-outputs (into [] (keep (partial select-targets fixtures selected)) outputs)
         numeric (numeric-contract selected-outputs look?)
         reasons (cond-> (:reasons numeric)
                   (matching/active? definition) (conj :matched-chroma)
                   (not enabled?) (conj :disabled)
                   (some :frame-only? outputs) (conj :tween)
                   (some :video outputs) (conj :video)
                   (:shader plan) (conj :shader))]
     (if (seq reasons)
       (when-not look?
         (vary-meta (compiler/compile-effect definition bind-pure
                      (when (matching/active? definition) (matching/prepare fixtures selected))
                      (when enabled? fixtures))
           merge {:backend :ordinary :fallback-reasons reasons}))
       (let [groups (output-groups selected-outputs {:prepare-group prepare-group :bind-pure bind-pure
                                                            :coordinate-classes? coordinate-classes?})
             fixture-index (when block-plan (blocks/fixture-index fixtures))
             scalar-step (when-not look? (compiler/compile-effect definition bind-pure nil fixtures))
             expand-gradients (gradient/expander gradients)
             envelope-attributes (set envelope-attributes)]
         (with-meta
           (fn [{:keys [frame instance state] :as context}]
             (when-not (or (identical? fixtures (:fixtures frame)) (= fixtures (:fixtures frame [])))
               (fail! [:frame :fixtures] "Rig changed; rebuild the batch compiler before rendering"
                      {:type ::stale-rig}))
             (let [now (:time-ms frame), start (:started-at-ms instance 0)
                   _ (when-not (and (registry/finite-number? now) (registry/finite-number? start))
                       (fail! [:frame :time-ms] "Effect frame/start time must be finite milliseconds"))
                   params (expand-gradients (registry/resolve-accepted-params schemas defaults (:params instance)))
                   params (if block-plan (blocks/with-variables block-plan params frame) params)
                   releasing? (= :releasing (:phase instance))
                   clock (time/frame-clock frame)
                   envelope-result (when envelope-fn
                                     (envelope-fn (cond-> {:started-at-ms start
                                                          :started-at-beat (:started-at-beat instance)
                                                          :timing-meter (:timing-meter instance)}
                                                   releasing? (assoc :released-at-ms (:release-at-ms instance now)
                                                                     :released-at-beat (:release-at-beat instance))) clock))
                   done? (boolean (or (:done? context)
                                      (if envelope-fn (:done? envelope-result) releasing?)))
                   env {:time-ms now :elapsed-ms (max 0 (- now start)) :params params :state state
                        :beat (:beat clock)
                        :elapsed-beats (when (and (number? (:beat clock)) (number? (:started-at-beat instance)))
                                         (max 0 (- (:beat clock) (:started-at-beat instance))))
                        :meter (time/normalize-meter (:timing-meter instance))}
                   env (if (and block-plan (not done?))
                         (blocks/sample-inputs block-plan env (or (:transport-clock frame) clock)) env)
                   exact? (exact-environment? numeric env look?)
                   blocks (if (or done? exact?) []
                              (mapv #(contribution % env envelope-result envelope-attributes (:hdr? frame)) groups))]
               (if exact? (if look? ::scalar-required (scalar-step context))
                   (-> context
                       (blocks/observed block-plan env frame fixture-index)
                       (assoc :state (if done? state (blocks/with-phases state env)) :done? done?)
                       (runtime/append-contributions blocks)
                       (update :intents #(or % []))))))
           (blocks/step-info {:backend (if prepare-group :deferred :batch)
                              :fallback-reasons [] :dynamic-fallbacks [:exact-parameters :exact-clock]
                              :groups (count groups)
                              ;; Per group: distinct coordinate samples evaluated
                              ;; each frame, or nil when every target is.
                              :coordinate-samples (mapv :samples groups)} block-plan)))))))

(defn- normalized-literal? [value]
  (and (instance? Double value)
       ;; Interpolating negative zero can change its sign.
       (not (neg? (Double/compare (double value) 0.0)))
       (<= value 1.0)))

(defn- literal-wash? [{:keys [outputs params] :as definition}]
  ;; Restrict this to plain RGB/white paint with frozen target selection. Other
  ;; definition features, including authored keyframes, keep their sampler.
  (and (every? #{:id :version :params :targets :outputs} (keys definition))
       (empty? params)
       (map? outputs)
       (seq outputs)
       (every? (fn [[attribute value]]
                 (case attribute
                   :color (and (vector? value) (= 3 (count value)) (every? normalized-literal? value))
                   :white (normalized-literal? value)
                   false))
               outputs)))

(defn pure-bindings
  "Return the program's binding state, or nil. The lazy predictive CPU
  sampler can add bindings to this reference on its first evaluation."
  [step]
  (::pure-bindings (meta step)))

(defn activate-pure-bindings!
  "Allow a cached program that has returned to the frame to retain fields."
  [program]
  (when (:retired? @program)
    (locking program (swap! program assoc :retired? false))))

(defn- clear-bindings! [bindings]
  (doseq [binding bindings] (reuse/clear! binding)))

(defn retire-pure-bindings!
  "Drop a program's retained fields and mark any in-flight samples as retired."
  [program]
  (locking program
    (clear-bindings! (:bindings (swap! program assoc :retired? true)))))

(defn- clear-retired-sample! [program]
  ;; A timed-out worker may return from a miss after retirement cleared the cache.
  (when (and program (:retired? @program))
    (locking program
      (let [{:keys [retired? bindings]} @program]
        (when retired? (clear-bindings! bindings))))))

(defn- with-retirement [program step]
  (if program
    (with-meta (fn [ctx]
                 (try (step ctx)
                      (finally (clear-retired-sample! program))))
      (meta step))
    step))

(defn compile-effect
  "Compile the live backend. Future keyframes retain owned numeric samples. A
  deferred GPU rig uses its equivalent CPU field evaluator for predictive
  endpoints. Plain CPU RGB/white literals already produce the same field at
  every clock, so automatic windows can share one owned sample."
  ([definition fixtures] (compile-effect definition fixtures {}))
  ([definition fixtures options]
   (if (:reactive definition)
     (vary-meta (compiler/compile-effect definition nil nil fixtures)
                assoc :backend :ordinary :fallback-reasons [:reactive-inputs])
     (let [bind-pure (:bind-pure options)
           program (when bind-pure (atom {:bindings [] :retired? false}))
           ;; Both the initial build and the lazy CPU sampler close over the
           ;; same program's collector, wherever their compilation runs.
           options (cond-> options program
                     (assoc :bind-pure (fn [declaration calculate]
                                         (let [bound (bind-pure declaration calculate)]
                                           (swap! program update :bindings conj bound)
                                           bound))))
           built (build-effect definition fixtures options)
           eager-bindings? (and program (seq (:bindings @program)))
           step (if eager-bindings? (with-retirement program built) built)
           backend (:backend (meta step))
           compiled (cond
                      (and (= :batch backend) (literal-wash? definition)) (keyframes/time-invariant step)
                      (not (compiler/predictable-outputs? definition)) step
                      (= :deferred backend)
                      (let [cpu (delay (build-effect definition fixtures (dissoc options :prepare-group)))]
                        (keyframes/predictable step (with-retirement program (fn [ctx] (@cpu ctx)))))
                      :else (keyframes/predictable step))]
       ;; Empty eager programs have no fields to retire. Only a deferred
       ;; sampler can still add bindings after compilation has returned.
       (cond-> compiled
         (and program (or eager-bindings?
                          (and (= :deferred backend) (keyframes/predictable? compiled))))
         (vary-meta assoc ::pure-bindings program))))))

(defn expression-groups?
  "Whether definition, compiled against fixtures, would evaluate through
  expression groups: what a show with native expression groups prepares on
  its compute session, so compiles on the owner. The selection
  `build-effect` makes, without building anything."
  [definition fixtures]
  (let [definition (or (when (matching/active? definition)
                         (matching/static-definition definition fixtures (registry/output-entries (:outputs definition))))
                       definition)
        {:keys [outputs selected] :as plan} (compiler/compile-plan definition)
        selected-outputs (into [] (keep (partial select-targets fixtures selected)) outputs)
        numeric (numeric-contract selected-outputs false)]
    (boolean (and (seq selected-outputs) (empty? (:reasons numeric)) (not (matching/active? definition))
                  (not-any? :frame-only? outputs) (not-any? :video outputs) (not (:shader plan))))))

(defn compiler-for-rig
  "Return definition -> step, suitable for engine/advance and a shell-owned cache.
  The factory starts no threads and owns no mutable cache. Recreate it whenever
  the captured rig changes. Pass {:enabled? false} to select scalar execution."
  ([fixtures] (compiler-for-rig fixtures {}))
  ([fixtures options]
   (validate-rig! fixtures)
   (fn [definition] (compile-effect definition fixtures options))))

(defn- plain-look-expression? [expression]
  (cond
    (or (number? expression) (vector? expression)) (double-value? expression)
    (map? expression)
    (case (:op expression)
      :const (double-value? (:value expression))
      (:param :position :bar) true
      (:add :multiply :divide :sin :vec3)
      (and (vector? (:args expression)) (every? plain-look-expression? (:args expression)))
      false)
    :else false))

(defn- plain-look-program? [{:keys [outputs] :as definition}]
  ;; Keep exact world geometry, ordered/duplicate writes, authored samplers
  ;; and special effect programs on the same compiler as the raw forecast.
  (and (map? outputs) (seq outputs)
       (every? #{:color :dimmer :red :green :blue :white} (keys outputs))
       (not-any? #(contains? definition %) [:blocks :keyframes :layer :reactive :shader :spatial-volume])
       (not (matching/active? definition))
       (every? plain-look-expression? (vals outputs))))

(defn- compile-look-program [definition fixtures]
  (let [scalar (delay (compiler/compile-effect definition))
        typed (try
                (build-effect definition fixtures {::look? true})
                (catch Throwable error
                  (when-not (faults/recoverable? error) (throw error))))]
    (if (= :batch (:backend (meta typed)))
      (let [scalar-sample (fn [context] (@scalar context))
            step (with-meta
                   (fn [context]
                     (let [result (try (typed context)
                                       (catch Throwable error
                                         (if (faults/recoverable? error)
                                           ::scalar-required
                                           (throw error))))]
                       (if (= ::scalar-required result) (scalar-sample context) result)))
                   (meta typed))]
        (cond-> step
          (compiler/predictable-outputs? definition) (keyframes/predictable scalar-sample)))
      @scalar)))

(defn look-compiler
  "Compiler for one measured-look reader on a captured patch. Reuse plans for
  eligible admitted programs during this request. The scalar compiler handles
  other programs and predictive samples with the raw forecast's diagnostics."
  [fixtures programs]
  (let [plans (into {} (comp (filter plain-look-program?)
                            (map (fn [program]
                                   [program {:program program
                                             :step (delay (compile-look-program program fixtures))}])))
                    programs)]
    (fn [definition]
      (let [{:keys [program step]} (get plans definition)]
        ;; Clojure equality can conflate authored Float and Double literals,
        ;; as well as the two signed zeros. The plan captures the literal bits.
        (if (and step (.equals ^Object program definition))
          @step
          (compiler/compile-effect definition))))))
