(require '[afterglow.render.ir :as ir] '[afterglow.runtime.reuse :as reuse]
         '[tolglow.compiler :as compiler] '[tolglow.demo :as demo] '[tolglow.compiler.batch :as batch]
         '[tolglow.showcase.looks :as looks] '[tolglow.showcase.rig :as rig])

(defn nodes [expression]
  (tree-seq #(and (map? %) (vector? (:args %))) :args expression))

(def archived-gate
  {:op :floor :args [{:op :add :args [{:op :fract :args [{:op :divide :args [{:op :beat :clock :absolute} {:op :const :value 2.0}]}]} {:op :const :value 0.5}]}]})

(defn expressions [definition]
  (keep :expression (:outputs (compiler/compile-plan definition))))

(def strobe-gate
  (let [constant (fn [value] {:op :const :value value})
        argument (fn [key] {:op :param :key key :type :number})
        node (fn [op & args] {:op op :args (vec args)})
        phase (node :fract (node :multiply {:op :beat :clock :absolute} (argument :rate)))]
    (node :floor (node :clamp (node :add (constant 1.0) (node :subtract (argument :duty) phase))
                       (constant 0.0) (constant 1.0)))))

(defn rewrite [root needle value]
  (cond
    (.equals ^Object needle root) {:op :const :value value}
    (vector? (:args root)) (update root :args #(mapv (fn [x] (rewrite x needle value)) %))
    :else root))

(defn matches? [needle expressions]
  (boolean (some #(.equals ^Object needle %) (mapcat nodes expressions))))

(defn program-audit [model]
  (let [fixtures (get-in model [:rig :fixtures])
        definitions (sort-by :id (vals (get-in model [:registry :effects])))
        source (some #(when (= :color (:attribute %)) (:expression %)) (:outputs (compiler/compile-plan looks/strobe)))
        registers (ir/compile-batch {:color source})]
    {:fixtures (count fixtures)
     :strobe-field-program {:constant-instructions (count (:constant-fields registers))
                            :per-head-instructions (count (:per-head registers))
                            :coordinates (count (filter #(#{[:position] [:surface-uv]} %) (ir/input-paths source)))}
     :definitions (count definitions)
     :archived-gate-ids (into [] (comp (filter #(matches? archived-gate (expressions %))) (map :id)) definitions)
     :strobe-gate-ids (into [] (comp (filter #(matches? strobe-gate (expressions %))) (map :id)) definitions)
     :strobe-gate strobe-gate
     :selected (mapv (fn [definition]
                       (let [plan (compiler/compile-plan definition)
                             program (batch/compile-effect definition fixtures {:bind-pure reuse/evaluator})]
                         {:id (:id definition)
                          :backend (:backend (meta program))
                          :arithmetic-integer-keys (into [] (keep (fn [[id schema]] (when (= :integer (:type schema)) id))) (:schemas plan))
                          :clock-and-parameter-paths (mapv #(ir/input-paths %) (expressions definition))
                          :coordinate-samples (:coordinate-samples (meta program))}))
                     (filter #(#{:strobe :run :matrix-chase} (:id %)) definitions))}))

(defn endpoint-vector [value]
  (mapv #(Double/doubleToRawLongBits (double %)) value))

(defn verify-boundaries []
  (let [expression (some #(when (= :color (:attribute %)) (:expression %))
                         (:outputs (compiler/compile-plan looks/strobe)))
        source (ir/compile-batch {:color expression})
        plan-for (fn [value] (ir/compile-batch {:color (rewrite expression strobe-gate value)}))
        low (plan-for 0.0)
        high (plan-for 1.0)
        choose (ir/compile-expression strobe-gate)
        positions [[0.0 0.0 0.0] [1.0 -2.0 3.0]]
        field (fn [plan env] (endpoint-vector (get-in (ir/evaluate-batch plan env positions) [:outputs :color :values])))
        cases (for [rate [0.5 1.0 1.21 2.73 4.0 8.0]
                    duty [0.05 0.3 0.35 0.6 1.0]
                    level [0.0 -0.0 0.125 0.9 1.0]
                    cycle [-31.0 -1.0 0.0 1.0 32.0 (Math/scalb 1.0 (int 45))]
                    edge [0.0 duty]
                    :let [boundary (/ (+ cycle edge) rate)]
                    beat [(Math/nextDown (double boundary)) boundary (Math/nextUp (double boundary))]]
                {:beat beat :params {:tint [0.42 0.27 0.79] :lightness 0.6 :rate rate :duty duty :level level}})]
    (reduce (fn [counts env]
              (let [value (choose env)
                    actual (condp = value 0.0 (field low env) 1.0 (field high env))
                    expected (field source env)]
                (when-not (= expected actual)
                  (throw (ex-info "Raw typed field bits differ at a strobe boundary" {:env env :expected expected :actual actual})))
                (update counts value (fnil inc 0))))
            {} cases)))

(try
  (prn (program-audit {:rig (rig/rig) :registry {:effects (into {} (map (juxt :id :effect)) looks/catalogue)}}))
  (prn (assoc (select-keys (program-audit (demo/model)) [:fixtures :definitions :archived-gate-ids :strobe-gate-ids]) :corpus :demo))
  (prn {:boundary-cases-by-endpoint (verify-boundaries)})
  (finally (shutdown-agents)))
