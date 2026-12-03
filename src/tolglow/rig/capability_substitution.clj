(ns tolglow.rig.capability-substitution
  "Build and audition portable effect/cue candidates for matched fixture heads."
  (:require [afterglow.render.frame :as render]
            [afterglow.render.optics :as optics]
            [afterglow.render.photometry :as photometry]
            [tolglow.automation.prediction :as prediction]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.capability :as capability]
            [tolglow.lighting-budget :as budget]
            [tolglow.registry :as registry]))

(def table
  "Ordered candidate IDs by attribute. New transforms are added as data here
  and implemented against the same validation, admission and audition path."
  {:schema "xrig-rules/1"
   :rows {:zoom [:preserve-degrees :fixed-beam]}})

(defn- measured-range [fixture]
  (when (and (map? (:channels fixture)) (capability/capable? fixture :zoom)
             (empty? (photometry/errors (select-keys fixture [:zoom-range-deg]))))
    (:zoom-range-deg fixture)))

(defn- unit-level [level]
  (min 1.0 (max 0.0 level)))

(defn- zoom-replacement [target requested-deg]
  (let [[start end] (map double (:zoom-range-deg target))
        low (min start end)
        high (max start end)
        deg (max low (min high requested-deg))
        zoom (if (== start end) 0.0 (unit-level (/ (- deg start) (- end start))))]
    {:value {:op :const :value zoom}
     :report {:requested-deg requested-deg :target-deg deg
              :saturated? (not (== deg requested-deg))}}))

(defn- addressed? [target-id {:keys [targets]}]
  (or (nil? targets) (some #{target-id} targets)))

(defn- fixed-writes [effect target-id]
  (let [{:keys [outputs]} (compiler/compile-plan effect)]
    (into []
          (keep-indexed (fn [index {:keys [attribute evaluate inputs frame-only? blend] :as output}]
                          (when (and (= :zoom attribute) (addressed? target-id output))
                            (let [level (when (and evaluate (= :replace blend) (empty? inputs) (not frame-only?))
                                          (evaluate {}))]
                              {:index index
                               :level (when (and (registry/finite-number? level) (<= 0 level 1))
                                        (double level))}))))
          outputs)))

(defn- rewrite [candidate effect target writes]
  (let [replacements (into {}
                           (map (fn [{:keys [index requested-deg]}]
                                  [index (case candidate
                                           :preserve-degrees (zoom-replacement target requested-deg)
                                           :fixed-beam {:report {:requested-deg requested-deg
                                                                 :target-deg (:beam-angle target)
                                                                 :dropped? true}})]))
                           writes)
        outputs (into []
                      (keep-indexed (fn [index output]
                                      (when (addressed? (:id target) output)
                                        (if-let [{:keys [value]} (get replacements index)]
                                          (when (some? value) (assoc output :value value))
                                          output))))
                      (registry/output-entries (:outputs effect)))]
    {:effect (assoc effect :outputs outputs :targets [(:id target)])
     :report (mapv (fn [{:keys [index]}] (assoc (:report (get replacements index)) :output-index index))
                   writes)}))

(defn- predict [model patch budget-context target cue effect]
  (let [isolated (-> model
                     (assoc :instances {} :assignments [])
                     (assoc-in [:registry :effects (:id effect)] effect)
                     (assoc-in [:registry :versions [:effects (:id effect) (:version effect)]] effect)
                     (assoc-in [:registry :cues (:id cue)] cue))
        frame (prediction/frame isolated patch [(select-keys cue [:id :effect-id])] (:time-ms model 0.0)
                                (:standby-block budget-context))]
    (if (::prediction/failed? frame)
      {:reason :prediction-failed}
      (let [frame (if budget-context (budget/apply-frame budget-context frame) frame)
            row (get-in frame [:values (:id target)])
            look (select-keys row [:color :emitted-color :intensity :aim :aim-reachable? :zoom :channels])
            angle (if (measured-range target) (:beam-angle (optics/fixture-beam target row))
                      (:beam-angle target))]
        {:predicted-look (cond-> look (some? angle) (assoc :beam-angle-deg angle))}))))

(defn- zoom-mismatch [proposal look]
  (let [{:keys [dropped? target-deg]} (peek (:report proposal))
        predicted-deg (:beam-angle-deg look)]
    (when (and (not dropped?)
               (or (not (contains? look :zoom)) (not (number? predicted-deg))
                   (> (abs (- predicted-deg target-deg)) 1.0e-9)))
      {:reason :zoom-prediction-mismatch :target-deg target-deg :predicted-deg predicted-deg})))

(defn- audition [model patch budget-context target cue {:keys [effect] :as proposal}]
  (let [errors (compiler/definition-errors :effects effect {:publication? true})]
    (if (seq errors)
      {:reason :invalid-candidate :errors errors}
      (try
        (let [{:keys [reason predicted-look] :as result} (predict model patch budget-context target cue effect)]
          (if reason result
              (or (zoom-mismatch proposal predicted-look) (merge proposal result {:cue cue}))))
        (catch clojure.lang.ExceptionInfo error
          (if-let [ack (:ack (ex-data error))]
            {:reason :launch-rejected :ack ack}
            {:reason :prediction-failed :message (ex-message error)}))))))

(defn- output-bound? [effect]
  (let [bindings (:blocks effect)]
    (and (map? bindings)
         (some #(and (vector? %) (= :outputs (first %))) (keys bindings)))))

(defn- layer-uses-zoom? [effect]
  (some #(and (map? %) (= :zoom (:attribute %)))
        (tree-seq coll? seq (get-in effect [:layer :transforms]))))

(defn zoom-candidates
  "Audition static normalized zoom writes on one already matched target head.
  Supply the target model (e.g. (:model (show/export-show runtime))) and
  {:source-head source-fixture :target-id head-id :effect definition :cue cue}.
  Effect targets must already use target IDs. Effects with direct output
  block bindings, reactive inputs or layer transforms that read or write zoom
  are outside this slice. Each returned effect and cue is
  scoped to that head for standalone audition, retaining the supplied IDs and
  revisions. Only admitted candidates with a hypothetical look are offered.
  Lookup, publication and physical output remain the caller's responsibility."
  [model {:keys [source-head target-id effect cue]}]
  (let [patch (render/compile-patch (get-in model [:rig :fixtures]))
        target (get-in patch [:by-id target-id])
        base {:schema (:schema table) :attribute :zoom :target-id target-id
              :candidates [] :default nil}
        fail (fn [reason & [data]] (merge base {:reason reason} data))
        source-range (measured-range source-head)
        cue-errors (compiler/definition-errors :cues cue {:publication? true})]
    (cond
      (nil? target) (fail :unknown-target)
      (nil? source-range) (fail :source-zoom-range-unavailable)
      (seq cue-errors) (fail :invalid-cue {:errors cue-errors})
      (or (not= (:id effect) (:effect-id cue))
          (and (:effect-version cue) (not= (:version effect) (:effect-version cue))))
      (fail :cue-effect-mismatch)
      (not (addressed? target-id effect)) (fail :target-outside-effect)
      ;; A binding can replace the authored zoom or address another row after a drop.
      (output-bound? effect) (fail :output-block-bindings)
      (:reactive effect) (fail :reactive-effect)
      (layer-uses-zoom? effect) (fail :layer-uses-zoom)
      :else
      (try
        (let [writes (fixed-writes effect target-id)
              target-zoom? (capability/capable? target :zoom)]
          (cond
            (empty? writes) (fail :no-zoom-write)
            (some #(nil? (:level %)) writes) (fail :unsupported-zoom-write)
            (and target-zoom? (not (measured-range target))) (fail :target-zoom-range-unavailable)
            :else
            (let [writes (mapv #(assoc % :requested-deg (:beam-angle (optics/fixture-beam source-head {:zoom (:level %)}))) writes)
                  cue (assoc cue :selector {:fixture-ids [target-id]})
                  budget-context (budget/planning-context model patch)
                  candidates (into []
                                   (comp (filter #(case %
                                                    :preserve-degrees target-zoom?
                                                    :fixed-beam (not target-zoom?)))
                                         (map (fn [id]
                                                (assoc (audition model patch budget-context target cue
                                                                 (rewrite id effect target writes)) :id id))))
                                   (get-in table [:rows :zoom]))
                  offered (filterv (complement :reason) candidates)]
              (assoc base :candidates offered :default (:id (first offered))
                     :rejected (filterv :reason candidates)))))
        (catch clojure.lang.ExceptionInfo error
          (fail :invalid-effect {:errors (:errors (ex-data error)) :message (ex-message error)}))))))
