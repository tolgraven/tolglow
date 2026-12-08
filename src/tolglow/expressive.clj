(ns tolglow.expressive
  "Pure preview of the shared device mapper. No MIDI discovery or activation."
  (:require [afterglow.control.devices.expressive :as mapping]
            [afterglow.control.codecs.mpe :as mpe]
            [tolglow.registry :as registry]))

(def device-axes
  {:push-3 #{:strike :pressure :glide :slide}
   :seaboard-m (set (keys mpe/axes))})

(defn- identifier [value]
  (cond (keyword? value) value
        (and (string? value) (<= 1 (count value) 128)) (keyword value)
        :else (throw (ex-info "Choose a device and cue ID" {}))))

(defn preview
  "Preview saved or draft :policy for a device/cue. A draft replaces this device's
  complete saved policy only for the preview. :instance-id uses that activation's
  captured schema; otherwise resolve the cue's pinned/current effect version.
  Generic :mpe requires explicit :axes. This does not verify physical hardware."
  ([model request] (preview model request nil))
  ([model {:keys [device-id cue-id device-kind policy axes instance-id] :as request} connected-profile]
  (let [device-id (identifier device-id) cue-id (identifier cue-id)
        device-kind (identifier (or (:id connected-profile) device-kind :push-3))
        available (if connected-profile (set (:axes connected-profile))
                      (if (= :mpe device-kind) (set (map identifier axes)) (device-axes device-kind)))
        _ (when-not (and (seq available) (every? #(contains? mpe/axes %) available))
            (throw (ex-info "Choose Push 3, Seaboard M, or generic MPE with explicit documented axes" {})))
        cue (get-in model [:registry :cues cue-id])
        instance (when instance-id (get-in model [:instances instance-id]))
        _ (when-not (and cue (or (nil? instance-id) (= cue-id (:cue-id instance))))
            (throw (ex-info "Cue or matching active instance not found" {})))
        effect (if instance (:definition instance) (registry/cue-effect (:registry model) cue))
        _ (when-not effect (throw (ex-info "Cue's effect version was not found" {})))
        model (if (contains? request :policy)
                (update-in model [:settings :expressive :devices]
                           #(assoc (dissoc % (subs (str device-id) 1)) device-id (mapping/normalize-policy policy))) model)
        effective (mapping/policy model device-id cue-id
                                  (mapping/profile-defaults (:defaults connected-profile) cue-id))
        schemas (:params effect {})
        plan (mapping/plan schemas available (:params effective)
                           (cond-> (dissoc effective :params)
                             (seq (:param-order effect)) (assoc :param-order (:param-order effect))))
        values (or (:params instance)
                   (merge (into {} (map (fn [[id schema]] [id (:default schema)]) schemas))
                          (:params cue) (:saved-params cue)))
        samples (mapv (fn [unit]
                        (let [axis-values (into {} (map (fn [[axis {:keys [range]}]]
                                                         [axis (+ (first range) (* unit (- (second range) (first range))))]))
                                                (select-keys mpe/axes available))]
                          {:position unit :axes axis-values :values (mapping/values plan axis-values values)}))
                      [0.0 0.25 0.5 0.75 1.0])]
    (merge plan {:device-id device-id :cue-id cue-id :device-kind device-kind :instance-id instance-id
                 :effect-id (:id effect) :effect-version (:version effect)
                 :policy effective :schemas schemas :axes (select-keys mpe/axes available)
                 :curves (vec (sort mapping/curves)) :samples samples
                 :profile-source (if connected-profile :connected :declared)
                 :hardware-verified? false :note-lifecycle :unchanged}))))

(defn velocity-target
  "[:settings :expressive] after making pad velocity (:strike) on device-id
  drive param of cue-id, and nothing else of that cue (#470): the cue's own
  policy maps param to :strike (an existing Strike binding keeps its range
  and curve) and turns Strike off for every other parameter that would still
  follow it. defaults are the device profile's (afterglow
  expressive/profile-defaults for this cue) and legacy? its
  :legacy-velocity?, as the launch path resolves them. Another parameter's
  other axes stay: of a component list only the Strike components are
  disabled. Refused for a parameter that is not a number or integer, and
  when this device's policy turns expression or Strike off."
  ([model device-id cue-id param] (velocity-target model device-id cue-id param nil false))
  ([model device-id cue-id param defaults legacy?]
   (let [cue (get-in model [:registry :cues cue-id])
         schemas (:params (registry/cue-effect (:registry model) cue))
         schema (get schemas param)
         _ (when-not (and cue (some? device-id) (#{:number :integer} (:type schema)))
             (throw (ex-info "Velocity can drive a number parameter of a registered cue" {:cue-id cue-id :param param})))
         config (get-in model [:settings :expressive] {})
         device-key (or (some #(when (= (keyword %) (keyword device-id)) %) (keys (:devices config))) (keyword device-id))
         device (get-in config [:devices device-key] {})
         cue-key (or (some #(when (= (keyword %) (keyword cue-id)) %) (keys (:cues device))) cue-id)
         effective (mapping/policy model device-key cue-id (or defaults {}))
         _ (when (or (false? (:enabled? effective)) (contains? (set (map keyword (:disabled-axes effective))) :strike))
             (throw (ex-info "This device's expressive policy turns velocity off for this cue" {:cue-id cue-id})))
         overrides (:params effective)
         strike? #(= :strike (keyword (:axis (if (keyword? %) {:axis %} %))))
         planned (->> (:mappings (mapping/plan schemas #{:strike} overrides (dissoc effective :params)))
                      (filter strike?) (map :param))
         legacy (when legacy?
                  (keep (fn [[id s]] (when (and (:velocity s) (#{:number :integer} (:type s))
                                                (not (contains? s :control/axis)) (not (contains? overrides id)))
                                       id))
                        schemas))
         off (fn [id] (let [binding (get overrides id)]
                        (if (vector? binding)
                          (mapv #(if (strike? %) (assoc (if (keyword? %) {:axis %} %) :enabled? false) %) binding)
                          nil)))
         current (get overrides param)
         chosen (if (and (map? current) (strike? current) (not (false? (:enabled? current)))) current :strike)
         cue-params (merge (get-in device [:cues cue-key :params])
                           (into {} (map (juxt identity off)) (remove #{param} (distinct (concat planned legacy))))
                           {param chosen})]
     (mapping/normalize-config (assoc-in config [:devices device-key :cues cue-key :params] cue-params)))))
