(ns tolglow.operator-levels
  "Operator history targets for the show master and effect-group levels."
  (:require [afterglow.control.model :as control]
            [tolglow.effects.group-channels :as groups]))

(def ^:private unit-schema {:type :number :bounds [0 1]})

(defn target? [target]
  (or (= control/master-edit-target target) (some? (groups/level-edit-address target))))

(defn- group-cell [model target]
  (when-let [address (groups/level-edit-address target)]
    (when-let [channel (groups/level-channel model address)]
      {:schema unit-schema :value (:level channel)})))

(defn- master-cell [model target]
  (when (= control/master-edit-target target)
    {:schema unit-schema :value (:master model)}))

(def edit-targets
  {:show-master {:cell master-cell
                 :write (fn [model _ value] (control/set-master-level model value))}
   :effect-group-level {:cell group-cell
                        :write (fn [model target value]
                                 (groups/set-level model (groups/level-edit-address target) value))}})

(defn target-label [model target]
  (if (= control/master-edit-target target)
    "Lighting master"
    (when-let [[_ id :as address] (groups/level-edit-address target)]
      (or (not-empty (:name (groups/level-channel model address)))
          (str "Effect group " (if (keyword? id) (subs (str id) 1) id))))))

(defn unavailable-reason [model target]
  (when (and (groups/level-edit-address target) (nil? (group-cell model target)))
    "The edited effect group is no longer available."))

(defn settle-for-save
  "End ordinary mixer gestures on a save projection. Copy only the edit tree,
  so saving keeps the same model values, revision and command receipts."
  [model]
  (let [open (get-in model [:control :edit-history :open])
        gestures (sort-by (comp pr-str key) (filter (comp target? key) open))]
    (reduce (fn [model [target {:keys [actor control-id gesture-id last-sequence]}]]
              (let [probe (assoc-in model [:control :history] {})
                    command (merge (select-keys model [:show-id :epoch])
                                   {:op :gesture/end :edit-target target :source :save-projection
                                    :command-id gesture-id :gesture-id gesture-id :control-id control-id
                                    :last-sequence last-sequence})
                    result (control/apply-command probe command {:operator-id actor ::control/edit-targets edit-targets})]
                (if (= :accepted (get-in result [:ack :status]))
                  (assoc-in model [:control :edit-history] (get-in result [:model :control :edit-history]))
                  model)))
            model gestures)))
