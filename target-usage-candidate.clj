(def ^:private model-usage-path (into [:model] usage-path))

(def ^:private increment-use (fnil inc 0))

(defn remember [result command]
  (if (and (#{:cue/launch :effect/launch} (:op command))
           (seq (:events result)) (= :accepted (get-in result [:ack :status]))
           (not (#{:spatial :auto :autopilot} (get-in command [:source :adapter]))))
    (let [{:keys [selector targets]} (:launch command)
          {:keys [group-id volume-id]} selector]
      (update-in result model-usage-path
                 (fn [uses]
                   (let [uses (or uses {})
                         with-targets (cond
                                        group-id (update uses :group update group-id increment-use)
                                        volume-id (update uses :volume update volume-id increment-use)
                                        (seq targets) (assoc uses :fixture (reduce #(update %1 %2 increment-use)
                                                                                   (:fixture uses) targets))
                                        :else uses)]
                     (if-let [cue-id (:cue-id command)]
                       (update with-targets :cue update cue-id increment-use)
                       (update with-targets :effect update (:effect-id command) increment-use))))))
    result))
