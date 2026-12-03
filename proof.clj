(require '[afterglow.render.frame :as render]
         '[clojure.edn :as edn]
         '[clojure.string :as str]
         '[tolglow.automation.red-show :as red-show]
         '[tolglow.registry :as registry]
         '[tolglow.rig.cue-intent :as intent]
         '[tolglow.showcase :as showcase])

(defn shift-address [{:keys [address universe] :as fixture}]
  (assoc fixture :address (inc (mod address 512)) :universe (+ universe (quot address 512))))

(defn repatch [model]
  (update model :rig (fn [rig]
                       (cond-> (update rig :fixtures #(mapv shift-address %))
                         (:pixel-layouts rig) (update :pixel-layouts #(mapv shift-address %))))))

(defn private-fields-free? [model record]
  (let [tokens (set (tree-seq coll? seq (edn/read-string (pr-str record))))
        fixtures (get-in model [:rig :fixtures])
        private-values (concat [:fixture-id :pixel-layout-id :address :universe :channels :position]
                               (keep :position fixtures)
                               (keep identity (mapcat (juxt :id :fixture-id :pixel-layout-id) fixtures)))]
    (not-any? tokens private-values)))

(defn backticks [value] (str "`" value "`"))

(defn cue-table [{:keys [cues]}]
  (println "| Cue | Roles | Written attributes | Selection |")
  (println "| --- | --- | --- | --- |")
  (doseq [{:keys [cue-id roles attributes selection]} cues]
    (println (str "| " (backticks (name cue-id))
                  " | " (if (seq roles)
                          (str/join ", " (map (fn [[role coverage]]
                                                (str (backticks (name role))
                                                     (when (= :partial coverage) " (partial)"))) roles))
                          "—")
                  " | " (if (seq attributes) (str/join ", " (map (comp backticks name) attributes)) "—")
                  " | " (name selection) " |"))))

(doseq [[title model] [["Showcase" (showcase/model)] ["2023 gig red show" (red-show/model)]]]
  (let [record (intent/analyze model)
        changed (repatch model)
        repatched (intent/analyze changed)
        fresh (intent/analyze model)]
    (assert (seq (:target-order (render/compile-patch (get-in changed [:rig :fixtures])))))
    (assert (= record repatched fresh))
    (assert (private-fields-free? model record))
    (println (str "### " title " (" (count (:cues record)) " cues, " (name (:role-source record)) " roles)"))
    (println)
    (println (str "Original digest: " (backticks (:digest record))))
    (println)
    (println (str "Repeated analysis: " (backticks (:digest fresh))))
    (println)
    (println (str "Repatch (+1 channel): " (backticks (:digest repatched))))
    (println)
    (println "Serialized record contains zero source fixture IDs, positions or patch fields.")
    (println)
    (cue-table record)
    (println)))

(let [model (red-show/model)
      changed (update model :registry registry/publish :effects
                      (-> (get-in model [:registry :effects :accent])
                          (assoc :version 2)
                          (assoc-in [:outputs :dimmer] 0.5)))
      before (:digest (intent/analyze model))
      after (:digest (intent/analyze changed))]
  (assert (not= before after))
  (println "### Changed red accent output")
  (println)
  (println (str "Changing the `accent` cue from `dimmer 1.0` to `dimmer 0.5` changes the digest from "
                (backticks before) " to " (backticks after) ". The attribute list and fixture roles stay the same.")))
