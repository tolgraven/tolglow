(ns tolglow.rig.cue-intent-test
  (:require [afterglow.render.frame :as render]
            [afterglow.runtime.replay :as replay]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.automation.red-show :as red-show]
            [tolglow.registry :as registry]
            [tolglow.rig.cue-intent :as intent]
            [tolglow.rig.roles :as roles]
            [tolglow.showcase :as showcase]))

(defn- shift-address [{:keys [address universe] :as fixture}]
  (assoc fixture :address (inc (mod address 512)) :universe (+ universe (quot address 512))))

(defn- repatch [model]
  (update model :rig (fn [rig]
                       (cond-> (update rig :fixtures #(mapv shift-address %))
                         (:pixel-layouts rig) (update :pixel-layouts #(mapv shift-address %))))))

(defn- cue-rows [record]
  (into {} (map (juxt :cue-id identity)) (:cues record)))

(deftest shipped-shows-export-only-cue-intent
  (doseq [[model page-id] [[(showcase/model) :showcase] [(red-show/model) red-show/page-id]]]
    (testing (name page-id)
      (let [record (intent/analyze model)
            fixtures (get-in model [:rig :fixtures])
            repatched (repatch model)
            repatched-fixtures (get-in repatched [:rig :fixtures])
            encoded (pr-str record)
            tokens (set (tree-seq coll? seq (edn/read-string encoded)))
            fixture-identifiers (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?)) fixtures)
            fixture-positions (set (keep :position fixtures))]
        (is (= :proposed (:role-source record)))
        (is (= (set (vals (get-in model [:pages page-id :cells]))) (set (keys (cue-rows record)))))
        (is (= (:digest record) (replay/digest (dissoc record :digest))))
        (is (= record (intent/analyze model)))
        (is (not= fixtures repatched-fixtures))
        (is (= (mapv :id fixtures) (:target-order (render/compile-patch repatched-fixtures))))
        (is (= record (intent/analyze repatched)))
        (is (= record (edn/read-string encoded)))
        (is (not-any? tokens fixture-identifiers))
        (is (not-any? tokens fixture-positions))
        (is (not-any? tokens [:fixture-id :pixel-layout-id :address :universe :channels :position]))))))

(deftest authored-targets-and-write-programs
  (let [model (red-show/model)
        record (intent/analyze model)
        rows (cue-rows record)
        changed (update model :registry registry/publish :effects
                        (-> (get-in model [:registry :effects :accent])
                            (assoc :version 2)
                            (assoc-in [:outputs :dimmer] 0.5)))
        changed-record (intent/analyze changed)
        changed-rows (cue-rows changed-record)
        pinned (assoc-in changed [:registry :cues :accent :effect-version] 1)]
    (is (= {:front.wash :whole} (get-in rows [:wash-color :roles])))
    (is (= {:front.wash :partial} (get-in rows [:accent :roles])))
    (is (= #{:color :dimmer :strobe} (get-in rows [:strobe-hit :attributes])))
    (is (= #{:pan :tilt} (get-in rows [:sweep :attributes])))
    (is (= (dissoc (:accent rows) :write-digest) (dissoc (:accent changed-rows) :write-digest)))
    (is (not= (get-in rows [:accent :write-digest]) (get-in changed-rows [:accent :write-digest])))
    (is (not= (:digest record) (:digest changed-record)))
    (is (= (dissoc rows :accent) (dissoc changed-rows :accent)))
    (is (= record (intent/analyze pinned)))))

(deftest selector-narrows-authored-outputs-with-declared-roles
  (let [model (-> (red-show/model)
                  (update :rig roles/assign {:front.wash.1 [:wash-1 :wash-2]
                                              :front.wash.2 [:wash-3 :wash-4]})
                  (update :registry registry/publish :effects
                          {:id :split :version 1 :targets [:wash-1 :wash-3 :wash-5]
                           :outputs [{:attribute :dimmer :value 0.8 :targets [:wash-1 :wash-2]}
                                     {:attribute :color :value [1 0 0] :targets [:wash-3 :wash-5]}]})
                  (update :registry registry/publish :cues
                          {:id :split :effect-id :split :selector {:group-id :front.wash}}))
        record (intent/analyze model)
        rows (cue-rows record)
        moved (assoc-in model [:registry :cues :split :selector] {:fixture-ids ["wash-3"]})
        patch-group (assoc-in model [:registry :cues :split :selector] {:group-id :wash})
        swapped (-> model
                    (assoc-in [:registry :effects :split :outputs 0 :targets] [:wash-3])
                    (assoc-in [:registry :effects :split :outputs 1 :targets] [:wash-1]))
        unresolved (assoc-in model [:registry :cues :split :selector] {:group-id :unknown})]
    (is (= :declared (:role-source record)))
    (is (= {:front.wash.1 :partial :front.wash.2 :partial} (get-in rows [:split :roles])))
    (is (= {:front.wash.2 :partial} (get-in (cue-rows (intent/analyze moved)) [:split :roles])))
    (is (true? (get-in (cue-rows (intent/analyze patch-group)) [:split :unmapped?])))
    (is (= (:roles (:split rows)) (get-in (cue-rows (intent/analyze swapped)) [:split :roles])))
    (is (not= (:digest record) (:digest (intent/analyze swapped))))
    (is (true? (get-in rows [:wash-color :unmapped?])))
    (is (= :unresolved-selector (get-in (cue-rows (intent/analyze unresolved)) [:split :selection])))
    (is (= {} (get-in (cue-rows (intent/analyze unresolved)) [:split :roles])))))

(deftest showcase-spatial-and-modulation-cues
  (let [rows (cue-rows (intent/analyze (showcase/model)))]
    (is (= #{:aim} (get-in rows [:gather-path :attributes])))
    (is (= #{:color} (get-in rows [:rolling-volume :attributes])))
    (is (= :dynamic (get-in rows [:rolling-volume :selection])))
    (is (= {} (get-in rows [:rolling-volume :roles])))
    (is (= :no-fixture-writes (get-in rows [:colour-drift :selection])))
    (is (= #{} (get-in rows [:colour-drift :attributes])))))
