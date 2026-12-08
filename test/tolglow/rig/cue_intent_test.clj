(ns tolglow.rig.cue-intent-test
  (:require [afterglow.render.frame :as render]
            [afterglow.runtime.replay :as replay]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.automation.red-show :as red-show]
            [tolglow.effects.prefabs :as prefabs]
            [tolglow.persistence :as persistence]
            [tolglow.registry :as registry]
            [tolglow.rig.cue-intent :as intent]
            [tolglow.rig.geometry :as geometry]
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

(deftest fixture-video-writes-fingerprint-the-pinned-shader
  (let [shader {:glsl "void main() { fragColor = vec4(u_level, 0.0, 0.0, 1.0); }"
                :size [32 1] :fps 30 :uniforms {:u_level {:type :float :value 0.4}}}
        effect {:id :shader-fixture :version 1 :targets [:wash-1]
                :shader shader :outputs {:color {:op :video :mapping :strip}}}
        model (-> (red-show/model)
                  (update :registry registry/publish :effects effect)
                  (update :registry registry/publish :cues {:id :shader-fixture :effect-id :shader-fixture})
                  (update :registry registry/publish :effects {:id :shader-direct :version 1 :shader shader})
                  (update :registry registry/publish :cues {:id :shader-direct :effect-id :shader-direct}))
        record (intent/analyze model)
        changed (fn [path value]
                  (update model :registry registry/publish :effects
                          (-> effect (assoc :version 2) (assoc-in path value))))
        new-source (changed [:shader :glsl] "void main() { fragColor = vec4(0.0, u_level, 0.0, 1.0); }")
        new-uniform (changed [:shader :uniforms :u_level :value] 0.9)
        directed (get (cue-rows record) :shader-direct)]
    (is (= #{:color} (get-in (cue-rows record) [:shader-fixture :attributes])))
    (is (= :no-fixture-writes (:selection directed)))
    (is (nil? (:write-digest directed)))
    (is (not= (:digest record) (:digest (intent/analyze new-source))))
    (is (not= (:digest record) (:digest (intent/analyze new-uniform))))
    (is (= record (intent/analyze (assoc-in new-source [:registry :cues :shader-fixture :effect-version] 1))))
    (is (= record (intent/analyze (repatch model))))))

(deftest materials-and-reactive-bindings-change-the-write-digest
  (let [effect {:id :material-lamp :version 1 :targets [:wash-1] :outputs {:dimmer 1.0}
                :blocks {[:outputs :dimmer] {:stages [{:block :tour/copper}]}}}
        model (-> (red-show/model)
                  (assoc-in [:settings :prefabs :definitions :tour/copper]
                            {:name "Copper screen" :mode :multiply :inputs {:factor 0.8} :glsl "factor"})
                  (update :registry registry/publish :effects effect)
                  (update :registry registry/publish :cues {:id :material-lamp :effect-id :material-lamp})
                  (update :registry registry/publish :effects
                          {:id :reactive-lamp :version 1 :targets [:wash-1]
                           :reactive {:inputs {:level [:source :input-a]}}
                           :outputs {:dimmer {:op :reactive :key :level}}})
                  (update :registry registry/publish :cues {:id :reactive-lamp :effect-id :reactive-lamp}))
        record (intent/analyze model)
        captured (prefabs/startup model)
        material-path [:settings :prefabs :definitions :tour/copper :inputs :factor]
        rebound (assoc-in model [:registry :effects :reactive-lamp :reactive :inputs :level] [:source :input-b])]
    (is (= record (intent/analyze captured)))
    (is (not= (:digest record) (:digest (intent/analyze (assoc-in model material-path 0.2)))))
    (is (= record (intent/analyze (assoc-in captured material-path 0.2))))
    (is (not= (:digest record) (:digest (intent/analyze rebound))))))


(defn- with-span
  "Red show plus a cue over the front washes whose metre parameters exercise
  each frame rule: one length across the washes, one short length, a point on
  the floor and a point in the air."
  [intent]
  (let [model (red-show/model)
        washes [:wash-1 :wash-3 :wash-5 :wash-7]
        positions (keep #(geometry/fixture-position (some (fn [f] (when (= % (:id f)) f)) (get-in model [:rig :fixtures]))) washes)
        [lo hi] (geometry/bounds positions)
        extent (apply max (map - hi lo))
        point {:type :vector :size 3 :bounds [-6.0 6.0] :semantic/type :position :unit :m}]
    [extent
     (update model :registry
             (fn [r] (-> r
                         (registry/publish :effects {:id :span :version 1 :targets washes
                                                     :params {:wavelength {:type :number :default (* 1.05 extent) :bounds [0.0 40.0] :unit :m}
                                                              :radius {:type :number :default 0.5 :bounds [0.0 40.0] :unit :m}
                                                              :floor-spot (assoc point :default [0.0 0.0 1.0])
                                                              :air-spot (assoc point :default [0.0 2.0 1.0])
                                                              :level {:type :number :default 1.0 :bounds [0.0 1.0]}}
                                                     :outputs {:dimmer 1.0}})
                         (registry/publish :cues (cond-> {:id :span :effect-id :span :version 1}
                                                   intent (assoc :intent intent))))))]))

(deftest spatial-parameters-get-a-frame-by-rule-or-declaration
  (let [[_ model] (with-span nil)
        row (get (cue-rows (intent/analyze model)) :span)]
    (testing "derived by the IR2 rule"
      (is (= {:wavelength {:frame :group :reason :group-extent}
              :radius {:frame :rig :reason :default}
              :floor-spot {:frame :surface :reason :on-surface :surface :floor}
              :air-spot {:frame :room :reason :in-room}}
             (:frames row))
          "a unitless :level has no frame")
      (let [roomless (get (cue-rows (intent/analyze (update-in model [:rig] dissoc :room))) :span)]
        (is (= {:frame :rig :reason :no-room} (get-in roomless [:frames :air-spot])))
        (is (= {:frame :rig :reason :no-room} (get-in roomless [:frames :floor-spot]))
            "no made-up floor without a room"))
      (testing "a rig's own surface, even with an unnormalised normal, reads without its venue name"
        (let [riser {:id :riser-left :point [0.0 2.0 1.0] :normal [0.0 2.0 0.0] :u-axis [1.0 0.0 0.0] :size [2.0 2.0]}]
          (is (= {:frame :surface :reason :on-surface :surface :own-surface}
                 (get-in (cue-rows (intent/analyze (assoc-in model [:rig :surfaces] [riser]))) [:span :frames :air-spot]))))))
    (testing "a scalar that may go negative is a coordinate, never group-relative"
      (let [[extent model] (with-span nil)
            model (assoc-in model [:registry :effects :span :params :wavelength :bounds] [-40.0 40.0])]
        (is (pos? extent))
        (is (= :rig (get-in (cue-rows (intent/analyze model)) [:span :frames :wavelength :frame])))))
    (testing "the group extent follows the heads' principal axis, not the box axes"
      (is (< (Math/abs (- (* 4.0 (Math/sqrt 2.0)) (#'intent/group-extent [[0 0 0] [1 0 1] [2 0 2] [4 0 4]]))) 1e-9)))
    (testing "a declaration naming no metre parameter shows"
      (let [[_ m] (with-span {:frames {:radius :group :level :rig :typo :room}})]
        (is (= #{:level :typo} (get-in (cue-rows (intent/analyze m)) [:span :unmatched-frames])))))
    (testing "declared on the cue: the frame wins, the rule's answer stays beside it"
      (let [[_ declared] (with-span {:frames {:radius :group} :pin :keep-exactly :note "Ring around the riser"})
            record (intent/analyze declared)
            row (get (cue-rows record) :span)]
        (is (= {:frame :group :reason :declared :derived :rig} (get-in row [:frames :radius])))
        (is (= :keep-exactly (:pin row)))
        (is (= "Ring around the riser" (:note row)))
        (is (not= (:digest (intent/analyze model)) (:digest record)))
        (is (= record (intent/analyze (repatch declared))) "repatching leaves the record alone")
        (testing "and it survives a save and load of the show"
          (let [loaded (:model (persistence/read-string (persistence/write-string declared)))]
            (is (= {:frames {:radius :group} :pin :keep-exactly :note "Ring around the riser"}
                   (get-in loaded [:registry :cues :span :intent])))
            (is (= record (intent/analyze loaded)))))))))

(deftest declared-intent-is-validated
  (let [cue {:id :c :effect-id :accent}
        errors #(registry/validate-definition :cues (assoc cue :intent %))]
    (is (empty? (errors {:frames {:radius :group} :pin :may-drop :note "ok"})))
    (doseq [bad [:keep {:frames {:radius :stage}} {:frames {"radius" :rig}} {:pin :always}
                 {:note (apply str (repeat 501 "x"))} {:frames {} :colour :red}]]
      (is (seq (errors bad)) (pr-str bad)))))
