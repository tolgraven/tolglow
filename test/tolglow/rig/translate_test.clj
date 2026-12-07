(ns tolglow.rig.translate-test
  "Deterministic cross-rig translation (#883). Shows built on the reference
  rigs and on scaled copies of them are translated and checked against the
  acceptance list: identity on the same rig, rig-box geometry, explicit
  targets that launch on the target, no source identifiers, stable digests."
  (:require [afterglow.render.frame :as render]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.persistence :as persistence]
            [tolglow.automation.prediction :as prediction]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]
            [tolglow.rig.translate :as translate]))

(defn- scale-rig
  "rig with every position and pixel layout point multiplied by k per axis."
  [rig [kx ky kz]]
  (let [scale (fn [[x y z]] [(* kx x) (* ky y) (* kz z)])]
    (cond-> (update rig :fixtures (fn [fs] (mapv #(cond-> % (:position %) (update :position scale)) fs)))
      (:pixel-layouts rig) (update :pixel-layouts (fn [ls] (mapv #(update % :points (partial mapv scale)) ls))))))

(def wave
  "A dimmer wave across the front pars: one cycle per :wavelength metres of x,
  centred on :centre."
  {:id :wave :version 1
   :params {:wavelength {:type :number :default 6.0 :bounds [0.5 20.0] :unit :m}
            :centre {:type :vector :size 3 :default [0.0 3.6 1.5] :bounds [-10.0 10.0]
                     :semantic/type :position :unit :m}
            :level {:type :number :default 0.8 :bounds [0.0 1.0]}}
   ;; The centre is a world point the effect carries for XR1; the wave reads x.
   :outputs {:dimmer {:op :multiply
                      :args [{:op :param :key :level}
                             {:op :add :args [0.5 {:op :multiply
                                                   :args [0.5 {:op :sin
                                                               :args [{:op :multiply
                                                                       :args [6.283185307179586
                                                                              {:op :divide
                                                                               :args [{:op :position :axis :x}
                                                                                      {:op :param :key :wavelength}]}]}]}]}]}]}}})

(defn- show-on
  "A reference show with the wave effect, a role cue, a cue on two named pars
  and a cue whose effect targets every other front par."
  [model]
  (-> model
      (update :registry registry/publish :effects wave)
      (update :registry registry/publish :effects
              {:id :odd-pars :version 1 :targets [:front-par-1 :front-par-3]
               :outputs {:dimmer 1.0 :color [1.0 0.0 0.0]}})
      (update :registry registry/publish :cues {:id :wave :effect-id :wave :selector (roles/selector :front.wash)})
      (update :registry registry/publish :cues {:id :pair :effect-id :wave
                                                :selector {:fixture-ids [:front-par-2 :front-par-3]}
                                                :params {:centre [1.0 3.6 1.5] :wavelength 4.0}})
      (update :registry registry/publish :cues {:id :odd :effect-id :odd-pars})))

(def source (delay (show-on (reference/model :pars-strip))))

(defn- tokens [x] (set (tree-seq coll? seq (edn/read-string (pr-str x)))))

(deftest same-rig-is-the-identity
  (let [{:keys [model record]} (translate/translate @source @source)]
    (is (:same-rig? record))
    (is (= (select-keys (:registry @source) [:effects :cues])
           (select-keys (:registry model) [:effects :cues])))
    (is (not= (:show-id @source) (:show-id model)))
    (is (= {} (:instances model)))
    (is (some #(= :XR16 (:rule %)) (:decisions record)))))

(deftest repatching-addresses-is-still-the-same-rig
  (let [repatched (update-in @source [:rig :fixtures]
                             (fn [fs] (mapv #(cond-> % (:address %) (update :address inc)) fs)))]
    (is (= (translate/fingerprint (:rig @source)) (translate/fingerprint (:rig repatched))))
    (is (:same-rig? (:record (translate/translate @source repatched))))))

(def doubled (delay (update (reference/model :pars-strip) :rig scale-rig [2.0 1.0 2.0])))

(deftest scaled-geometry-keeps-rig-box-coordinates
  (let [{:keys [model record]} (translate/translate @source @doubled)
        effect (get-in model [:registry :effects :wave])
        pair (get-in model [:registry :cues :pair])]
    (is (not (:same-rig? record)))
    (testing "a metre length scales by the extent ratio, a point keeps its rig-box place"
      (is (= 12.0 (get-in effect [:params :wavelength :default])))
      (is (= [0.0 3.6 3.0] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0)
                                 (get-in effect [:params :centre :default]))))
      (is (= 8.0 (get-in pair [:params :wavelength])))
      (is (= [2.0 3.6 3.0] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0) (get-in pair [:params :centre])))))
    (testing "bounds widen to hold the translated range"
      (is (<= 12.0 (second (get-in effect [:params :wavelength :bounds])))))
    (testing "one cycle across the source group is one cycle across the target group (per-head phase)"
      (let [phase (fn [m] (let [e (get-in m [:registry :effects :wave])
                                wl (get-in e [:params :wavelength :default])
                                cx (first (get-in e [:params :centre :default]))]
                            (mapv (fn [id] (let [x (first (:position (some #(when (= id (:id %)) %) (get-in m [:rig :fixtures]))))]
                                             (/ (Math/round (* 1e6 (/ (- x cx) wl))) 1e6)))
                                  (roles/members (:rig m) :front.wash))))]
        (is (= (phase @source) (phase model))))
      (testing "and the captured front-par bytes are the same on both rigs"
        (let [render (fn [m] (let [cue (get-in m [:registry :cues :wave])
                                   frame (prediction/frame m (render/compile-patch (get-in m [:rig :fixtures]))
                                                           [(assoc (select-keys cue [:id :effect-id]) :prediction-launch {:params {}})]
                                                           0.0)]
                               (update-vals (:universes frame) vec)))]
          (is (some #(not (zero? %)) (mapcat val (render @source))) "the wave lights something")
          (is (= (render @source) (render model))))))
    (testing "the translated show validates"
      (is (= {} (translate/definition-errors model)))
      (is (some? (persistence/validate-model model))))))

(deftest explicit-targets-follow-the-assignment
  (let [{:keys [model record]} (translate/translate @source :pars)
        odd (get-in model [:registry :effects :odd-pars])
        pair (get-in model [:registry :cues :pair])]
    (testing "same front role, same count: an identity-like assignment"
      (is (= [:front-par-1 :front-par-3] (:targets odd)))
      (is (= {:fixture-ids [:front-par-2 :front-par-3]} (:selector pair))))
    (testing "back.wash 4 -> 2 and the 48-pixel strip with no role on :pars: unfollowed heads are counted"
      (is (= (+ 48 2) (:unfollowed-source-heads record))))
    (testing "every translated target exists on the target rig"
      (let [ids (set (map :id (get-in model [:rig :fixtures])))]
        (is (every? ids (:targets odd)))
        (is (every? ids (get-in pair [:selector :fixture-ids])))))))

(deftest a-bigger-role-fills-from-the-nearest-source-head
  (let [source (show-on (reference/model :pars))
        target (update (reference/model :pars-strip) :rig
                       roles/assign {:front.wash [:front-par-1 :front-par-2 :front-par-3 :front-par-4]
                                     :back.wash [:back-par-1 :back-par-2 :back-par-3 :back-par-4]
                                     :back.pixel [:strip]})
        back (-> source
                 (update :registry registry/publish :effects {:id :back-one :version 1 :targets [:back-par-1]
                                                             :outputs {:dimmer 1.0}})
                 (update :registry registry/publish :cues {:id :back-one :effect-id :back-one}))
        {:keys [model]} (translate/translate back target)]
    (is (= [:back-par-1 :back-par-2] (get-in model [:registry :effects :back-one :targets])))))

(deftest translated-shows-launch-without-incapable-targets
  (let [{:keys [model]} (translate/translate @source @doubled)
        patch (render/compile-patch (get-in model [:rig :fixtures]))]
    (doseq [cue-id [:wave :pair :odd]]
      (testing (name cue-id)
        (let [cue (get-in model [:registry :cues cue-id])
              frame (prediction/frame model patch [(assoc (select-keys cue [:id :effect-id]) :prediction-launch {:params {}})]
                                      0.0 nil)]
          (is (not (::prediction/failed? frame)) (pr-str (select-keys frame [::prediction/failed? ::prediction/reason]))))))))

(deftest no-source-identifiers-or-positions-remain
  (let [{:keys [model record]} (translate/translate @source @doubled)
        source-ids (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?))
                         (get-in @source [:rig :fixtures]))
        target-ids (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?))
                         (get-in model [:rig :fixtures]))
        source-positions (set (keep :position (get-in @source [:rig :fixtures])))
        definitions (select-keys (:registry model) [:effects :cues :versions])]
    (testing "IDs are shared with the target rig here, so only positions are a leak"
      (is (= source-ids target-ids)))
    (is (not-any? (tokens definitions) source-positions))
    (is (not-any? (tokens record) source-ids))
    (is (not-any? (tokens record) source-positions))))

(deftest translating-twice-gives-the-same-digest
  (let [a (translate/translate @source @doubled)
        b (translate/translate @source @doubled)]
    (is (= (get-in a [:record :digest]) (get-in b [:record :digest])))
    (is (= (:model a) (:model b)))
    (is (not= (get-in a [:record :digest]) (get-in (translate/translate @source :pars) [:record :digest])))))
