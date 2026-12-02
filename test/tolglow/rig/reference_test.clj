(ns tolglow.rig.reference-test
  "Reference rigs and rig.sig (#858): every reference rig is an ordinary valid
  rig with declared roles that runs through the show owner, and the descriptor
  puts rigs a person would call similar nearer each other."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.fixtures :as fixtures]
            [tolglow.fixtures.patch :as patch]
            [tolglow.rig :as rig]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]
            [tolglow.show :as show]
            [tolglow.showcase.rig :as showcase-rig]
            [tolglow.venues.gig-2023 :as gig]))

(deftest every-reference-rig-is-a-valid-rig-with-declared-roles
  (doseq [id reference/classes
          :let [r (reference/rig id)]]
    (is (= r (rig/validate-rig r)) (name id))
    (is (= {:unknown-ids [] :unassigned []} (roles/report r)) (name id))
    (is (= id (get-in reference/rigs [id :class])))
    (is (every? (set (keys reference/fixture-types)) (keep :fixture-type-id (:fixtures r)))
        "built from fixture types the showcase rig already publishes"))
  (testing "every reference rig shares front and back washes; capabilities add roles"
    (is (= [[:back.wash :front.wash]
            [:back.pixel :back.wash :front.wash]
            [:back.beam :back.wash :front.wash]
            [:back.beam :back.blinder :back.pixel :back.wash :front.wash]]
           (mapv #(vec (sort (keys (roles/groups (reference/rig %))))) reference/classes)))))

(deftest a-reference-model-runs-through-the-show-owner
  (doseq [id reference/classes]
    (let [captured (atom nil)
          rt (show/create-runtime {:model (reference/model id)
                                   :sink {:send! (fn [universes _] (reset! captured universes))}
                                   :workspace-options nil})]
      (try
        (show/tick! rt 0.0)
        (show/tick! rt 25.0)
        (is (nil? (:error (:status @(:state rt)))) (name id))
        (is (= (keyword (str "reference-" (name id))) (get-in @(:state rt) [:model :show-id])))
        (finally (show/stop! rt))))))

(def named-rigs
  (delay (merge {:gig (gig/rig) :showcase (showcase-rig/rig)}
                (into {} (map (juxt identity reference/rig)) reference/classes))))

(deftest rig-sig-is-a-fixed-length-versioned-descriptor-in-unit-range
  (doseq [[id r] @named-rigs
          :let [{:keys [v x]} (reference/signature r)]]
    (is (= 1 v))
    (is (= (count reference/signature-fields) (count x) (count reference/signature-weights)) (name id))
    (is (every? #(<= 0.0 % 1.0) x) (name id)))
  (is (= (reference/signature (gig/rig)) (reference/signature (gig/rig))) "deterministic")
  (is (thrown? clojure.lang.ExceptionInfo (reference/distance {:v 1 :x [0]} {:v 2 :x [0]}))))

(deftest generic-multi-head-fixtures-follow-capabilities
  (let [templates {:mover {:beam-angle 18 :calibration {:pan [127 85] :tilt [127 85]}
                           :heads [{:channels {:pan 1 :tilt 2 :red 3}}
                                   {:x 0.3 :channels {:pan 4 :tilt 5 :red 6}}]}
                   :static {:heads [{:channels {:red 1 :green 2 :blue 3}}
                                    {:x 0.3 :channels {:red 4 :green 5 :blue 6}}]}
                   :atmosphere {:channels {:cold-white 1} :heads [{:channels {:fog 2}}]}}]
    (doseq [[kind role field] [[:mover :overhead.beam :mover-share]
                              [:static :overhead.wash :static-share]
                              [:atmosphere :overhead.atmosphere :atmosphere-share]]]
      (testing (name kind)
        (let [patch (patch/expand templates {:sample {:universe 1 :list [[kind 0 1.2 0]]}})
              rig {:fixtures patch}
              [unit :as units] (roles/units patch)
              signature (zipmap reference/signature-fields (:x (reference/signature rig)))]
          (is (some :fixture-id patch) "the parent link comes from actual patch expansion")
          (is (= 1 (count units)))
          (is (= kind (roles/kind unit)))
          (is (= {role [:sample-1]} (:assignment (roles/propose rig))))
          (is (= [1.0 0.0 0.0] (mapv signature [field :pixels :pixel-share]))))))))

(deftest pixel-layouts-and-legacy-strips-preserve-pixel-heads
  (let [patch-fixture (fn [definition]
                        (patch/expand {:fixture definition} {:sample {:universe 1 :list [[:fixture 0 1.2 0]]}}))
        strip (patch-fixture (fixtures/pixel-strip 2 :channels {:dimmer 1}))
        declarative (patch-fixture (fixtures/create {:channels {:dimmer 1}
                                                     :strip {:color-layout :rgbw :pixels 2 :density 1}}))
        saved (mapv #(update (dissoc % :pixel?) :groups conj "strip") strip)
        indexed (mapv (fn [i fixture] (cond-> (dissoc fixture :pixel?)
                                       (:fixture-id fixture) (assoc :pixel-index (dec i))))
                      (range) strip)
        pixel-scale (fn [n] (/ (Math/log (+ 1.0 n)) (Math/log 4097.0)))]
    (is (= 2 (count (filter :pixel? strip))))
    (is (= 2 (count (filter :pixel? declarative))))
    (doseq [patch [strip declarative saved indexed]]
      (let [rig {:fixtures patch}
            signature (zipmap reference/signature-fields (:x (reference/signature rig)))]
        (is (= {:overhead.pixel [:sample-1]} (:assignment (roles/propose rig))))
        (is (= [(pixel-scale 2) 1.0] (mapv signature [:pixels :pixel-share]))
            "only the two pixel heads count, excluding the fixture-level dimmer")))
    (let [signature (zipmap reference/signature-fields (:x (reference/signature (reference/rig :pars-strip))))]
      (is (= (pixel-scale 48) (:pixels signature))))))

(deftest similar-rigs-are-nearer-than-dissimilar-ones
  (let [d (reference/distance-table @named-rigs)
        nearer (fn [a b c] (< (d [a b]) (d [a c])))]
    (testing "classes"
      (is (= :movers-pars (:class (reference/classify (gig/rig)))))
      (is (= :movers-pars-pixels (:class (reference/classify (showcase-rig/rig)))))
      (doseq [id reference/classes]
        (is (= id (:class (reference/classify (reference/rig id)))))))
    (testing "orderings a person would agree with"
      (is (nearer :gig :movers-pars :pars) "the gig rig has movers and pars and no pixels")
      (is (nearer :gig :movers-pars :movers-pars-pixels))
      (is (nearer :showcase :movers-pars-pixels :pars) "the showcase rig has movers, pars and pixels")
      (is (nearer :showcase :movers-pars-pixels :movers-pars))
      (is (nearer :pars :movers-pars :movers-pars-pixels) "adding movers is a smaller step than adding movers and pixels")
      (is (nearer :pars :pars-strip :showcase))
      (is (nearer :movers-pars-pixels :pars-strip :pars) "pixels are shared"))
    (testing "the table is symmetric with a zero diagonal"
      (doseq [[[a b] v] d]
        (is (== v (d [b a])))
        (when (= a b) (is (zero? v)))))))
