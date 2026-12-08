(ns tolglow.output-opacity-test
  "Per-head output :opacity (#1520): a cue mixes over, or leaves heads to,
  the cues beneath it."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.batch :as batch]
            [tolglow.effects :as fx]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.registry :as registry]
            [tolglow.show :as show]))

(def ^:private head (first rig/all-fixtures))

(defn- model
  ([opacity] (model opacity {}))
  ([opacity over-options]
  (-> (legacy/model)
      (update :registry registry/publish :effects
              (fx/effect :test-wash {:targets rig/all-fixtures} (fx/color [1.0 0.0 0.0]) (fx/intensity 1.0)))
      (update :registry registry/publish :cues {:id :test-wash :version 1 :effect-id :test-wash :params {} :priority 0})
      (update :registry registry/publish :effects
              (fx/effect :test-over (merge {:targets rig/all-fixtures :params {:o [1.0 0.0 1.0]}} over-options)
                         (if opacity (fx/color [0.0 0.0 1.0] {:opacity opacity}) (fx/color [0.0 0.0 1.0]))))
      (update :registry registry/publish :cues {:id :test-over :version 1 :effect-id :test-over :params {} :priority 10}))))

(defn- emitted-at [m params times]
  (let [runtime (show/create-runtime {:model m :workspace-options nil})
        source {:adapter :repl :session-id "output-opacity-test"}]
    (try
      (let [receipts [(show/submit! runtime {:op :cue/launch :cue-id :test-wash :source source})
                      (show/submit! runtime {:op :cue/launch :cue-id :test-over :source source :launch {:params params}})]]
        (show/tick! runtime 0)
        (let [colors (vec (for [t times] (do (show/tick! runtime t)
                                             (get-in (show/snapshot runtime) [:output :values head :emitted-color]))))]
          (doseq [r receipts] (is (= :accepted (:status (deref r 1000 :no-answer)))))
          colors))
      (finally (show/stop! runtime)))))

(defn- emitted [opacity params] (first (emitted-at (model opacity) params [100])))

(defn- close? [a b] (every? #(< (abs %) 1e-6) (map - a b)))

(deftest opacity-mixes-over-the-cues-beneath
  (let [wash (emitted 0.0 {})
        full (emitted 1.0 {})
        half (emitted (fx/param :o) {:o 0.5})]
    (is (not (close? wash full)) "the wash and the cue differ")
    (testing "opacity 0 leaves the head to the wash"
      (is (close? wash (emitted (fx/param :o) {:o 0.0}))))
    (testing "a fraction lies between the two"
      (is (every? true? (map #(<= (min %1 %2) %3 (max %1 %2)) wash full half)))
      (is (not (close? half wash)))
      (is (not (close? half full))))))

(defn- between? [a b x] (every? true? (map #(<= (- (min %1 %2) 1e-6) %3 (+ (max %1 %2) 1e-6)) a b x)))

(deftest a-mix-envelope-crossfades-over-the-cues-beneath
  (let [wash (emitted 0.0 {})
        full (emitted 1.0 {})
        envelope {:attack-ms 1000 :attributes [:color]}
        [start mid end] (emitted-at (model nil {:envelope (assoc envelope :fade :mix)}) {} [1 500 1500])
        [_ gain-mid gain-end] (emitted-at (model nil {:envelope envelope}) {} [1 500 1500])]
    (is (every? #(< (abs %) 0.01) (map - wash start)) "it starts at the wash")
    (is (between? wash full mid))
    (is (not (close? mid wash)))
    (is (not (close? mid full)))
    (is (close? full end) "and reaches the cue at the end of its attack")
    (testing ":gain is unchanged: it scales the cue's colour, the wash beneath drops out"
      (is (close? full gain-end))
      (is (not (close? mid gain-mid))))))

(deftest opacity-per-head-compiles-to-assignments
  (let [definition (fx/effect :e {:targets [:a :b] :params {:o [0.5 0.0 1.0]}} (fx/intensity 1.0 {:opacity (fx/param :o)}))
        step (compiler/compile-effect definition)
        rows (fn [o] (:assignments (step {:frame {:time-ms 0 :fixtures [{:id :a :position [0 0 0]} {:id :b :position [1 0 0]}]}
                                          :instance {:started-at-ms 0 :params {:o o}} :state {}})))]
    (is (= [0.5 0.5] (map :opacity (rows 0.5))))
    (is (empty? (rows 0.0)) "opacity 0 writes nothing")
    (is (every? #(not (contains? % :opacity)) (rows 1.0)) "full opacity is a plain write")
    (is (= [:opacity] (:fallback-reasons (meta (batch/compile-effect definition [{:id :a :position [0 0 0]}])))))
    (is (not (compiler/predictable-outputs? definition)))
    (testing ":premultiplied? values are divided back by their opacity"
      (let [pre (fx/effect :p {:targets [:a] :params {:o [0.5 0.0 1.0]}}
                           (fx/intensity (fx/multiply 0.25 (fx/param :o)) {:opacity (fx/param :o) :premultiplied? true}))
            [row] (:assignments ((compiler/compile-effect pre)
                                 {:frame {:time-ms 0 :fixtures [{:id :a :position [0 0 0]}]}
                                  :instance {:started-at-ms 0 :params {:o 0.5}} :state {}}))]
        (is (= [0.25 0.5] [(:value row) (:opacity row)]))))))

(deftest opacity-may-read-a-block-input-alone
  (let [definition (fx/effect :e {:targets [:a]}
                              (fx/intensity 1.0 {:opacity (fx/clamp (fx/phase-accumulator :o 1.0 {:phase-reference :launch}))}))
        step (compiler/compile-effect definition)]
    (is (fn? step) "an accumulator only in :opacity still gets a block plan")))

(deftest opacity-validation
  (let [aim (fx/effect :e {:targets [:a]} (fx/aim [0 0 1]))]
    (is (= [[:outputs 0 :opacity]]
           (map :path (registry/validate-definition :effects (assoc-in aim [:outputs 0 :opacity] 0.5))))))
  (is (thrown? clojure.lang.ExceptionInfo
               (fx/effect :e {:targets [:a]} (fx/intensity 1.0 {:opacity [1.0 1.0 1.0]}))))
  (is (thrown? clojure.lang.ExceptionInfo (fx/effect :e {:targets [:a]} (fx/intensity 1.0 {:premultiplied? true}))))
  (is (thrown? clojure.lang.ExceptionInfo
               (fx/effect :e {:targets [:a] :envelope {:attack-ms 10 :fade :blend}} (fx/intensity 1.0)))))
