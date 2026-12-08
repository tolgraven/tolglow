(ns tolglow.cue-variables-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.cue-variables :as cue-variables]
            [tolglow.registry :as registry]))

(defn- model [instances written]
  {:registry {:cues {:flip {:variables {[:mirror :a :x] -1.0 :tint [1 0 0]}}
                     :other {:variables {:tint [0 0 1]}}
                     :plain {}}}
   :instances (into {} (map (juxt :id identity)) instances)
   :extensions {::cue-variables/written-at written}})

(deftest running-cues-cover-variables-written-before-they-launched
  (let [base {:mirror {:a {:x 1.0 :y 1.0}} :tint [0 1 0]}
        flip {:id "1" :cue-id :flip :phase :running :order 1 :started-at-ms 100}]
    (is (= {:mirror {:a {:x -1.0 :y 1.0}} :tint [1 0 0]}
           (cue-variables/resolve-variables (model [flip] {}) base)))
    (testing "a variable set after the cue launched keeps its value"
      (is (= {:mirror {:a {:x -1.0 :y 1.0}} :tint [0 1 0]}
             (cue-variables/resolve-variables (model [flip] {:tint 2}) base)))
      (is (= [1 0 0] (:tint (cue-variables/resolve-variables (model [flip] {:tint 1}) base)))
          "a write in the same cycle, before the launch, is covered"))
    (testing "a path through a stored non-map value is skipped, not thrown"
      (is (= {:mirror 5 :tint [1 0 0]}
             (cue-variables/resolve-variables (model [flip] {}) (assoc base :mirror 5)))))
    (testing "later launches win"
      (is (= [0 0 1] (:tint (cue-variables/resolve-variables
                             (model [flip {:id "2" :cue-id :other :phase :running :order 2 :started-at-ms 120}] {}) base)))))
    (testing "releasing, waiting and plain instances set nothing"
      (doseq [i [(assoc flip :phase :releasing) (assoc flip :afterglow.control.model/waiting true)
                 {:id "3" :cue-id :plain :phase :running :order 3}]]
        (is (identical? base (cue-variables/resolve-variables (model [i] {}) base)))))))

(deftest cue-variables-validate
  (let [paths #(set (map :path (registry/validate-definition :cues {:id :c :version 1 :effect-id :e :variables %})))]
    (is (empty? (paths {:tint [1 0 0] [:mirror :a :x] -1.0})))
    (is (contains? (paths [:tint 1]) [:variables]))
    (is (contains? (paths {"tint" 1}) [:variables "tint"]))
    (is (contains? (paths {[:a "b"] 1}) [:variables [:a "b"]]))
    (is (contains? (paths {:tint nil}) [:variables :tint]))
    (is (contains? (paths {:audio/energy 1.0}) [:variables :audio/energy]) "runtime-owned")
    (is (contains? (paths {[:spatial :members] 1}) [:variables [:spatial :members]]))))

(deftest a-variable-set-records-the-launch-order
  (let [m {:control {:next-order 7}}]
    (is (= 7 (get-in (cue-variables/written m :tint) [:extensions ::cue-variables/written-at :tint])))))
