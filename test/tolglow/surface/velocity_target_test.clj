(ns tolglow.surface.velocity-target-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.expressive :as expressive]
            [tolglow.show :as show]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private layout
  (assoc-in @#'capture/push-3-layout [:buttons :note] {:channel 4 :controller 28}))

(defn- cue-params [runtime device-id]
  (get-in @(:state runtime) [:model :settings :expressive :devices (keyword device-id) :cues :c0 :params]))

(deftest velocity-drives-only-the-chosen-parameter
  (let [model (-> (#'capture/model [:level :velocity :size :offset])
                  (assoc-in [:registry :effects :rig :params :velocity] {:type :number :default 0.5 :bounds [0 1]})
                  (assoc-in [:registry :effects :rig :params :size] {:type :number :default 0.5 :bounds [0 1]}))
        settings (expressive/velocity-target model "push" :c0 :size)]
    (is (= {:size {:axis :strike} :velocity nil} (get-in settings [:devices :push :cues :c0 :params]))
        "The parameter velocity drove by name is turned off")
    (is (= {:velocity {:axis :strike} :size nil}
           (get-in (expressive/velocity-target (assoc-in model [:settings :expressive] settings) "push" :c0 :velocity)
                   [:devices :push :cues :c0 :params]))
        "Choosing again moves it")
    (is (thrown? clojure.lang.ExceptionInfo (expressive/velocity-target model "push" :c0 :nope)))
    (is (= {:size {:axis :strike} :level nil}
           (select-keys (get-in (expressive/velocity-target model "push" :c0 :size {:params {:level :strike}} false)
                                [:devices :push :cues :c0 :params]) [:size :level]))
        "A profile default that maps another parameter to Strike is turned off")
    (is (= [{:component 0 :axis :strike :enabled? false} {:component 1 :axis :pressure}]
           (get-in (expressive/velocity-target
                    (assoc-in model [:settings :expressive :devices :push :params :offset]
                              [{:component 0 :axis :strike} {:component 1 :axis :pressure}])
                    "push" :c0 :size)
                   [:devices :push :cues :c0 :params :offset]))
        "Only the Strike components of another parameter go off")
    (is (thrown? clojure.lang.ExceptionInfo
                 (expressive/velocity-target (assoc-in model [:settings :expressive :devices :push :disabled-axes] #{:strike})
                                             "push" :c0 :size))
        "A device policy without velocity is refused")))

(deftest the-velocity-button-is-push-3-only-and-needs-cue-gestures
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (is (thrown? clojure.lang.ExceptionInfo (#'capture/connect-2! h "p2" {:velocity-button 87})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :velocity-button :note})))
      (finally (show/stop! runtime)))))

(deftest holding-the-velocity-button-and-touching-an-encoder-picks-the-parameter
  (doseq [[device-family down up touch]
          [[:push-3 [0xb4 28 127] [0xb4 28 0] [0x90 1 127]]]]
    (testing (name device-family)
      (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
            id (str "velocity-" (name device-family))]
        (try
          (#'capture/submit! h {:op :cue/launch :cue-id :c0 :launch {:mode :persistent}})
          (case device-family
            :push-3 (#'capture/connect-3! h id {:layout layout :vector-encoders nil :cue-gestures? true
                                                 :velocity-button :note}))
          (testing "a touch without the button changes nothing"
            (input! id touch [0x80 1 0])
            (tick!)
            (is (nil? (cue-params runtime id))))
          (testing "held, the touched encoder's parameter takes velocity"
            (input! id down touch)
            (tick!)
            (is (= {:b {:axis :strike}} (cue-params runtime id)))
            (input! id [0x80 1 0] up))
          (finally (show/stop! runtime)))))))
