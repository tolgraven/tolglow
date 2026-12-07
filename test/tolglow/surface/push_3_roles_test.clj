(ns tolglow.surface.push-3-roles-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push :as push]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-3-roles :as roles]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private layout
  "A capture with one pad and the encoders, and no buttons."
  (dissoc @#'capture/push-3-layout :buttons))

(def ^:private palette (:palette push-3/default-leds))

(defn- blackout? [runtime] (boolean (get-in @(:state runtime) [:model :blackout?])))

(defn- playing? [runtime] (boolean (get-in @(:state runtime) [:model :transport :playing?])))

(defn- last-cc [sent cc] (last (filter #(and (= 3 (count %)) (= 0xb0 (first %)) (= cc (second %))) sent)))

(defn- press [cc] [[0xb0 cc 127] [0xb0 cc 0]])

(deftest the-factory-layout-names-every-uncaptured-button
  (let [captured {:buttons {:mine {:channel 0 :controller 83}} :encoders {:e {:channel 0 :controller 85}}}
        named (roles/factory-layout captured)]
    (is (= {:channel 0 :controller 83} (get-in named [:buttons :mine])) "A capture keeps its name")
    (is (not (contains? (:buttons named) :lock)) "and its address")
    (is (not (contains? (:buttons named) :play)) "An encoder's address is never a button")
    (is (= {:channel 0 :controller 43} (get-in named [:buttons :scene-1])) "Scene 1 is the top scene button")
    (is (= {:channel 0 :controller 92} (get-in named [:buttons :new])) "New is CC 92 on Push 3")
    (is (= named (roles/factory-layout named)))))

(deftest a-plain-push-3-gets-lock-blackout-play-and-a-backlight
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
            refresh! #(#'capture/refresh-3! h device)
            idle (push/nearest-palette-index palette (:idle roles/colors))]
        (refresh!)
        (let [sent (#'capture/take-sent! h "p3")]
          (is (= [0xb0 83 127] (last-cc sent 83)) "Lock waits in red")
          (is (= [0xb0 85 (if (playing? runtime) 126 (push/nearest-palette-index palette [0 0.35 0]))] (last-cc sent 85))
              "Play in green, bright while playing")
          (is (= [0xb0 81 idle] (last-cc sent 81)) "Learn, unassigned, is backlit"))
        (testing "Lock toggles blackout, blinking red while on"
          (apply input! "p3" (press 83)) (tick!)
          (is (true? (blackout? runtime)))
          (let [t @(:time h)
                phase (fn [odd?] (reset! (:time h) (+ (* 2 roles/blink-ms (inc (quot t (* 2 roles/blink-ms)))) (if odd? roles/blink-ms 0))))]
            (phase true) (refresh!)
            (is (= 0 (peek (last-cc (#'capture/take-sent! h "p3") 83))) "Dark half of the blink")
            (phase false) (refresh!)
            (is (= 127 (peek (last-cc (#'capture/take-sent! h "p3") 83))) "Red half"))
          (apply input! "p3" (press 83)) (tick!)
          (is (false? (blackout? runtime))))
        (testing "Play starts and pauses the transport, bright while playing"
          (let [before (playing? runtime)]
            (apply input! "p3" (press 85)) (tick!)
            (is (= (not before) (playing? runtime)))
            (refresh!)
            (is (= (if before (push/nearest-palette-index palette [0 0.35 0]) 126)
                   (peek (last-cc (#'capture/take-sent! h "p3") 85))))))
        (testing "learn sees an uncaptured button, and a stored binding replaces its role"
          (show/controller-learn! runtime {:on? true})
          (apply input! "p3" (press 83)) (tick!)
          (is (= {:device-kind :push-3 :control :lock}
                 (select-keys (get-in (show/snapshot runtime) [:status :controller-learn :learned]) [:device-kind :control])))
          (is (false? (blackout? runtime)) "Learning runs nothing")))
      (finally (show/stop! runtime)))))

(deftest a-double-tap-toggles-twice-before-the-owner-catches-up
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (apply input! "p3" (concat (press 83) (press 83))) (tick!)
      (is (false? (blackout? runtime)) "On, then off again")
      (testing "a stored binding takes the button from its role"
        (let [reply (show/submit! runtime :settings {:scope :controllers :values {:action-bindings {:push-3 {:lock :show/pause}}}})]
          (tick!)
          (is (= :accepted (:status (deref reply 1000 ::missing)))))
        (apply input! "p3" (press 83)) (tick!)
        (is (false? (blackout? runtime))))
      (finally (show/stop! runtime)))))

(deftest roles-can-be-turned-off-or-moved
  (is (thrown? clojure.lang.ExceptionInfo (roles/validate-button-roles! {:stop-clip :black-out})))
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                    :button-roles {:lock false :stop-clip :blackout}})
      (apply input! "p3" (press 83)) (tick!)
      (is (false? (blackout? runtime)) "Lock is off")
      (apply input! "p3" (press 29)) (tick!)
      (is (true? (blackout? runtime)) "Stop Clip has the role")
      (finally (show/stop! runtime)))))
