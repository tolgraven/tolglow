(ns tolglow.surface.push-studio-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-studio :as studio]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private pads
  "Two captured pads on the top row (Push rows count from the bottom)."
  {[0 7] {:channel 3 :note 92} [1 7] {:channel 3 :note 93}})

(def ^:private layout
  (-> @#'capture/push-3-layout
      (assoc :pads pads)
      (update :buttons merge {:studio {:channel 4 :controller 50}})))

(defn- press [controller] [[0xb4 controller 127] [0xb4 controller 0]])

(defn- tap [xy] (let [note (get-in pads [xy :note])] [[0x93 note 127] [0x83 note 0]]))

(defn- playing? [{:keys [runtime]}] (boolean (get-in @(:state runtime) [:model :transport :playing?])))

(deftest pads-run-registry-actions-in-palette-order
  (is (= [:show/play :show/pause] (mapv :id (take 2 (studio/pad-actions))))
      "Owner-command actions without arguments, in registry order")
  (is (not-any? #{:push/open-studio :show/blackout-set} (map :id (studio/pad-actions))))
  (is (= 0 (studio/pad-index [0 7])) "The top-left pad is the first action")
  (is (= 63 (studio/pad-index [7 0])))
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        mode #(get-in (show/snapshot runtime) [:status :push-modes "push3"])]
    (try
      (let [device (#'capture/connect-3! h "push3" {:layout layout :studio-mode {:button :studio} :vector-encoders nil})
            refresh! #(#'capture/refresh-3! h device)]
        (apply input! "push3" (press 50))
        (is (= :push/studio (mode)))
        (refresh!)
        (let [lit (filter (fn [[status note]] (and (= 0x90 (bit-and status 0xf0)) (#{92 93} note))) (#'capture/take-sent! h "push3"))]
          (is (= #{92 93} (set (map second lit))) "Pads with an action light"))
        (apply input! "push3" (tap [0 7])) (tick!)
        (is (true? (playing? h)) "The top-left pad plays the transport")
        (apply input! "push3" (tap [1 7])) (tick!)
        (is (false? (playing? h)) "The next one pauses it")
        (testing "the registry action closes it"
          (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/live}))))
          (is (= :push/live (mode))))
        (testing "and opens it"
          (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/studio}))))
          (is (= :push/studio (mode))))
        (refresh!)
        (#'capture/take-sent! h "push3")
        (apply input! "push3" (press 50))
        (refresh!)
        (is (every? #(= 0x80 (bit-and (first %) 0xf0))
                    (filter (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (#{92 93} note)))
                            (#'capture/take-sent! h "push3")))
            "Closing turns off what it lit"))
      (finally (show/stop! runtime)))))

(deftest the-studio-mode-refuses-buttons-it-cannot-own
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (doseq [options [{:studio-mode {:button :not-captured}} {:studio-mode {}} {:studio-mode {:button :studio :extra 1}}
                       {:studio-mode {:button :studio} :expression-mode :mpe}]]
        (is (thrown? clojure.lang.ExceptionInfo
                     (#'capture/connect-3! h "bad" (merge {:layout layout :vector-encoders nil} options)))
            (pr-str options)))
      (finally (show/stop! runtime)))))
