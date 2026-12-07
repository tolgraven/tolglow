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
      (update :buttons merge {:studio {:channel 4 :controller 50}
                              :v0 {:channel 4 :controller 51} :v1 {:channel 4 :controller 52}})))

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
        (is (= :studio (get-in (last (get @(:views h) "push3")) [:pad-overlay :layout])) "The display shows the mode")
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
            "Closing turns off what it lit")
        (is (not= :studio (get-in (last (get @(:views h) "push3")) [:pad-overlay :layout])) "Closing redraws the display without it"))
      (finally (show/stop! runtime)))))

(deftest the-display-shows-views-and-the-top-row
  (let [overlay (studio/display-overlay {:view :compose} [{:id :view/rig :title "Go to Rig" :category :view}
                                                          {:id :show/play :title "Play" :category :show :available? false}])]
    (is (= :studio (:layout overlay)))
    (is (= 8 (count (:views overlay))))
    (is (= [{:id :view/compose :label "Compose" :current? true}] (filter :current? (:views overlay))))
    (is (= ["Go to Rig" "Play"] (map :title (:actions overlay))))
    (is (false? (:available? (second (:actions overlay)))))
    (is (false? (:claimed? (studio/display-overlay nil []))))))

(deftest the-studio-mode-refuses-buttons-it-cannot-own
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (doseq [options [{:studio-mode {:button :not-captured}} {:studio-mode {}} {:studio-mode {:button :studio :extra 1}}
                       {:studio-mode {:button :studio} :expression-mode :mpe}]]
        (is (thrown? clojure.lang.ExceptionInfo
                     (#'capture/connect-3! h "bad" (merge {:layout layout :vector-encoders nil} options)))
            (pr-str options)))
      (finally (show/stop! runtime)))))

(deftest a-claiming-studio-tab-runs-what-the-push-asks
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        intent #(get-in (show/snapshot runtime) [:status :studio-intent])]
    (try
      (testing "claims, renewals, reports and acks"
        (is (nil? (intent)) "No claim, nothing published")
        (is (= :rejected (:status (show/studio-intent! runtime {:action :view/compose}))) "No Studio tab")
        (is (= :accepted (:status (show/studio-claim! runtime {:tab-id "a"}))))
        (is (= {:tab-id "a" :seq nil :action nil :args nil} (dissoc (intent) :runtime-id)) "The claimant is published before any intent")
        (is (= :rejected (:status (show/studio-claim! runtime {:tab-id "b" :renew? true}))) "A renewal never takes over")
        (is (= :rejected (:status (show/studio-report! runtime {:tab-id "b" :view "perform" :actions []}))))
        (is (= :accepted (:status (show/studio-report! runtime {:tab-id "a" :view "compose"
                                                                :actions [{:id "view/rig" :title "Go to Rig" :category "view"}
                                                                          {:id "show/play" :title "Play" :category "show"}
                                                                          {:id "nope/nope" :title "Unknown"}]}))))
        (is (= [:view/rig :show/play] (mapv :id (studio/shown-actions (show/studio-report runtime))))
            "Pads follow the report, without actions a Push can't run")
        (is (= :rejected (:status (show/studio-intent! runtime {:action :view/rig :source {:adapter :agent}}))))
        (is (= :rejected (:status (show/studio-intent! runtime {:action :view/rig :source {:adapter :autopilot}}))) "Only people's controllers")
        (is (= :accepted (:status (show/studio-ack! runtime {:tab-id "a" :seq 1 :status "accepted"})))))
      (let [device (#'capture/connect-3! h "push3" {:layout layout :vector-encoders nil
                                                    :studio-mode {:button :studio :view-buttons [:v0 :v1]}})
            refresh! #(#'capture/refresh-3! h device)]
        (apply input! "push3" (press 50))
        (testing "a view button asks the tab for that view"
          (apply input! "push3" (press 52)) (tick!)
          (is (= {:tab-id "a" :seq 1 :action :view/compose :args nil} (dissoc (intent) :runtime-id)))
          (is (= (:id runtime) (:runtime-id (intent)))))
        (testing "the current view's button is lit"
          (refresh!)
          (let [sent (#'capture/take-sent! h "push3")
                last-of (fn [cc] (last (filter #(= [0xb4 cc] (subvec % 0 2)) sent)))]
            (is (pos? (peek (last-of 52))) "Compose is lit")
            (is (= 0 (peek (last-of 51))) "Perform is dark")))
        (testing "a Studio action pad becomes an intent, an owner action runs directly"
          (apply input! "push3" (tap [0 7])) (tick!)
          (is (= {:seq 2 :action :view/rig} (select-keys (intent) [:seq :action])))
          (apply input! "push3" (tap [1 7])) (tick!)
          (is (true? (playing? h)))
          (is (= 2 (:seq (intent))) "An owner action sends no intent")))
      (finally (show/stop! runtime)))))
