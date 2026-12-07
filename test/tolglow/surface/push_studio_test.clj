(ns tolglow.surface.push-studio-test
  (:require [afterglow.control.devices.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-2 :as push-2]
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

(defn- local [device] (:local (session/snapshot device)))

(deftest refusals-flash-the-pads-of-the-refused-action
  (let [studio {:refusal-seq nil}
        refusal {:seq 3 :action :view/rig :message "No such rig"}]
    (is (nil? (:flash (studio/track-refusal {} refusal true 0))) "The first frame only records")
    (is (nil? (:flash (studio/track-refusal studio refusal false 0))) "Not while closed")
    (let [flashed (studio/track-refusal studio refusal true 100)]
      (is (= {:action :view/rig :until (+ 100 studio/flash-ms) :message "No such rig"} (:flash flashed)))
      (is (:flash (studio/track-refusal flashed refusal true 200)) "Still flashing")
      (is (nil? (:flash (studio/track-refusal flashed refusal true (+ 100 studio/flash-ms)))) "Then it stops"))))

(deftest push-2-runs-the-studio-mode-through-its-pad-overlay
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        intent #(get-in (show/snapshot runtime) [:status :studio-intent])
        top-left (+ 36 56)
        tap #(do (input! "p2" [0x90 % 127]) (input! "p2" [0x80 % 0]) (tick!))]
    (try
      (let [device (#'capture/connect-2! h "p2" {:vector-encoders false :studio-mode {:button 30 :view-buttons [102 103]}})
            refresh! #(#'capture/refresh! h "p2" device)
            mode #(push-2/mode (local device))]
        (is (= {:push/studio [[0xb0 30 127] [0xb0 30 0]]} (push-2/mode-buttons {:studio-mode {:button 30}})))
        (input! "p2" [0xb0 30 127]) (input! "p2" [0xb0 30 0])
        (is (= :push/studio (mode)))
        (refresh!)
        (is (= :studio (get-in (#'capture/view h "p2") [:pad-overlay :layout])) "The display shows the mode")
        (is (= [:show/play :show/pause] (mapv :id (take 2 (get-in (local device) [:pad-overlay-presented ::studio/shown]))))
            "The Push acknowledged the pads")
        (tap top-left)
        (is (true? (playing? h)) "The top-left pad plays the transport")
        (testing "a refused Studio action flashes its pads red"
          (show/studio-claim! runtime {:tab-id "a"})
          (show/studio-report! runtime {:tab-id "a" :view "perform" :actions [{:id "view/rig" :title "Go to Rig" :category "view"}]})
          (refresh!)
          (tap top-left)
          (is (= {:seq 1 :action :view/rig} (select-keys (intent) [:seq :action])))
          (show/studio-ack! runtime {:tab-id "a" :seq 1 :status "refused" :message "No such rig"})
          (refresh!)
          (is (= [255 0 0] (get-in (local device) [:pad-overlay-projection :colors [0 7]])))
          (is (= "No such rig" (get-in (#'capture/view h "p2") [:pad-overlay :refused]))))
        (testing "the view buttons ask for views, the current one lit"
          (let [sent (#'capture/take-sent! h "p2")
                last-of (fn [cc] (last (filter #(= [0xb0 cc] (subvec % 0 2)) sent)))]
            (is (= 122 (peek (last-of 102))) "Perform is current")
            (is (= 124 (peek (last-of 103)))))
          (input! "p2" [0xb0 103 127]) (input! "p2" [0xb0 103 0]) (tick!)
          (is (= :view/compose (:action (intent)))))
        (testing "closing gives the pads back and darkens its buttons"
          (input! "p2" [0xb0 30 127]) (input! "p2" [0xb0 30 0])
          (is (= :push/live (mode)))
          (refresh!)
          (is (nil? (:pad-overlay (local device))))
          (let [sent (#'capture/take-sent! h "p2")]
            (is (= #{[0xb0 30 0] [0xb0 102 0] [0xb0 103 0]} (set (filter #(#{30 102 103} (second %)) sent))))))
        (testing "the registry action opens it"
          (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/studio}))))
          (is (= :push/studio (mode)))))
      (finally (show/stop! runtime)))))

(deftest push-2-switches-between-studio-and-the-cue-grid
  (is (not-any? #{:push/open-step-editor :push/open-macro-draft}
                (map :id (studio/pad-actions #{:push/cue-grid :push/studio})))
      "Pads skip Push overlays this Push lacks")
  (is (some #{:push/open-cue-grid :push/close-overlay} (map :id (studio/pad-actions #{:push/cue-grid}))))
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-2! h "p2" {:vector-encoders false :active-cue-grid? true :studio-mode {:button 30}})
            mode #(push-2/mode (local device))]
        (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/studio}))))
        (is (= :push/studio (mode)))
        (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/cue-grid}))) "Straight from Studio to the grid")
        (is (= :push/cue-grid (mode)))
        (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/studio}))) "And back")
        (is (= :push/studio (mode))))
      (finally (show/stop! runtime)))))

(deftest push-2-refuses-studio-buttons-it-cannot-own
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (doseq [options [{:studio-mode {:button 49}} {:studio-mode {:button 30 :view-buttons [30]}}
                       {:studio-mode {:button 30 :view-buttons [102]} :vector-encoders true}
                       {:studio-mode {:button 71}} {:studio-mode {}}
                       {:studio-mode {:button 30 :view-buttons [102 nil]}} {:studio-mode {:button 30 :view-buttons 5}}]]
        (is (thrown? clojure.lang.ExceptionInfo (#'capture/connect-2! h "bad" (merge {:vector-encoders false} options)))
            (pr-str options)))
      (finally (show/stop! runtime)))))
