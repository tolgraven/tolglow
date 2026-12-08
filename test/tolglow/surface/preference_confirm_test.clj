(ns tolglow.surface.preference-confirm-test
  "A like/dislike/keep press from a Push shows what it counted for on the
  Push itself (#838): the display's notice and a flash of the button."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.preference-confirm :as confirm]
            [tolglow.surface.push-2-display :as push-2-display]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private layout
  (assoc-in @#'capture/push-3-layout [:buttons :note] {:channel 0 :controller 28}))

(deftest notices-name-the-credited-change-and-its-tone
  (is (= {:text "Liked the agent's cue/launch at bar 12." :tone :liked}
         (confirm/notice {:op :preference/signal :signal :like}
                         {:status :accepted :bound {:op :cue/launch :bar 12} :weight 1.0})))
      "A domain operation's result sits in the receipt itself"
  (is (= :disliked (:tone (confirm/notice {:signal :dislike} {:status :accepted :bound {:op :cue/launch :bar 0} :weight 1.0}))))
  (is (= :liked (:tone (confirm/notice {:signal "keep"} {:status "accepted" :bound {:op :cue/launch :bar 0} :weight 1})))
      "Keep reads as approval; strings from a transport work too")
  (is (= {:text "Disliked the agent's cue/launch at bar 3 (no operator input in the last 4 bars, so it weighs 0)." :tone :neutral}
         (confirm/notice {:signal :dislike} {:status :accepted :bound {:op :cue/launch :bar 3} :weight 0.0}))
      "A press that weighs nothing is neutral")
  (is (= {:text "Kept with no recent agent change to credit." :tone :neutral}
         (confirm/notice {:signal :keep} {:status :accepted :weight 1.0})))
  (is (= {:text "Only an operator surface can record a preference" :tone :neutral}
         (confirm/notice {:signal :like} {:status :rejected :message "Only an operator surface can record a preference"}))))

(defn- driven [{:keys [tick!]} f]
  (let [result (future (f))]
    (loop [n 0]
      (when (and (not (realized? result)) (< n 400))
        (tick!) (Thread/sleep 2) (recur (inc n))))
    (deref result 1000 ::timeout)))

(defn- note-leds [messages] (filterv (fn [[status controller]] (and (= 0xb0 status) (= 28 controller))) messages))

(deftest a-bound-push-button-shows-the-press-on-the-display-and-flashes
  (let [{:keys [input! runtime time views] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                                 :action-bindings {:note :agent/like}})
            refresh! #(#'capture/refresh-3! h device)
            notice #(:notice (last (get @views "p3")))]
        (refresh!)
        (#'capture/take-sent! h "p3")
        (input! "p3" [0xb0 28 127]) (input! "p3" [0xb0 28 0])
        ((:tick! h)) (refresh!)
        (testing "the display names what the like counted for"
          (is (= {:text "Liked with no recent agent change to credit (no operator input in the last 4 bars, so it weighs 0)." :tone :neutral} (notice))
              "Nothing to credit, and no operator input before the press"))
        (testing "the button flashes in the tone's colour, then gets its own light back"
          (let [lit (note-leds (#'capture/take-sent! h "p3"))]
            (is (= [[0xb0 28 123]] lit) "Grey: nothing was credited"))
          (swap! time + 200) (refresh!)
          (is (= [[0xb0 28 0]] (note-leds (#'capture/take-sent! h "p3"))) "dark half of the blink")
          (swap! time + 1000) (refresh!)
          (is (= [[0xb0 28 0]] (note-leds (#'capture/take-sent! h "p3"))) "back to its own (unlit) LED"))
        (testing "the notice goes after a while and the plain view comes back"
          (swap! time + 3000) (refresh!)
          (is (nil? (notice))))
        (testing "a press after an agent's launch names that launch"
          (let [launch (driven h #(show/dispatch-tool! runtime "launch_cue" {:cue-id "c0" :launch {}}
                                                       {:conversation-id "conversation-1" :run-id "run-1" :command-id "agent-launch"}))]
            (is (= :accepted (:status launch)) (pr-str launch)))
          (input! "p3" [0xb0 28 127]) (input! "p3" [0xb0 28 0])
          ((:tick! h)) (refresh!)
          (is (re-matches #"Liked the agent's cue/launch at bar \d+.*" (:text (notice))) (pr-str (notice)))))
      (finally (show/stop! runtime)))))

(deftest a-push-2-shows-it-too
  (let [{:keys [input! runtime views] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-2! h "p2" {:action-bindings {87 :agent/dislike}})]
        (input! "p2" [0xb0 87 127]) (input! "p2" [0xb0 87 0])
        ((:tick! h)) (#'capture/refresh! h "p2" device)
        (is (= {:text "Disliked with no recent agent change to credit (no operator input in the last 4 bars, so it weighs 0)." :tone :neutral}
               (:notice (last (get @views "p2")))))
        (is (some #{[0xb0 87 123]} (#'capture/take-sent! h "p2")) "The button flashes grey"))
      (finally (show/stop! runtime))))
  (testing "the native display draws the strip over any view"
    (let [image (java.awt.image.BufferedImage. 960 160 java.awt.image.BufferedImage/TYPE_INT_RGB)]
      (push-2-display/render-view! image {:title "x" :notice {:text "Liked the agent's cue/launch at bar 2." :tone :liked}})
      (is (= [159 212 154] (let [rgb (.getRGB image 2 158)] [(bit-and 0xff (bit-shift-right rgb 16)) (bit-and 0xff (bit-shift-right rgb 8)) (bit-and 0xff rgb)])))
      (is (not= (.getRGB image 2 158) (.getRGB image 2 2)) "Only the bottom strip"))))

(deftest the-notice-sits-over-an-inner-layers-view-and-gives-it-back
  (let [frames (atom [{:display {:title "Overlay"} :midi [[0xb0 28 5]]} {} {} {:midi [[0xb0 28 7]]} {}])
        profile (confirm/wrap {:input (fn [state _ _ _] {:state state :commands [{:op :preference/signal :signal :like}]})
                               :feedback (fn [state _ _] (let [f (first @frames)] (swap! frames #(vec (rest %))) (assoc f :state state)))
                               :stop (fn [state _ _ _] {:state state})}
                              {:button (constantly :b) :address {:b {:controller 28}} :palette confirm/push-palette :display? true})
        frame (fn [state t] ((:feedback profile) state {} {:time-ms t}))
        s0 (:state (frame {} 0))
        s1 (:state ((:input profile) s0 {} {} {}))
        s2 (:state ((:ack profile) s1 {:op :preference/signal :signal :like} {:status :accepted :bound {:op :cue/launch :bar 4} :weight 1.0}))
        lit (frame s2 100)]
    (is (= {:title "Overlay" :notice {:text "Liked the agent's cue/launch at bar 4." :tone :liked}} (:display lit))
        "Over the overlay's view, though the overlay sent it only once")
    (is (= [[0xb0 28 126]] (:midi lit)) "Green")
    (let [dark (frame (:state lit) 250)
          during (frame (:state dark) 400)]
      (is (= [[0xb0 28 0]] (:midi dark)))
      (is (= [[0xb0 28 126]] (:midi during)) "A lower layer's change waits during the flash")
      (let [after (frame (:state during) 700)]
        (is (= [[0xb0 28 7]] (:midi after)) "and goes out once it ends")
        (let [gone (frame (:state after) 2700)]
          (is (= {:title "Overlay"} (:display gone)) "The overlay's view comes back")
          (is (= [[0xb0 28 7]] (:midi ((:stop profile) (:state (frame (assoc (:state gone) ::confirm/confirm {:notice {:tone :liked} :button :b :at 2700}) 2700)) {} {} false)))
              "Stop gives a mid-flash button its light back"))))))
