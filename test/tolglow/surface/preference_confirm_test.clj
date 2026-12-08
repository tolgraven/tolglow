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
                         {:status :accepted :result {:bound {:op :cue/launch :bar 12} :weight 1.0}})))
  (is (= :disliked (:tone (confirm/notice {:signal :dislike} {:status :accepted :result {:bound {:op :cue/launch :bar 0} :weight 1.0}}))))
  (is (= :liked (:tone (confirm/notice {:signal "keep"} {:status "accepted" :result {:bound {:op :cue/launch :bar 0} :weight 1}})))
      "Keep reads as approval; strings from a transport work too")
  (is (= {:text "Disliked the agent's cue/launch at bar 3 (no operator input in the last 4 bars, so it weighs 0)." :tone :neutral}
         (confirm/notice {:signal :dislike} {:status :accepted :result {:bound {:op :cue/launch :bar 3} :weight 0.0}}))
      "A press that weighs nothing is neutral")
  (is (= {:text "Kept with no recent agent change to credit." :tone :neutral}
         (confirm/notice {:signal :keep} {:status :accepted :result {:weight 1.0}})))
  (is (= {:text "Only an operator surface can record a preference" :tone :neutral}
         (confirm/notice {:signal :like} {:status :rejected :message "Only an operator surface can record a preference"}))))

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
          (is (= {:text "Liked with no recent agent change to credit." :tone :neutral} (notice))))
        (testing "the button flashes in the tone's colour, then gets its own light back"
          (let [lit (note-leds (#'capture/take-sent! h "p3"))]
            (is (= [[0xb0 28 123]] lit) "Grey: nothing was credited"))
          (swap! time + 200) (refresh!)
          (is (= [[0xb0 28 0]] (note-leds (#'capture/take-sent! h "p3"))) "dark half of the blink")
          (swap! time + 1000) (refresh!)
          (is (= [[0xb0 28 0]] (note-leds (#'capture/take-sent! h "p3"))) "back to its own (unlit) LED"))
        (testing "the notice goes after a while and the plain view comes back"
          (swap! time + 3000) (refresh!)
          (is (nil? (notice)))))
      (finally (show/stop! runtime)))))

(deftest a-push-2-shows-it-too
  (let [{:keys [input! runtime views] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-2! h "p2" {:action-bindings {87 :agent/dislike}})]
        (input! "p2" [0xb0 87 127]) (input! "p2" [0xb0 87 0])
        ((:tick! h)) (#'capture/refresh! h "p2" device)
        (is (= {:text "Disliked with no recent agent change to credit." :tone :neutral}
               (:notice (last (get @views "p2")))))
        (is (some #{[0xb0 87 123]} (#'capture/take-sent! h "p2")) "The button flashes grey"))
      (finally (show/stop! runtime))))
  (testing "the native display draws the strip over any view"
    (let [image (java.awt.image.BufferedImage. 960 160 java.awt.image.BufferedImage/TYPE_INT_RGB)]
      (push-2-display/render-view! image {:title "x" :notice {:text "Liked the agent's cue/launch at bar 2." :tone :liked}})
      (is (= [159 212 154] (let [rgb (.getRGB image 2 158)] [(bit-and 0xff (bit-shift-right rgb 16)) (bit-and 0xff (bit-shift-right rgb 8)) (bit-and 0xff rgb)])))
      (is (not= (.getRGB image 2 158) (.getRGB image 2 2)) "Only the bottom strip"))))
