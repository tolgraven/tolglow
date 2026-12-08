(ns tolglow.surface.push-3-animations-test
  "Push 3 buttons running CSS animations (#1441): exact colours written into
  palette slots at a capped rate, in step with the transport."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-3-animations :as animations]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private layout
  (-> @#'capture/push-3-layout
      (assoc-in [:buttons :note] {:channel 0 :controller 28})
      (assoc-in [:buttons :lock] {:channel 0 :controller 83})))

(defn- writes [messages] (filterv #(= [0xf0 0x00 0x21 0x1d 0x01 0x01 0x03] (take 7 %)) messages))

(defn- slot-rgbw [[_ _ _ _ _ _ _ slot rl rh gl gh bl bh wl wh]]
  [slot (+ rl (* 128 rh)) (+ gl (* 128 gh)) (+ bl (* 128 bh)) (+ wl (* 128 wh))])

(deftest compiles-and-refuses
  (let [compiled (animations/compile-animations {:layout layout :button-animations {:note "glow 2s linear infinite" :lock "tolglow-blink 1bar steps(2) infinite"}
                                                 :animation-css "@keyframes glow { from { color: #000 } to { color: #f80 } }"})]
    (is (= {:lock 100 :note 101} (update-vals compiled :slot)) "Slots in button order")
    (is (= {:beats 1.0 :bars 1.0} (merge {:beats 1.0} (get-in compiled [:lock :animation :duration])))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No @keyframes \"nope\""
                        (animations/compile-animations {:layout layout :button-animations {:note "nope 1s"}})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No button :zz"
                        (animations/compile-animations {:layout layout :button-animations {:zz "tolglow-blink 1s"}})))
  (is (= [255 136 0 255] (animations/rgbw {:color [255.0 136.0 0.0 1.0]})))
  (is (= [64 34 0 64] (animations/rgbw {:color [255.0 136.0 0.0 0.5] :opacity 0.5})) "Alpha and opacity dim it")
  (is (= {100 [1.0 (/ 136 255.0) 0.0]}
         (animations/steady-palette (animations/compile-animations {:layout layout :button-animations {:note "glow 1s"}
                                                                    :animation-css "@keyframes glow { from { color: #000 } to { color: #f80 } }"})))
      "The mirror shows the brightest keyframe"))

(deftest an-animated-button-shows-exact-colours-in-step
  (let [{:keys [input! runtime time] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                                 :button-animations {:note "glow 1s linear infinite"}
                                                 :animation-css "@keyframes glow { from { color: #000 } to { color: #f80 } }"})
            refresh! #(#'capture/refresh-3! h device)
            sent #(#'capture/take-sent! h "p3")]
        (refresh!)
        (let [first-frame (sent)]
          (testing "the slot is written, applied, then the button pointed at it"
            (is (some #{[100 0 0 0 0]} (map slot-rgbw (writes first-frame))))
            (is (some #{[0xf0 0x00 0x21 0x1d 0x01 0x01 0x05 0xf7]} first-frame))
            (is (some #{[0xb0 28 100]} first-frame))))
        (swap! time + 20) (refresh!)
        (is (empty? (writes (sent))) "No write sooner than min-write-ms")
        (reset! time (+ (get-in (:local @(:state device)) [::animations/starts :note]) 500)) (refresh!)
        (let [[[slot r g b w]] (map slot-rgbw (writes (sent)))]
          (is (= 100 slot))
          (is (<= 126 r 129) "Half way to orange")
          (is (<= 66 g 69))
          (is (zero? b))
          (is (= r w)))
        (testing "the mirror shows it steady in its brightest colour"
          (is (= "#ff8800" (get ((push-3/button-colors {:layout layout :button-animations {:note "glow 1s"}
                                                         :animation-css "@keyframes glow { from { color: #000 } to { color: #f80 } }"})
                                 (:local @(:state device)))
                                :note)))))
      (finally (show/stop! runtime)))))

(def ^:private glow "@keyframes glow { from { color: #000 } to { color: #f80 } }")

(deftest guards-and-the-wrap-alone
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"names palette slots 100"
                        (animations/compile-animations {:layout layout :button-animations {:note "glow 1s"} :animation-css glow
                                                        :pad-leds {:palette {100 [1 0 0]}}}))
      "A session palette entry an animation would rewrite")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"At most 21"
                        (animations/compile-animations {:layout layout :button-animations (zipmap (range 22) (repeat "glow 1s"))})))
  (let [profile (animations/wrap {:feedback (fn [state _ _] {:state state :midi [[0xb0 28 5] [0xb0 29 7]]})
                                  :stop (fn [state _ _ _] {:state state})}
                                 {:layout layout :button-animations {:note "glow 4beats linear infinite"} :animation-css glow})
        model {:time-ms 1000 :transport {:beat 0.0 :bpm 60.0 :playing? true}}
        frame ((:feedback profile) {} model {:time-ms 1000})]
    (is (not-any? #{[0xb0 28 5]} (:midi frame)) "Lower layers' messages to the animated button wait")
    (is (some #{[0xb0 29 7]} (:midi frame)) "Others pass")
    (let [later ((:feedback profile) (:state frame) model {:time-ms 3000})
          [[_ r]] (map slot-rgbw (writes (:midi later)))]
      (is (<= 126 r 129) "Two seconds at 60 BPM is beat 2 of 4, though the model's frame is still at beat 0"))
    (is (= [[0xb0 28 0]] (:midi ((:stop profile) (:state frame) model {:time-ms 3000} false))) "Stop turns it off")))

(deftest a-show-stores-animations-every-push-3-reads-live
  (testing "JSON text becomes keywords, and bad entries are refused"
    (is (= {:button-animations {:push-3 {:lock "tolglow-blink 1bar steps(2) infinite"}}}
           (animations/validate-settings! (animations/normalize-settings {:button-animations {"push-3" {"lock" "tolglow-blink 1bar steps(2) infinite"}}}))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no @keyframes \"nope\""
                          (animations/validate-settings! {:button-animations {:push-3 {:lock "nope 1s"}}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"is not :push-3"
                          (animations/validate-settings! {:button-animations {:push-2 {:lock "tolglow-blink 1s"}}})))
    (is (some? (animations/validate-settings! {:button-animations {:push-3 {:lock "glow 1s"}} :animation-css glow}))
        "Keyframes may come from the stored CSS"))
  (let [profile (animations/wrap {:feedback (fn [state _ _] {:state state :midi [[0xb0 83 9]]})
                                  :stop (fn [state _ _ _] {:state state})}
                                 {:layout layout :button-animations {:note "glow 1s"} :animation-css glow})
        stored (fn [m] (assoc-in {:time-ms 0 :transport {}} [:settings :controllers] m))
        f1 ((:feedback profile) {} (stored {:button-animations {:push-3 {:lock "tolglow-blink 1s steps(2) infinite" :nope "tolglow-blink 1s"}}}) {:time-ms 0})]
    (is (some #{[0xb0 83 100]} (:midi f1)) "Lock, from the show, gets the first slot (the button the layout lacks is skipped)")
    (is (some #{[0xb0 28 101]} (:midi f1)) "Note, the session's own, the next")
    (is (not-any? #{[0xb0 83 9]} (:midi f1)) "Lower layers wait on Lock")
    (let [f2 ((:feedback profile) (:state f1) (stored {}) {:time-ms 50})]
      (is (some #{[0xb0 83 9]} (:midi f2)) "Removed from the show: Lock gets its own light back")
      (is (some #{[0xb0 28 100]} (:midi f2)) "and Note moves to the first slot"))))

(deftest stored-through-the-settings-scope
  (let [{:keys [runtime tick!] :as h} (#'capture/harness)]
    (try
      (let [store! (fn [values]
                     (let [reply (show/submit! runtime :settings {:scope :controllers :values values})]
                       (tick!)
                       (deref reply 1000 ::missing)))]
        (is (= :rejected (:status (store! {:button-animations {"push-3" {"note" "nope 1s"}}}))) "Unknown keyframes are refused")
        (is (= :accepted (:status (store! {:button-animations {"push-3" {"note" "glow 1s linear infinite"}} :animation-css glow}))))
        (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})]
          (#'capture/refresh-3! h device)
          (is (some #{[0xb0 28 100]} (#'capture/take-sent! h "p3"))
              "A Push 3 with no animations of its own runs the show's")))
      (finally (show/stop! runtime)))))

(deftest released-and-reassigned-buttons-show-the-right-thing
  (let [sent-once (atom [[0xb0 83 9]])
        profile (animations/wrap {:feedback (fn [state _ _] (let [m @sent-once] (reset! sent-once []) {:state state :midi m}))
                                  :stop (fn [state _ _ _] {:state state})}
                                 {:layout layout :button-animations {:note "glow 1s"} :animation-css glow})
        stored (fn [m t] (assoc-in {:time-ms t :transport {}} [:settings :controllers] m))
        lock {:button-animations {:push-3 {:lock "tolglow-pulse 2s infinite"}}}
        f0 ((:feedback profile) {} (stored {} 0) {:time-ms 0})
        f1 ((:feedback profile) (:state f0) (stored lock 10) {:time-ms 10})]
    (testing "a slot pointed at within 40 ms of the last write is written in that frame"
      (is (some #{[0xb0 83 100]} (:midi f1)))
      (is (some #(= [0xf0 0x00 0x21 0x1d 0x01 0x01 0x03 100] (take 8 %)) (:midi f1)))
      (is (some #(= [0xf0 0x00 0x21 0x1d 0x01 0x01 0x03 101] (take 8 %)) (:midi f1)) "and the moved one"))
    (is (= 10 (get-in (:state f1) [::animations/starts :lock])) "A button added later starts its clock then")
    (let [f2 ((:feedback profile) (:state f1) (stored {} 20) {:time-ms 20})]
      (is (some #{[0xb0 83 9]} (:midi f2)) "Released, Lock gets the light its layer sent once, before it was animated"))))

(deftest a-sessions-keyframes-leave-the-shows-alone
  (let [compiled (animations/compile-animations {:layout layout :button-animations {:note "glow 1s" :lock "glow 1s"}
                                                 :animation-css glow :stored-buttons #{:lock}
                                                 :stored-css "@keyframes glow { from { color: #00f } to { color: #00f } }"})]
    (is (= [0.0 0.0 255.0 1.0] (get-in compiled [:lock :frames 0 :props :color])) "The show's own glow")
    (is (= [0.0 0.0 0.0 1.0] (get-in compiled [:note :frames 0 :props :color])) "The session's")))
