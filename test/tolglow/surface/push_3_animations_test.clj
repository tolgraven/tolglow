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
         (animations/steady-palette {:layout layout :button-animations {:note "glow 1s"}
                                     :animation-css "@keyframes glow { from { color: #000 } to { color: #f80 } }"}))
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
        (reset! time (+ (::animations/start (:local @(:state device))) 500)) (refresh!)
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
