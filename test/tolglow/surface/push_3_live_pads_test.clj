(ns tolglow.surface.push-3-live-pads-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-3-live-pads :as live-pads]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private pads
  "Three captured pads on the top row (Push rows count from the bottom)."
  {[0 7] {:channel 3 :note 92} [1 7] {:channel 3 :note 93} [2 7] {:channel 3 :note 94}})

(def ^:private layout (assoc @#'capture/push-3-layout :pads pads))

(defn- model []
  (-> (#'capture/model @#'capture/bank)
      (assoc-in [:registry :cues :c1] {:id :c1 :version 1 :effect-id :rig :name "Rig 2" :color "#ff0000"})
      (assoc :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 7] :c0 [1 7] :c1}}})))

(defn- tap [xy] (let [note (get-in pads [xy :note])] [[0x93 note 127] [0x83 note 0]]))

(defn- slot-writes
  "{slot [r g b w]} from Push 3 palette-write SysEx."
  [messages]
  (into {} (keep (fn [m]
                   (when (and (= 0xf0 (first m)) (= 0x03 (nth m 6 nil)))
                     (let [[slot & data] (subvec (vec m) 7 (dec (count m)))]
                       [slot (mapv (fn [[lo hi]] (+ lo (bit-shift-left hi 7))) (partition 2 data))]))))
        messages))

(defn- pad-notes [messages]
  (into {} (keep (fn [[status note :as m]] (when (and (#{0x80 0x90} (bit-and status 0xf0)) (<= 92 note 94)) [note m])))
        messages))

(deftest live-mode-pads-show-their-cues-in-exact-colours
  (let [{:keys [input!] :as h} (#'capture/harness (model))]
    (try
      (let [device (#'capture/connect-3! h "push3" {:layout layout :vector-encoders nil})
            refresh! #(#'capture/refresh-3! h device)]
        (refresh!)
        (let [sent (#'capture/take-sent! h "push3")
              writes (slot-writes sent)]
          (is (= {92 [0x90 92 1] 93 [0x90 93 2]} (pad-notes sent))
              "Each pad with a cue lights its own slot; the empty pad stays dark")
          (is (= [77 0 0 0] (get writes 2)) "An idle cue is its colour, dimmed")
          (is (= #{1 2} (disj (set (keys writes)) 121)) "Only pads with cues write slots (121 is the backlight)")
          (is (< (.indexOf sent (some #(when (= 0xf0 (first %)) %) sent)) (.indexOf sent [0x90 92 1]))
              "Slots are written before the pads that show them"))
        (input! "push3" (first (tap [1 7]))) (input! "push3" (second (tap [1 7])))
        (refresh!)
        (let [sent (#'capture/take-sent! h "push3")]
          (is (= [255 0 0 0] (get (slot-writes sent) 2)) "A running cue lights full")
          (is (= {93 [0x90 93 2]} (pad-notes sent)) "Only the changed pad is sent again, in its own slot"))
        (testing "a repaint with nothing changed sends nothing"
          (refresh!)
          (is (empty? (#'capture/take-sent! h "push3")))))
      (finally (show/stop! (:runtime h))))))

(deftest a-palette-naming-a-pad-slot-turns-live-pads-off
  (is (live-pads/slots-free? {0 [0 0 0] 122 [1 1 1]} nil))
  (is (not (live-pads/slots-free? {5 [1 0 1]} nil))))

(deftest pad-colors-follow-the-page-and-origin
  (let [m (model)]
    (is (= {[0 7] nil [1 7] nil} (live-pads/pad-colors {[0 7] {} [1 7] {}} {:page-id :main :origin [8 0]} m))
        "Paged past the cues, the pads are empty")
    (is (= [77 0 0 0] (get (live-pads/pad-colors {[1 7] {}} {:page-id :main :origin [0 0]} m) [1 7])))))
