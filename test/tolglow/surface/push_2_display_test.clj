(ns tolglow.surface.push-2-display-test
  "The native Push 2 display draws linked knobs (#666) into a headless
  image through the renderer the Wayang transport is given. No display is
  opened; Wayang itself and the physical screen are not exercised."
  (:require [afterglow.control.devices.transports :as transports]
            [clojure.test :refer [deftest is testing]]
            [tolglow.surface.push-2-display :as push-2-display]
            [tolglow.surface.waveform-picker-display :as waveform-picker])
  (:import [java.awt.image BufferedImage]))

(def ^:private page-view
  {:title "Tolglow"
   :knob-page {:knob-ids [:look :gone]
               :knobs [{:knob-id :look :name "Look" :value 0.5 :text "0.500" :links 2}
                       {:knob-id :gone :missing? true}]}})

(def ^:private touched-view
  {:touched-control {:target :knob :knob-id :look :editable? true}
   :knob {:knob-id :look :name "Look" :value 0.25 :text "0.250"
          :columns [{:label "Tint sat" :status :ok :text "0.400"}
                    {:label "Pulse rate" :status :ok :text "1/2 beats" :ratio [1 2] :diverged? true}
                    {:label "Gone" :status :missing-target}]}
   :knob-page (:knob-page page-view)})

(defn- image [] (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB))

(defn- rgb [^BufferedImage image x y]
  (let [c (.getRGB image x y)] [(bit-and 0xff (bit-shift-right c 16)) (bit-and 0xff (bit-shift-right c 8)) (bit-and 0xff c)]))

(deftest the-knob-page-and-a-touched-knob-become-display-columns
  (is (= {:title "Knobs"
          :columns [{:label "Look" :text "0.500" :dangling? false :value 0.5}
                    {:label "gone" :text "Removed" :dangling? true}]}
         (push-2-display/knob-panel page-view)))
  (testing "a touched knob wins over the page and lists its links"
    (is (= {:title "Knob Look  0.250"
            :columns [{:label "Tint sat" :text "0.400" :dangling? false :diverged? false}
                      {:label "Pulse rate" :text "1/2 beats" :dangling? false :diverged? true}
                      {:label "Gone" :text "missing-target" :dangling? true :diverged? false}]}
           (push-2-display/knob-panel touched-view))))
  (is (nil? (push-2-display/knob-panel {:title "Tolglow" :parameters []})) "No knobs, no panel"))

(deftest knobs-are-drawn-and-other-views-are-left-to-afterglow
  (testing "the knob page draws a value bar per existing knob"
    (let [drawn (push-2-display/render-view! (image) page-view)]
      (is (= [105 192 236] (rgb drawn 20 126)) "Look, half way: inside its bar")
      (is (= [45 55 70] (rgb drawn (+ 8 (- 120 16) -2) 126)) "past half: the empty track")
      (is (= [9 12 18] (rgb drawn (+ 8 120 20) 126)) "The removed knob has no bar")))
  (testing "a parameter view renders exactly as Afterglow's display does"
    (let [view {:title "Wash" :page "1/1" :status :ready :bpm 120.0 :master 1.0 :parameters [] :labels ["A" "B"]}
          ours (push-2-display/render-view! (image) view)
          theirs (transports/render-view! (image) view)]
      (is (= (vec (.getRGB ^BufferedImage ours 0 0 960 160 nil 0 960))
             (vec (.getRGB ^BufferedImage theirs 0 0 960 160 nil 0 960)))))))

(deftest a-spread-vector-becomes-display-columns-under-its-encoders
  (let [view {:parameters [{:name "Level"} {:name "Speed"} {:name "Offset"} {:name "C"}]
              :vector-encoders {:name "Offset" :start 1
                                :components [{:encoder 1 :label "X" :text "0.500" :amount 0.5 :color "#e8a083" :touched? true}
                                             {:encoder 2 :label "Y" :text "1.000" :amount 1.0 :color "#aed39a"}
                                             {:encoder 3 :label "Z" :text "3.000" :color "#89b9e0"}]}}]
    (is (= {:title "Offset  X 0.500  Y 1.000  Z 3.000"
            :columns [{:label "Level" :dim? true}
                      {:label "Offset X" :text "0.500" :rgb [232 160 131] :touched? true :value 0.5}
                      {:label "Offset Y" :text "1.000" :rgb [174 211 154] :touched? false :value 1.0}
                      {:label "Offset Z" :text "3.000" :rgb [137 185 224] :touched? false}
                      {:label "" :dim? true} {:label "" :dim? true} {:label "" :dim? true} {:label "" :dim? true}]}
           (push-2-display/vector-panel view))
        "an unbounded component has no bar")
    (let [drawn (push-2-display/render-view! (image) view)]
      (is (= [232 160 131] (rgb drawn (+ 8 120 2) 126)) "X, half way, in its ring colour")
      (is (= [255 255 255] (rgb drawn (+ 8 120 2) 66)) "the touched component is marked")
      (is (= [174 211 154] (rgb drawn (+ 8 240 100) 126)) "Y fills its bar")
      (is (= [9 12 18] (rgb drawn (+ 8 360 2) 126)) "Z has no bar"))
    (is (nil? (push-2-display/vector-panel (dissoc view :vector-encoders))))))

(deftest a-long-vector-name-is-clipped-before-its-component-letter
  (is (= ["Gobo rotat X" "Gobo rotat Y"]
         (mapv :label (take 2 (:columns (push-2-display/vector-panel
                                         {:vector-encoders {:name "Gobo rotation" :start 0
                                                            :components [{:encoder 0 :label "X" :text "1" :color "#e8a083"}
                                                                         {:encoder 1 :label "Y" :text "2" :color "#aed39a"}]}})))))))

(deftest waveform-period-paints-the-native-pad-orientation
  (let [overlay {:layout :waveform-period :title "Ember · Level"
                 :beats ["1" "2" "4" "8" "16" "32" "64" "128"]
                 :cycles ["1/4" "1/2" "1" "2" "3" "4" "6" "8"]
                 :current-period "1/2 beats" :pending-period "1/3 beats"
                 :cells [{:position [0 7] :label "4"}
                         {:position [0 3] :label "1/3" :selected? true}
                         {:position [7 0] :label "16"}]}
        drawn (push-2-display/render-view! (image) (assoc page-view :pad-overlay overlay))]
    (is (= [37 56 64] (rgb drawn 395 40)) "Physical [0 7] is the top left")
    (is (= [23 31 39] (rgb drawn 463 40)) "An uncaptured cell stays dark")
    (is (= [196 246 176] (rgb drawn 395 96)) "[0 3], one beat over three cycles, is staged")
    (is (= [37 56 64] (rgb drawn 871 138)) "Physical [7 0] is the bottom right")))

(deftest waveform-shapes-paint-the-same-pad-orientation-and-read-out-the-next-mode
  (let [rows ["0%" "12.5%" "25%" "33⅓%" "50%" "66⅔%" "75%" "100%"]
        open {:layout :waveform-period :mode :width :modes [:cycles :width :slope] :next-mode :slope
              :title "Ember · Level" :shape-name "Pulse width" :current-shape "50%"
              :beats ["1" "2" "4" "8" "16" "32" "64" "128"] :rows rows :current-period "1/2 beat"
              :cells [{:position [0 7] :label "1"} {:position [0 3] :label "1"} {:position [7 0] :label "128"}]}
        staged (-> open
                   (assoc :pending-period "1 beat" :pending-shape "50%")
                   (assoc-in [:cells 1 :selected?] true))
        drawn (push-2-display/render-view! (image) (assoc page-view :pad-overlay staged))]
    (is (= {:heading "LFO period · Width" :columns-label "Beats per cycle" :rows-label "Width"
            :rows rows :shape-label "Pulse width" :fixed-shape? false :button-label "Slope"}
           (waveform-picker/panel open)))
    (is (= "Apply" (:button-label (waveform-picker/panel staged))))
    (is (= "Edge slope" (:shape-label (waveform-picker/panel (assoc open :mode :slope :shape-name "Edge slope")))))
    (is (true? (:fixed-shape? (waveform-picker/panel {:mode :cycles :modes [:cycles]}))))
    (is (= [37 56 64] (rgb drawn 395 40)))
    (is (= [23 31 39] (rgb drawn 463 40)))
    (is (= [196 246 176] (rgb drawn 395 96)))
    (is (= [37 56 64] (rgb drawn 871 138)))))
