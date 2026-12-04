(ns tolglow.studio.timeline-model-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            [tolglow.studio.timeline-model :as model]
            [tolglow.transit :as transit]))

(def window {:bars 8 :past-beats 32.0 :future-beats 32.0 :from-beat 60.0 :to-beat 140.0})

(defn- close? [a b] (< (js/Math.abs (- a b)) 1e-9))

(deftest zoom-traverses-from-one-bar-through-256-phrases-and-back
  (let [meter {:beats-per-bar 4 :bars-per-phrase 4}
        steps [{:bars 1} {:bars 2} {:bars 4} {:bars 8} {:bars 16} {:bars 32}
               {:phrases 16} {:phrases 32} {:phrases 64} {:phrases 128} {:phrases 256}]]
    (doseq [[closer wider] (partition 2 1 steps)]
      (is (= wider (model/zoom closer meter :out)))
      (is (= closer (model/zoom wider meter :in))))
    (is (nil? (model/zoom (first steps) meter :in)))
    (is (nil? (model/zoom (peek steps) meter :out)))
    (is (= {:bars 4} (model/zoom {:bars 7} meter :in)))
    (is (= {:bars 8} (model/zoom {:bars 7} meter :out)))))

(deftest zoom-uses-the-current-meter-to-cross-between-bars-and-phrases
  (let [long {:beats-per-bar 3.5 :bars-per-phrase 8}
        short {:beats-per-bar 4 :bars-per-phrase 2}]
    (is (= {:phrases 8} (model/zoom {:bars 32} long :out)))
    (is (= {:bars 32} (model/zoom {:phrases 8} long :in)))
    (is (= {:bars 8} (model/zoom {:phrases 8} short :in)))
    (is (= {:bars 32} (model/zoom {:phrases 8} short :out)))
    (is (= {:phrases 32} (model/zoom {:bars 32} short :out)))
    (is (= {:bars 32} (model/zoom {:bars 16} nil :out)) "bar steps are available before the first sample")
    (is (nil? (model/zoom {:bars 32} nil :out)) "wait for the meter before crossing from bars into phrases")
    (is (nil? (model/zoom {:phrases 16} nil :in)) "wait before comparing a phrase window with the bar steps")))

(deftest now-is-at-the-centre-and-beats-map-linearly-to-pixels
  (let [scale (model/scale 960 window)]
    (is (= {:width 960 :ppb 15 :centre 480} scale))
    (is (= 600 (model/x scale 60.0 100.0)))
    (testing "the layer translation puts the playhead beat under the centre line"
      (is (= 480 (+ (model/x scale 60.0 100.0) (model/offset scale 60.0 100.0))))
      (is (= 495 (+ (model/x scale 60.0 101.0) (model/offset scale 60.0 100.0))) "one beat ahead is 15 px right of now"))
    (testing "an uneven window keeps now at its share of the width"
      (is (= {:width 900 :ppb 10 :centre 300} (model/scale 900 {:past-beats 30 :future-beats 60}))))
    (is (nil? (model/scale 0 window)))
    (is (nil? (model/scale 960 nil)))))

(deftest a-layer-transform-is-written-from-its-own-scale-and-origin
  (let [scale (model/scale 960 window)]
    (is (= "translate3d(-120.00px,0,0)" (model/translation scale 60.0 0 100.0)) "480 - 15 × 40")
    (is (= "translate3d(-600.00px,0,0)" (model/translation scale 60.0 480 100.0)) "a future half starts at the centre")
    (is (= "translate3d(-120.00px,0,0)" (model/translation scale 60.0 nil 100.0)))
    (testing "nothing to write without a playhead, scale or origin"
      (is (nil? (model/translation scale 60.0 0 nil)))
      (is (nil? (model/translation nil 60.0 0 100.0)))
      (is (nil? (model/translation scale nil 0 100.0))))))

(deftest layer-origin-is-stable-until-pixels-would-lose-precision
  (let [scale (model/scale 960 window)]
    (is (= 60.0 (model/origin nil window scale)))
    (is (= 60.0 (model/origin 60.0 (assoc window :from-beat 64.0) scale)) "scrolling does not move positioned elements")
    (is (= 60.0 (model/origin 60.0 (assoc window :from-beat 13000.0) scale)))
    (is (= 14000.0 (model/origin 60.0 (assoc window :from-beat 14000.0) scale)) "200,000 px away, rebase")))

(defn- sample [beat time-ms & {:as extra}]
  (merge {:beat beat :time-ms time-ms :playing? true :epoch 1} extra))

(deftest playhead-interpolates-between-committed-samples-and-never-runs-ahead
  (let [first-state (model/accept nil (sample 10.0 1000) 5000)]
    (testing "the first sample is shown as committed"
      (is (= 10.0 (model/position first-state 5000) (model/position first-state 9000))))
    (let [second-state (model/accept first-state (sample 10.05 1025) 5030)]
      (testing "the next sample is approached in a straight line over one sample period"
        (is (= 10.0 (model/position second-state 5030)))
        (is (close? 10.02 (model/position second-state 5040)))
        (is (close? 10.05 (model/position second-state 5055))))
      (testing "with no newer sample the playhead holds the committed beat; it does not extrapolate"
        (is (= 10.05 (model/position second-state 6000))))
      (testing "an early arrival continues from the displayed beat, without a jump"
        (let [third-state (model/accept second-state (sample 10.1 1050) 5045)]
          (is (close? 10.03 (model/position third-state 5045)))
          (is (close? 10.1 (model/position third-state 5070)))
          (is (apply <= (map #(model/position third-state %) (range 5045 5080 5))))))
      (testing "a repeated sample changes nothing"
        (is (= second-state (model/accept second-state (sample 10.05 1025) 5050))))
      (testing "a seek, a loop, a pause, a new show epoch and a long gap all snap"
        (doseq [[label next-sample] {"loop" (sample 2.0 1050)
                                     "seek" (sample 90.0 1050)
                                     "pause" (sample 10.06 1050 :playing? false)
                                     "epoch" (sample 10.1 1050 :epoch 2)
                                     "gap" (sample 11.0 1500)}]
          (let [state (model/accept second-state next-sample 5060)]
            (is (= (:beat next-sample) (model/position state 5060) (model/position state 5061)) label))))
      (testing "resuming from a pause does not sweep across the stopped interval"
        (let [paused (model/accept second-state (sample 10.06 1050 :playing? false) 5060)
              resumed (model/accept paused (sample 10.11 1075) 5085)]
          (is (= 10.11 (model/position resumed 5085))))))
    (is (nil? (model/position nil 0)))
    (is (nil? (model/accept nil {:time-ms 5} 0)))))

(deftest transport-transitions-at-the-same-beat-and-timestamp
  (let [initial (model/accept nil (sample 10 1000) 5000)
        moving-sample (sample 10.4 1200)
        moving (model/accept initial moving-sample 5200)]
    (is (close? 10.1 (model/position moving 5250)))
    (is (identical? moving (model/accept moving moving-sample 5250)))
    (doseq [changed [(assoc moving-sample :playing? false)
                     (assoc moving-sample :epoch 2)]]
      (let [next (model/accept moving changed 5250)]
        (is (= changed (:sample next)))
        (is (= 10.4 (model/position next 5250) (model/position next 5300)))))
    (let [stopped (model/accept moving (assoc moving-sample :playing? false) 5250)
          resumed (model/accept stopped moving-sample 5260)]
      (is (= moving-sample (:sample resumed)))
      (is (= 10.4 (model/position resumed 5260))))))

(deftest grid-density-follows-pixel-spacing
  (let [lines [{:beat 60.0 :kind :bar :bar 15} {:beat 61.0 :kind :beat} {:beat 62.0 :kind :beat}
               {:beat 63.0 :kind :beat} {:beat 64.0 :kind :phrase :bar 16 :phrase 4}]
        meter {:beats-per-bar 4 :bars-per-phrase 4}
        marks (fn [ppb] (model/grid-marks lines {:ppb ppb} meter))]
    (testing "wide enough: every beat, labelled bars and phrases"
      (is (= [[:bar true] [:beat nil] [:beat nil] [:beat nil] [:phrase true]] (mapv (juxt :kind :label?) (marks 15))))
      (is (true? (:phrase-label? (last (marks 15))))))
    (testing "zoomed out: beats go first, then bar labels, then bars"
      (is (= [:bar :phrase] (mapv :kind (marks 6))))
      (is (= [false true] (mapv :label? (marks 6))))
      (is (= [:phrase] (mapv :kind (marks 1.5))))
      (is (true? (:phrase-label? (first (marks 1.5))))))))

(deftest phrase-guide-and-label-strides-stay-anchored-across-the-window
  (let [meter {:beats-per-bar 3.5 :bars-per-phrase 2}
        marks (fn [from to source-stride]
                (-> (for [phrase (range from to) :when (zero? (mod phrase source-stride))]
                      {:kind :phrase :phrase phrase :bar (* 2 phrase) :beat (* 7 phrase)})
                    (model/grid-marks {:ppb (/ 1 7)} meter)))
        all (marks -200 201 1)
        sparse (marks -199 210 16)]
    (is (= (range -200 201 8) (map :phrase all)))
    (is (= [-192 -128 -64 0 64 128 192] (map :phrase (filter :label? all))))
    (is (= [-128 0 128] (map :phrase (filter :phrase-label? all))))
    (is (= (range -192 210 16) (map :phrase sparse)))
    (is (= (filter :label? all) (filter :label? sparse)))))

(deftest exact-transport-meter-spaces-ruler-marks-after-transit
  (let [meter (transit/decode
               "[\"^ \",\"~:beats-per-bar\",[\"~#tolglow/ratio.v1\",[\"7\",\"2\"]],\"~:bars-per-phrase\",3]")
        lines (mapv (fn [phrase]
                      {:beat (* 10.5 phrase) :kind :phrase :bar (* 3 phrase) :phrase phrase})
                    (range 248 273))
        marks (model/grid-marks lines {:ppb (/ 4 10.5)} meter)]
    (is (transit/fraction? (:beats-per-bar meter)))
    (is (= (range 248 273 2) (map :phrase marks)))
    (is (= [256 272] (map :phrase (filter :label? marks))))
    (is (= [256] (map :phrase (filter :phrase-label? marks))))
    (is (= {:phrases 256} (model/zoom {:phrases 128} meter :out)))
    (is (= {:phrases 128} (model/zoom {:phrases 256} meter :in)))))

(deftest events-are-touch-targets-centred-on-their-beat
  (let [scale (model/scale 960 window)
        box (model/event-box scale 60.0 {:event-id "drop" :key "pending/drop/0" :beat 100.0 :title "Drop"})]
    (is (= 600 (:centre box)))
    (is (= 578 (:left box)))
    (is (= 44 (- (+ (:left box) model/target) (:left box))))
    (is (close? (+ 622 8 (* 6.2 4)) (:right box)) "room for the caption follows the icon")
    (is (= 110 (model/caption-width (apply str (repeat 80 "x")))) "long captions are capped")
    (is (= 0 (model/caption-width nil)))))

(deftest ramps-span-start-to-end-and-are-never-smaller-than-a-touch-target
  (let [scale (model/scale 960 window)
        ramp {:event-id "swell" :key "swell/x/96" :start-beat 96.0 :end-beat 112.0 :state :running}]
    (is (= [540 780 240] ((juxt :left :right :span) (model/ramp-box scale 60.0 ramp))))
    (testing "a quarter-beat ramp is still a 44 px target, and its drawn span stays true"
      (is (= [540 584 3.75] ((juxt :left :right :span) (model/ramp-box scale 60.0 (assoc ramp :end-beat 96.25))))))
    (testing "a stopped ramp ends where it was cancelled"
      (is (= [540 660 120 0.5] ((juxt :left :right :span :shape-progress)
                                (model/ramp-box scale 60.0 (assoc ramp :state :cancelled :stopped-beat 104.0))))))
    (testing "a missing stop uses the planned span, and stops outside it are clamped"
      (let [stopped (assoc ramp :state :cancelled)
            progress (fn [item] (:shape-progress (model/ramp-box scale 60.0 item)))]
        (is (= 0 (progress (assoc stopped :stopped-beat 90))))
        (is (= 1 (progress (assoc stopped :stopped-beat 120))))
        (is (= 1 (progress stopped)))
        (is (= 0 (progress (assoc ramp :end-beat 96))))
        (is (nil? (model/ramp-box scale 60.0 (dissoc ramp :start-beat))))))))

(defn- box [id left right & {:as extra}]
  (merge {:event-id id :key id :left left :right right} extra))

(deftest overlapping-items-stack-into-lines-and-keep-them
  (let [{:keys [items lines assignment]} (model/stack [(box "a" 0 100) (box "b" 50 150) (box "c" 120 220) (box "d" 300 400)])]
    (is (= {"a" 0 "b" 1 "c" 0 "d" 0} (into {} (map (juxt :event-id :line)) items)))
    (is (= 2 lines))
    (testing "when a leaves the window, b stays on its line instead of jumping up"
      (let [later (model/stack [(box "b" 50 150) (box "c" 120 220) (box "e" 60 90)] assignment 2)]
        (is (= {"b" 1 "c" 0 "e" 0} (into {} (map (juxt :event-id :line)) (:items later))))
        (is (= 2 (:lines later)))))
    (testing "an event keeps its line when it fires, although its key changes"
      (let [fired (model/stack [(box "b" 50 150 :key "fired/b/12.5")] assignment 2)]
        (is (= 1 (:line (first (:items fired)))))))
    (testing "a scheduled ramp keeps its line when it starts and gains a destination"
      (let [planned (model/stack [(box "a" 0 100) (box "swell" 50 400)])
            started (model/stack [(box "swell" 50 400 :destination {:target :master})] (:assignment planned) 2)]
        (is (= 1 (:line (first (:items started))))))))
  (testing "an item that moved onto an occupied line gives it up; the one already there stays"
    (let [{:keys [items]} (model/stack [(box "stays" 100 200) (box "moved" 150 250)] {"stays" 0 "moved" 0} 2)]
      (is (= {"stays" 0 "moved" 1} (into {} (map (juxt :event-id :line)) items)))))
  (testing "a new item takes the lowest line free of retained neighbours on both sides"
    (let [{:keys [items]} (model/stack [(box "old" 200 300) (box "new" 150 250)] {"old" 0} 2)]
      (is (= {"old" 0 "new" 1} (into {} (map (juxt :event-id :line)) items)))))
  (testing "when every line is taken, an event drops its caption and shortens a neighbour's rather than overlap"
    (let [event (fn [id left] (box id left (+ left 44 100) :kind :event :caption 100))
          full (map #(event (str "e" %) (* 10 %)) (range model/max-lines))
          {:keys [items lines]} (model/stack (conj (vec full) (event "late" 110)))
          by-id (into {} (map (juxt :event-id identity)) items)
          late (by-id "late")
          neighbour (some #(when (and (not= late %) (= (:line late) (:line %))) %) items)]
      (is (= model/max-lines lines))
      (is (= {:caption 0 :compact? true :right 154} (select-keys late [:caption :compact? :right])))
      (is (= {:event-id "e0" :right 108 :caption 64} (select-keys neighbour [:event-id :right :caption]))
          "the first line's caption now ends before the late event")
      (is (not-any? (fn [[a b]] (and (= (:line a) (:line b)) (< (:left a) (:right b)) (< (:left b) (:right a))))
                    (for [a items b items :when (not= a b)] [a b]))
          "nothing overlaps")
      (is (every? #(= 100 (:caption %)) (remove #(#{"late" "e0"} (:event-id %)) items)) "other captions are untouched")))
  (testing "a ramp that finds no free line sits over a caption too"
    (let [event (fn [id left] (box id left (+ left 44 100) :kind :event :caption 100))
          {:keys [items]} (model/stack (conj (mapv #(event (str "e" %) (* 10 %)) (range model/max-lines))
                                             (box "ramp" 120 164 :kind :ramp)))
          ramp (some #(when (= "ramp" (:event-id %)) %) items)]
      (is (= [0 120 164] ((juxt :line :left :right) ramp)))
      (is (= 74 (:caption (some #(when (= "e0" (:event-id %)) %) items))))))
  (testing "a pile-up is capped at the last line rather than growing without bound"
    (let [{:keys [lines items]} (model/stack (map #(box (str "e" %) 0 100) (range 12)))]
      (is (= model/max-lines lines))
      (is (= 7 (count (filter #(= (dec model/max-lines) (:line %)) items))))))
  (is (= {:items [] :lines 0 :assignment {}} (model/stack []))))

(deftest overview-overflow-groups-only-overlapping-items-on-the-last-line
  (let [row (dec model/max-lines)
        ramp (box "ramp" -90 65 :kind :ramp :line row)
        upper (box "upper" 0 44 :kind :event :line 4)
        first-event (box "first" 20 64 :kind :event :line row)
        chained (box "chained" 60 104 :kind :event :line row)
        separate (box "separate" 104 148 :kind :event :line row)
        later (box "later" 190 234 :kind :event :line row)
        last-event (box "last" 220 270 :kind :event :line row)
        [unaffected first-group adjacent second-group]
        (model/group-overflow [ramp upper first-event chained separate later last-event] 15)]
    (is (false? (model/overview? {:bars 32})))
    (is (true? (model/overview? {:bars 64 :phrases 16})))
    (is (= upper unaffected))
    (is (= separate adjacent) "touching bounds do not overlap")
    (is (= [:overflow "overflow/ramp" row 15 59] ((juxt :kind :key :line :left :right) first-group)))
    (is (= [ramp first-event chained] (:items first-group)) "overlap chains stay together")
    (is (= [later last-event] (:items second-group)))
    (is (= [190 234] ((juxt :left :right) second-group)))))

(deftest ramp-curves-are-drawn-from-the-projected-easing-samples
  (let [shape [0 0.125 0.5 0.875 1]
        points (fn [shape falling?] (:points (model/curve-path shape falling? 1 nil)))]
    (is (= "0,1.0000 1,0.8750 2,0.5000 3,0.1250 4,0.0000" (points shape false)))
    (is (= "0,0.0000 1,0.1250 2,0.5000 3,0.8750 4,1.0000" (points shape true))
        "a falling ramp is the same curve mirrored")
    (is (str/includes? (points [0 1.4 1] false) "1,-0.1000") "spring overshoot is kept, clipped to the box")
    (is (nil? (points nil false)))
    (is (nil? (points [0 nil 1] false))))
  (is (true? (model/falling? {:from 0.8 :to 0.2})))
  (is (false? (model/falling? {:from 0.2 :to 0.8})))
  (is (false? (model/falling? {:from [1 0 0] :to [0 1 0]})) "colours have no direction; the curve rises"))

(deftest cancelled-ramp-curves-end-at-the-elapsed-progress-and-level
  (is (= {:end-x 1 :points "0,1.0000 1,0.7500"}
         (model/curve-path [0 0.25 0.5 0.75 1] false 0.25 nil)))
  (let [shape [0 0.0625 0.25 0.5625 1]]
    (is (= {:end-x 1.5 :points "0,1.0000 1,0.9375 1.5,0.8438"}
           (model/curve-path shape false 0.375 nil)) "older history interpolates between the projected samples")
    (is (= {:end-x 1.5 :points "0,0.0000 1,0.0625 1.5,0.1406"}
           (model/curve-path shape true 0.375 0.140625)) "the owner can supply an exact stop level between samples")
    (is (nil? (model/curve-path shape false 0 0)))))

(deftest sections-and-audio-columns-map-to-screen-pixels
  (let [scale (model/scale 960 window)]
    (testing "a closed section spans its beats; an open one runs to the window edge for the past layer to clip"
      (is (= {:left 60 :width 240} (model/section-box scale 60.0 {:start-beat 64.0 :end-beat 80.0} window)))
      (is (= {:left 300 :width 900} (model/section-box scale 60.0 {:start-beat 80.0 :open? true} window))))
    (testing "an audio column is placed relative to the playhead, with its measured extrema"
      (is (= [450 15 21 40] (model/column-rect [98.0 99.0 -0.5 0.5 0.2 0.1 0.1 0.1] 100.0 scale 82))
          "half scale is half the lane, centred on its middle line")
      (is (= [465 15 1 80] (model/column-rect [99.0 100.0 -1.0 1.0 0.5 0 0 0] 100.0 scale 82)) "full scale fills the lane")
      (is (= [472.5 7.5 41 1] (model/column-rect [98.0 99.0 0.0 0.0 0 0 0 0] 98.5 scale 82))
          "audio is never drawn right of now, and silence is one pixel high")
      (is (nil? (model/column-rect [100.5 101.0 -0.5 0.5 0 0 0 0] 100.0 scale 82)) "a column ahead of the playhead waits")
      (is (nil? (model/column-rect [10.0 11.0 -0.5 0.5 0 0 0 0] 100.0 scale 82)) "left of the lane"))))

(deftest details-read-back-the-projection-in-the-schedulers-coordinates
  (let [pending {:kind :event :event-id "drop" :title "Drop" :state :pending :op :cue/launch :category :cue
                 :position {:bar 64 :beat 2.0 :phrase 16} :due-beat 258.0 :select {:ids [:wash] :pick :first}
                 :source {:adapter :agent :session-id "run-7"} :cancellable? true}
        ramp {:kind :ramp :event-id "swell" :title "Swell" :state :running :op :param/ramp :category :ramp
              :start-position {:bar 64 :beat 0.0} :end-position {:bar 72 :beat 0.0} :unit :beats
              :destination {:target :param :instance-id "1:3" :param :level} :from 0.2 :to 0.8
              :over {:bars 8} :curve :ease-in-out :source {:adapter :agent :session-id "run-7"} :cancellable? true}
        stopped (assoc ramp :state :cancelled :stopped-beat 270.5 :reason :human-override :cancellable? false
                       :by {:op :gesture/begin :source {:adapter :push-3}})]
    (is (= [["Action" "cue/launch"] ["Due" "bar 64 · beat 2"] ["Target" "wash (first)"] ["Posted by" "agent · run-7"]]
           (model/details pending)))
    (is (= [["Action" "param/ramp"] ["Span" "bar 64 · beat 0 → bar 72 · beat 0"] ["Target" "1:3 / level"]
            ["Value" "0.2 → 0.8"] ["Over" "8 bars · ease-in-out"] ["Posted by" "agent · run-7"]]
           (model/details ramp)))
    (is (= [["Stopped" "beat 270.5"] ["Reason" "human-override by push-3"]]
           (filterv #(#{"Stopped" "Reason"} (first %)) (model/details stopped))))
    (is (= ["At" "bar 0 · beat 3.5"]
           (second (model/details (assoc pending :state :fired :position {:bar 0 :beat 3.5} :at-beat 3.5 :due-beat 3.5)))))
    (is (some #{["Was due" "beat 3"]}
              (model/details (assoc pending :state :fired :position {:bar 0 :beat 3.25} :at-beat 3.25 :due-beat 3.0))))
    (is (some #{["Was due" "beat 3"]}
              (model/details (assoc pending :state :fired :position {:bar 0 :beat 1.25} :at-beat -2.75 :due-beat -3.0
                                    :posted-due-beat 3.0)))
        "after a loop, the details name the beat the event was posted for")
    (is (some #{["Message" "No current target matches"]}
              (model/details (assoc pending :state :rejected :message "No current target matches"))))
    (let [timed (model/details (assoc ramp :unit :ms :remaining-ms 1500 :start-position {:bar 0 :beat 1.0}
                                      :end-position {:bar 1 :beat 1.0}))]
      (is (some #{["Span" "bar 0 · beat 1 → bar 1 · beat 1 (milliseconds, at this tempo)"]} timed))
      (is (some #{["Ends in" "1.5 s"]} timed) "a millisecond ramp ends on the owner's clock, not on a beat"))
    (testing "accessible names say what, which state and where"
      (is (= "Drop, cue, scheduled, bar 64 · beat 2" (model/item-label pending)))
      (is (= "Swell, ramp, running, bar 64 · beat 0" (model/item-label ramp))))
    (testing "only cancellable items offer an action, named for what it does"
      (is (= "Cancel event" (model/action-label pending)))
      (is (= "Stop ramp" (model/action-label ramp)))
      (is (= "Cancel event" (model/action-label (assoc ramp :state :pending))))
      (is (nil? (model/action-label stopped)))
      (is (nil? (model/action-label (assoc pending :cancellable? false)))))))

(deftest recording-columns-are-clipped-on-the-future-half
  (let [grid {:origin-beat 0 :beats-per-bin 1 :from-beat 10.2 :to-beat 12.4}
        scale {:ppb 10 :centre 50 :width 100}
        box #(model/recording-rect % [-1 1 0.3 0.2 0.1 0.0] grid 10.5 scale 42)]
    (is (= [50 5 1 40] (box 10)))
    (is (= [55 10 1 40] (box 11)))
    (is (< (js/Math.abs (- 4 (second (box 12)))) 0.00001))
    (is (nil? (box 13)))))
