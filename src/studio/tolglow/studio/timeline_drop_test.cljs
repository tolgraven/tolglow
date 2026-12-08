(ns tolglow.studio.timeline-drop-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [tolglow.studio.events-test :refer [base first-command transition]]
            [tolglow.studio.timeline-drop :as drop]))

(def meter {:beats-per-bar 4 :bars-per-phrase 4})

;; 16 beats either side of now on a 640 px lane: 20 px per beat, now at 320 px.
(def scale {:ppb 20 :centre 320 :width 640})

(deftest snap-steps-follow-zoom
  (is (= 1 (drop/snap-unit 20 meter)) "Beats wide enough to aim at snap to a beat")
  (is (= 4 (drop/snap-unit 5 meter)) "Narrow beats snap to a bar")
  (is (= 16 (drop/snap-unit 1 meter)) "Narrow bars snap to a phrase"))

(deftest a-drop-ahead-of-now-snaps-to-the-nearest-step
  (let [{:keys [beat state position label]} (drop/target scale 20.0 meter 120 (+ 320 (* 20 5.4)))]
    (is (= :future state))
    (is (= 25 beat) "5.4 beats ahead of beat 20 rounds to beat 25")
    (is (= {:bar 6 :beat 1 :phrase 1} position))
    (is (= "bar 6 · beat 1 · in 1.3 bars" label))))

(deftest a-drop-just-ahead-of-now-skips-steps-inside-the-lead
  (testing "Rounding back to now would land in the past by the time the owner sees it"
    (let [{:keys [beat state]} (drop/target scale 20.5 meter 120 (+ 320 (* 20 0.6)))]
      (is (= :future state))
      (is (= 22 beat) "Beat 21 is inside the 0.7-beat lead from 20.5; the next beat is the earliest"))))

(deftest a-drop-behind-now-is-refused
  (let [{:keys [state label]} (drop/target scale 20.0 meter 120 (- 320 30))]
    (is (= :past state))
    (is (= "Past: drop ahead of now" label))))

(deftest a-target-can-pass-before-release
  (let [target (drop/target scale 20.0 meter 120 (+ 320 40))]
    (is (drop/still-future? target 20.0 120))
    (is (not (drop/still-future? target 21.5 120)) "The playhead caught up while the pointer was held")
    (is (not (drop/still-future? {:state :past :beat 30} 20.0 120)))))

(deftest a-press-becomes-a-drag-past-the-threshold
  (let [press {:pointer-type "mouse" :started-ms 0 :start-x 100 :start-y 100 :active? false}]
    (is (not (:active? (drop/step press 105 105 10))) "A small wobble is still a press")
    (is (:active? (drop/step press 100 120 10)))
    (testing "A touch that moves before its hold time is a scroll, for the rest of the press"
      (let [touch (assoc press :pointer-type "touch")
            scrolled (drop/step touch 100 140 (dec drop/touch-hold-ms))]
        (is (not (:active? scrolled)))
        (is (not (:active? (drop/step scrolled 100 200 1000))))))
    (testing "A touch held first drags"
      (is (:active? (drop/step (assoc press :pointer-type "touch") 100 140 drop/touch-hold-ms))))))

(deftest a-dragged-event-off-the-lanes-cancels
  (let [lanes {:left 0 :top 100 :right 640 :bottom 300}]
    (is (drop/within? lanes 10 150))
    (is (not (drop/outside? lanes 10 320)) "Just below the lanes is still near them")
    (is (drop/outside? lanes 10 340))))

(deftest a-dropped-cue-runs-for-its-own-length
  (is (= {:mode "one-shot" :duration {:bars 2}} (drop/cue-launch {:duration {:bars 2}} 120)))
  (is (= {:mode "one-shot" :duration {:beats 4}} (drop/cue-launch {:duration-ms 2000} 120)))
  (is (= {:mode "persistent"} (drop/cue-launch {} 120)) "A cue without a length runs until stopped")
  (is (= 8 (drop/cue-beats {:duration {:bars 2}} meter 120)))
  (is (nil? (drop/cue-beats {} meter 120))))

(deftest a-drop-posts-one-scheduled-launch-at-its-beat
  (let [{:keys [op fields]} (first-command (transition base [::drop/schedule-cue {:cue-id "ember" :label "Ember" :beat 24}]))]
    (is (= "schedule/post" op))
    (is (= {:events [{:op :cue/launch :cue-id "ember" :label "Ember" :at {:beat 24}
                      :launch {:mode "one-shot" :duration {:beats 4}}}]}
           fields))))

(deftest a-long-cue-name-is-cut-to-the-scheduler-label-limit
  (let [event (drop/schedule-cue-event {:cue-id "x" :label (apply str (repeat 200 "a")) :launch {} :beat 4})]
    (is (= 128 (count (:label event)))))
  (is (not (contains? (drop/schedule-cue-event {:cue-id "x" :label "" :launch {} :beat 4}) :label))))

(deftest moving-and-cancelling-use-the-scheduler-commands
  (is (= {:op "schedule/move" :fields {:event-id "drop" :at {:beat 32}}}
         (select-keys (first-command (transition base [::drop/move "drop" 32])) [:op :fields])))
  (is (= {:op "schedule/cancel" :fields {:event-ids ["drop"]}}
         (select-keys (first-command (transition base [::drop/cancel "drop"])) [:op :fields]))))

(deftest one-drag-at-a-time-follows-its-own-pointer
  (reset! drop/drag nil)
  (drop/begin! 7 {:kind :cue :cue-id "ember" :label "Ember"} 100 100)
  (is (not (drop/move! 8 100 200)) "Another pointer does not move this drag")
  (is (false? (drop/move! 7 104 100)))
  (is (true? (drop/move! 7 100 140)))
  (is (drop/active?))
  (drop/begin! 9 {:kind :cue :cue-id "moon" :label "Moon"} 300 300)
  (is (= 7 (:pointer-id @drop/drag)) "A second finger on another pad leaves the drag alone")
  (drop/cancel! 7)
  (is (nil? @drop/drag)))

(deftest a-dragged-event-moves-by-how-far-it-travels
  (reset! drop/drag nil)
  ;; Beat b is drawn at client x 100 + 320 + 20 (b - 20); the lanes start at x 100.
  (let [zone {:rect (constantly {:left 100 :top 0 :right 740 :bottom 200})
              :playhead (constantly [20.0 120])
              :x-of (fn [b] (+ 420 (* 20 (- b 20))))
              :resolve (fn [x] (drop/target scale 20.0 meter 120 (- x 100)))}]
    (drop/register-zone! zone)
    ;; The event at beat 26 is drawn at x 540; grab its caption 60 px to the right.
    (drop/begin! 3 {:kind :event :event-id "e" :beat 26} 600 100)
    (drop/move! 3 640 100)
    (is (= 28 (get-in @drop/drag [:target :beat])) "40 px of travel is two beats, not the grab offset as well")
    (drop/cancel! 3)
    (drop/unregister-zone! zone)))
