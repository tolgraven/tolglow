(ns tolglow.surface.push-steps-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-steps :as steps]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private pads
  "Three captured pads on the top row (Push rows count from the bottom)."
  {[0 7] {:channel 3 :note 92} [1 7] {:channel 3 :note 93} [2 7] {:channel 3 :note 94}})

(def ^:private layout
  (-> @#'capture/push-3-layout
      (assoc :pads pads)
      (update :buttons merge {:steps {:channel 4 :controller 30} :hold {:channel 4 :controller 31}
                              :page-prev {:channel 4 :controller 32} :page-next {:channel 4 :controller 33}
                              :copy {:channel 4 :controller 34} :delete {:channel 4 :controller 35}})
      (assoc-in [:encoders :length] {:channel 0 :controller 79})))

(def ^:private editor {:button :steps :mute-button :hold :page-buttons [:page-prev :page-next]})

(defn- press [controller] [[0xb4 controller 127] [0xb4 controller 0]])

(defn- pad [xy pressed?] [(if pressed? 0x93 0x83) (get-in pads [xy :note]) (if pressed? 127 0)])

(defn- submit-type! [{:keys [runtime owner!]} type payload]
  (owner! #(deref (show/submit! runtime type payload) 1000 ::timeout)))

(defn- slots [{:keys [runtime]}]
  (let [model (:model @(:state runtime))]
    {:saved (mapv (juxt :id :muted?) (get-in model [:compositions :chase :slots]))
     :live (mapv (juxt :id :muted?) (get-in model [:composition-runs :chase :definition :slots]))}))

(defn- pad-leds
  "The last message sent to each captured pad note."
  [messages]
  (reduce (fn [acc [status note :as m]]
            (if (and (#{0x80 0x90 0x99} (bit-and status 0xf9)) (<= 92 note 94)) (assoc acc note m) acc))
          {} messages))

(deftest the-step-overlay-mutes-steps-live-pages-and-never-launches
  (let [{:keys [runtime input!] :as h} (#'capture/harness)]
    (try
      (is (= :accepted (:status (submit-type! h :composition
                                              {:id :chase :mode :sequence :loop :loop :timebase :ms
                                               :slots (vec (for [id [:a :b :c :d]] {:id id :cue-id :c0 :duration-ms 100000}))}))))
      (is (= :accepted (:status (submit-type! h :composition-run {:id :chase}))))
      (let [device (#'capture/connect-3! h "push3" {:layout layout :step-editor editor :vector-encoders nil})
            refresh! #(#'capture/refresh-3! h device)
            instances #(count (get-in @(:state runtime) [:model :instances]))
            _ (refresh!)
            _ (#'capture/take-sent! h "push3")
            _ (apply input! "push3" (press 30))
            _ (refresh!)
            opened (pad-leds (#'capture/take-sent! h "push3"))
            launched (instances)]
        (is (= #{92 93 94} (set (keys opened))) "Each captured pad shows a step")
        (is (= 0x99 (first (get opened 92))) "The playing step pulses")
        (is (= 0x90 (first (get opened 93))))
        ;; Hold Mute and tap step b.
        (input! "push3" [0xb4 31 127] (pad [1 7] true) (pad [1 7] false) [0xb4 31 0])
        (is (= {:saved [[:a nil] [:b true] [:c nil] [:d nil]] :live [[:a nil] [:b true] [:c nil] [:d nil]]} (slots h)))
        (refresh!)
        (is (= 127 (peek (get (pad-leds (#'capture/take-sent! h "push3")) 93))) "A muted step lights red")
        ;; A tap without Mute neither edits nor launches.
        (input! "push3" (pad [2 7] true) (pad [2 7] false))
        (is (= launched (instances)))
        (is (= [:c nil] (get-in (slots h) [:saved 2])))
        ;; Page forward: step d on the first pad; the last page stops paging.
        (apply input! "push3" (concat (press 33) (press 33)))
        (refresh!)
        (let [leds (pad-leds (#'capture/take-sent! h "push3"))]
          (is (= 0x90 (first (get leds 92))) "Step d")
          (is (= [0x80 0x80] [(first (get leds 93)) (first (get leds 94))]) "No steps beyond d"))
        (input! "push3" [0xb4 31 127] (pad [0 7] true) (pad [0 7] false) [0xb4 31 0])
        (is (= [:d true] (get-in (slots h) [:saved 3])))
        ;; A pad names the step it last showed: once that step is gone a tap does nothing.
        (is (= :accepted (:status (submit-type! h :composition-step {:id :chase :op :delete :step-id :d}))))
        (input! "push3" [0xb4 31 127] (pad [0 7] true) (pad [0 7] false) [0xb4 31 0])
        (is (= [[:a nil] [:b true] [:c nil]] (:saved (slots h))))
        ;; Closing turns off only what the overlay lit.
        (apply input! "push3" (press 30))
        (refresh!)
        (is (every? #(= 0x80 (first %)) (vals (pad-leds (#'capture/take-sent! h "push3"))))))
      (finally (show/stop! runtime)))))

(deftest holding-copy-duplicates-a-step-or-pastes-it-after-another
  (let [{:keys [runtime input!] :as h} (#'capture/harness)]
    (try
      (is (= :accepted (:status (submit-type! h :composition
                                              {:id :chase :mode :sequence :loop :loop :timebase :ms
                                               :slots (vec (for [id [:a :b :c]] {:id id :cue-id :c0 :duration-ms 100000}))}))))
      (is (= :accepted (:status (submit-type! h :composition-run {:id :chase}))))
      (let [device (#'capture/connect-3! h "push3" {:layout layout :step-editor (assoc editor :copy-button :copy)
                                                    :vector-encoders nil})
            refresh! #(#'capture/refresh-3! h device)
            ids #(mapv first (:saved (slots h)))]
        (refresh!)
        (apply input! "push3" (press 30))
        (refresh!)
        ;; Hold Copy, tap a, release: a duplicate right after a.
        (input! "push3" [0xb4 34 127] (pad [0 7] true) (pad [0 7] false))
        (refresh!)
        (is (= 122 (peek (get (pad-leds (#'capture/take-sent! h "push3")) 92))) "The source lights white")
        (input! "push3" [0xb4 34 0])
        (is (= [:a "step-3" :b :c] (ids)))
        (is (= [:a "step-3" :b :c] (mapv first (:live (slots h)))) "The running sequence takes it too")
        (refresh!)
        ;; Hold Copy, tap a then b: a copy of a after b, and the release adds nothing more.
        (input! "push3" [0xb4 34 127] (pad [0 7] true) (pad [0 7] false) (pad [2 7] true) (pad [2 7] false) [0xb4 34 0])
        (is (= [:a "step-3" :b "step-4" :c] (ids))))
      (finally (show/stop! runtime)))))

(deftest a-copy-stays-in-the-sequence-it-was-picked-from
  (let [profile (steps/with-step-overlay {} (assoc editor :copy-button :copy :layout layout :leds push-3/default-leds
                                                   :pad-message push-3/pad-message :button-message push-3/button-message
                                                   :viewport-position push-3/viewport-position :pad-caches []))
        model {:epoch 0 :compositions {:chase {:id :chase :mode :sequence :slots [{:id :a :cue-id :c0}]}
                                       :other {:id :other :mode :sequence :slots [{:id :a :cue-id :c0}]}}}
        run (fn [state event] ((:input profile) state event model {}))
        step (fn [state event] (:state (run state event)))
        state (-> (:initial-state profile)
                  (update ::steps/steps assoc :open? true :sequence-id :chase :pads {[0 7] :a})
                  (step {:type :button :control-id :copy :pressed? true})
                  (step {:type :pad :control-id [0 7] :pressed? true})
                  (step {:type :pad :control-id [0 7] :pressed? false})
                  ;; Another run became the target meanwhile.
                  (assoc-in [::steps/steps :sequence-id] :other))]
    (is (= [] (:commands (run state {:type :button :control-id :copy :pressed? false}))) "No duplicate into the other sequence")
    (is (= [] (:commands (run state {:type :pad :control-id [0 7] :pressed? true}))) "No paste into it either")
    (is (= [{:op :composition/step :id :chase :step-op :copy :step-id :a :epoch 0}]
           (:commands (run (assoc-in state [::steps/steps :sequence-id] :chase) {:type :button :control-id :copy :pressed? false}))))))

(deftest a-plain-tap-picks-the-step-the-display-shows
  (let [profile (steps/with-step-overlay {:feedback (fn [state _ _] {:state state :display {:title "Tolglow"}})}
                                         (assoc editor :sequence-id :chase :layout layout :leds push-3/default-leds
                                                :pad-message push-3/pad-message :button-message push-3/button-message
                                                :viewport-position push-3/viewport-position :pad-caches []))
        model {:epoch 0
               :registry {:effects {:rig {:id :rig :params {:level {:type :number :name "Level"}}}}
                          :cues {:c0 {:id :c0 :name "Wash" :effect-id :rig}}}
               :compositions {:chase {:id :chase :name "Chase" :mode :sequence
                                      :slots [{:id :a :cue-id :c0 :duration {:beats 2} :params {:level 0.5}}
                                              {:id :b :kind :empty :duration-ms 1000 :muted? true}]}}}
        step (fn [state event] (:state ((:input profile) state event model {})))
        feedback (fn [state] ((:feedback profile) state model {}))
        opened (:state (feedback (step (:initial-state profile) {:type :button :control-id :steps :pressed? true})))
        overlay #(get-in (feedback %) [:display :pad-overlay])]
    (is (= {:layout :step-editor :title "Chase" :page 1 :pages 1 :count 2 :copy? false :delete? false :duration? false}
           (overlay opened)))
    (let [picked (step opened {:type :pad :control-id [0 7] :pressed? true})]
      (is (= {:index 0 :name "Wash" :duration "2 beats" :muted? false :playing? false
              :params [{:name "Level" :value 0.5 :set? true}]}
             (:selected (overlay picked))))
      (is (= {:index 1 :name "Empty step" :duration "1000 ms" :muted? true :playing? false :params []}
             (:selected (overlay (step picked {:type :pad :control-id [1 7] :pressed? true})))))
      (is (nil? (:selected (overlay (step picked {:type :pad :control-id [0 7] :pressed? true})))) "A second tap clears it")
      (is (nil? (:selected (overlay (assoc-in picked [::steps/steps :selected-sequence] :other))))
          "A pick from another sequence is not shown")
      (is (nil? (get-in (-> picked (step {:type :button :control-id :steps :pressed? true})) [::steps/steps :selected]))
          "Closing forgets the pick"))))

(deftest the-step-editor-refuses-buttons-it-cannot-own
  (doseq [options [{:step-editor (assoc editor :mute-button :steps)}
                   {:step-editor (assoc editor :button :not-captured)}
                   {:step-editor (assoc editor :page-buttons [:page-prev])}
                   {:step-editor (assoc editor :extra 1)}
                   {:step-editor (assoc editor :copy-button :hold)}
                   {:step-editor (assoc editor :delete-button :steps)}
                   {:step-editor (assoc editor :duration-encoder :not-captured)}
                   {:step-editor (assoc editor :duration-encoder :e0) :encoder-bindings {:e0 {:param :a}}}
                   {:step-editor editor :expression-mode :mpe}
                   {:step-editor editor :cue-variation-pads? true}]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (push-3/validate-step-editor! (merge {:layout layout :expression-mode :poly-aftertouch} options)))
        (pr-str options)))
  (is (= editor (push-3/validate-step-editor! {:layout layout :expression-mode :poly-aftertouch :step-editor editor}))))

(deftest pads-held-across-opening-or-closing-release-where-they-were-pressed
  (let [seen (atom [])
        below {:input (fn [state event _ _] (swap! seen conj (select-keys event [:type :pressed?])) {:state state :commands []})
               :feedback (fn [state _ _] {:state state :midi [[0x90 92 5]]})}
        profile (steps/with-step-overlay below (assoc editor :layout layout :leds push-3/default-leds
                                                      :pad-message push-3/pad-message :button-message push-3/button-message
                                                      :viewport-position push-3/viewport-position :pad-caches [::below]))
        model {:epoch 0 :compositions {:chase {:id :chase :mode :sequence :slots [{:id :a :cue-id :c0}]}}}
        step (fn [state event] (:state ((:input profile) state event model {})))
        button (fn [id pressed?] {:type :button :control-id id :pressed? pressed?})
        pad (fn [xy pressed?] {:type :pad :control-id xy :pressed? pressed?})
        state (-> (:initial-state profile)
                  (step (pad [0 7] true))          ; held below
                  (step (button :steps true))      ; open
                  (step (pad [0 7] false))         ; its release still goes below
                  (step (pad [1 7] true))          ; pressed in the overlay
                  (step (button :steps true))      ; close
                  (step (pad [1 7] false)))]       ; its release stays with the overlay
    (is (= [{:type :pad :pressed? true} {:type :pad :pressed? false}] @seen))
    (is (= {:down #{} :own #{} :foreign #{}} (get-in state [::steps/steps :takeover])))
    (reset! seen [])
    (let [reopened (-> (:initial-state profile)
                       (step (button :steps true)) (step (pad [0 7] true))   ; pressed in the overlay
                       (step (button :steps true)) (step (button :steps true)) ; closed and reopened while held
                       (step (pad [0 7] false)))]
      (is (= [] @seen) "Its release stays with the overlay")
      (is (= {:down #{} :own #{} :foreign #{}} (get-in reopened [::steps/steps :takeover]))))
    (is (nil? (steps/target (assoc-in model [:compositions :chase :mode] :macro) :chase)) "Only a saved sequence is offered")
    (testing "open, the overlay drops pad LEDs from below; closing resets the caches it names"
      (let [opened (step (assoc (:initial-state profile) ::below {:x 1}) (button :steps true))
            {midi :midi s :state} ((:feedback profile) opened {:epoch 0 :compositions {}} {})
            closed ((:feedback profile) (step (assoc s ::below {:x 1}) (button :steps true)) {:epoch 0} {})]
        (is (not-any? #(= [0x90 92 5] %) midi))
        (is (= {} (::below (:state closed))))))))

(deftest delete-removes-tapped-steps-and-the-duration-encoder-steps-through-note-values
  (let [{:keys [runtime input!] :as h} (#'capture/harness)]
    (try
      (is (= :accepted (:status (submit-type! h :composition
                                              {:id :chase :mode :sequence :loop :loop
                                               :slots (vec (for [id [:a :b :c]] {:id id :cue-id :c0 :duration {:beats 1}}))}))))
      (is (= :accepted (:status (submit-type! h :composition-run {:id :chase}))))
      (let [device (#'capture/connect-3! h "push3" {:layout layout :vector-encoders nil
                                                    :step-editor (assoc editor :delete-button :delete :duration-encoder :length)})
            refresh! #(#'capture/refresh-3! h device)
            model #(:model @(:state runtime))
            durations (fn [path] (mapv (juxt :id :duration) (get-in (model) path)))
            turn! (fn [detents] (input! "push3" [0xb0 79 (if (neg? detents) (+ 128 detents) detents)]))]
        (refresh!)
        (apply input! "push3" (press 30))
        (refresh!)
        (testing "with no step picked the encoder edits nothing"
          (turn! 1)
          (is (= [[:a {:beats 1}] [:b {:beats 1}] [:c {:beats 1}]] (durations [:compositions :chase :slots]))))
        (testing "a picked step lengthens one rung per detent, saved and live"
          (input! "push3" (pad [1 7] true) (pad [1 7] false))
          (turn! 1)
          (turn! 1)
          (is (= {:beats 2} (get-in (durations [:compositions :chase :slots]) [1 1])) "1 -> 3/2 -> 2 beats")
          (is (= {:beats 2} (get-in (durations [:composition-runs :chase :definition :slots]) [1 1])))
          (turn! -1)
          (turn! -1)
          (turn! -1)
          (is (= {:beats 3/4} (get-in (durations [:compositions :chase :slots]) [1 1]))))
        (testing "hold Delete and tap a step to delete it; the display drops the pick"
          (refresh!)
          (input! "push3" [0xb4 35 127] (pad [1 7] true) (pad [1 7] false) [0xb4 35 0])
          (is (= [:a :c] (mapv first (durations [:compositions :chase :slots]))))
          (is (= [:a :c] (mapv first (durations [:composition-runs :chase :definition :slots]))))
          (refresh!)
          (is (nil? (get-in (#'capture/view h "push3") [:pad-overlay :selected])))
          (turn! 1)
          (is (= [[:a {:beats 1}] [:c {:beats 1}]] (durations [:compositions :chase :slots])))))
      (finally (show/stop! runtime)))))

(deftest the-duration-ladder-moves-to-the-next-rung-each-way
  (is (= 3/2 (steps/next-duration 1 1)))
  (is (= 3/4 (steps/next-duration 1 -1)))
  (is (= 4 (steps/next-duration 7/2 1)) "Between rungs: the nearer rung on that side")
  (is (= 3 (steps/next-duration 7/2 -1)))
  (is (nil? (steps/next-duration 64 1)))
  (is (nil? (steps/next-duration 1/4 -5)))
  (is (= 3 (steps/next-duration 1 3)) "A fast turn moves one rung per detent")
  (is (= 64 (steps/next-duration 32 9)) "Stopping at the top")
  (is (= 1/4 (steps/next-duration 1 -9))))

(deftest delete-keeps-the-last-step-and-the-length-hint-needs-beats
  (let [profile (steps/with-step-overlay {:feedback (fn [state _ _] {:state state :display {:title "Tolglow"}})}
                                         (assoc editor :sequence-id :chase :delete-button :delete :duration-encoder :length
                                                :layout layout :leds push-3/default-leds
                                                :pad-message push-3/pad-message :button-message push-3/button-message
                                                :viewport-position push-3/viewport-position :pad-caches []))
        model (fn [slots] {:epoch 0 :compositions {:chase {:id :chase :mode :sequence :slots slots}}})
        run (fn [m state event] ((:input profile) state event m {}))
        picked (fn [m] (-> (:initial-state profile)
                           (#(:state (run m % {:type :button :control-id :steps :pressed? true})))
                           (#(:state ((:feedback profile) % m {})))
                           (#(:state (run m % {:type :pad :control-id [0 7] :pressed? true})))
                           (#(:state (run m % {:type :button :control-id :delete :pressed? true})))))
        only (model [{:id :a :cue-id :c0 :duration {:beats 1}}])
        result (run only (picked only) {:type :pad :control-id [0 7] :pressed? true})]
    (is (= [] (:commands result)) "No refused delete of the last step")
    (is (= :a (get-in result [:state ::steps/steps :selected])) "The pick stays")
    (let [hint (fn [m] (get-in ((:feedback profile) (picked m) m {}) [:display :pad-overlay :duration?]))]
      (is (true? (hint only)))
      (is (false? (hint (model [{:id :a :cue-id :c0 :duration-ms 500}]))) "No length hint for a millisecond sequence"))))

(deftest parameter-encoders-edit-the-picked-step-and-commit-on-release
  (let [{:keys [runtime input!] :as h} (#'capture/harness)
        level #(get-in (:model @(:state runtime)) (into [:compositions :chase :slots 1 :params] %&))
        live-level #(get-in (:model @(:state runtime)) [:composition-runs :chase :definition :slots 1 :params :a])
        instances #(count (get-in @(:state runtime) [:model :instances]))]
    (try
      (is (= :accepted (:status (submit-type! h :composition
                                              {:id :chase :mode :sequence :loop :loop
                                               :slots (vec (for [id [:a :b :c]] {:id id :cue-id :c0 :duration {:beats 1}}))}))))
      (is (= :accepted (:status (submit-type! h :composition-run {:id :chase}))))
      (let [device (#'capture/connect-3! h "push3" {:layout layout :vector-encoders nil :step-editor editor})
            refresh! #(#'capture/refresh-3! h device)
            view #(get-in (#'capture/view h "push3") [:pad-overlay :selected :params 0])]
        (refresh!)
        (apply input! "push3" (press 30))
        (refresh!)
        (let [launched (instances)]
          (testing "without a pick the encoders edit nothing, live or saved"
            (input! "push3" [0x90 0 127] [0xb0 71 5] [0x80 0 0])
            (is (nil? (level :a)))
            (is (= launched (instances))))
          (testing "a picked step's first column shows the turned value and commits on release"
            (input! "push3" (pad [1 7] true) (pad [1 7] false))
            (refresh!)
            (is (= {:name "a" :value 0.5 :set? false} (view)))
            (input! "push3" [0x90 0 127] [0xb0 71 3])
            (refresh!)
            (is (true? (:editing? (view))))
            (is (< 0.5 (:value (view))))
            (is (nil? (level :a)) "Nothing saved while the encoder is held")
            (input! "push3" [0x80 0 0])
            (is (= (:value (view)) (level :a)) "Let go: saved")
            (is (= (level :a) (live-level)) "and live")
            (is (= launched (instances)) "No live command launched anything"))))
      (finally (show/stop! runtime)))))

(deftest step-params-follow-the-effect-order-and-launch-values-win
  (let [model {:registry {:effects {:rig {:id :rig :param-order [:b :a]
                                          :params {:a {:type :number :default 0.1} :b {:type :number :default 0.2}
                                                   :c {:type :integer :default 3}}}}
                          :cues {:c0 {:id :c0 :effect-id :rig :params {:a 0.4}}}}}
        step {:id :s :cue-id :c0 :params {:b 0.6 :gone 1} :launch {:params {:c 5}}}]
    (is (= [[:b 0.6 true false] [:a 0.4 false false] [:c 5 false true] [:gone 1 true true]]
           (mapv (juxt :param :value :set? :locked?) (steps/step-params model step))))
    (is (= [] (steps/step-params model {:id :e :kind :empty})))))
