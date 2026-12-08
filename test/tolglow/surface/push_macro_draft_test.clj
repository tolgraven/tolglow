(ns tolglow.surface.push-macro-draft-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.composition :as composition]
            [tolglow.show :as show]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-macro-draft :as draft]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private pads
  "Three captured pads on the top row (Push rows count from the bottom)."
  {[0 7] {:channel 3 :note 92} [1 7] {:channel 3 :note 93} [2 7] {:channel 3 :note 94}})

(def ^:private layout
  (-> @#'capture/push-3-layout
      (assoc :pads pads)
      (update :buttons merge {:draft {:channel 4 :controller 40} :save {:channel 4 :controller 41}
                              :cancel {:channel 4 :controller 42} :grab {:channel 4 :controller 43}})))

(def ^:private editor {:button :draft :save-button :save :cancel-button :cancel :capture-button :grab})

(defn- model []
  ;; c0 sits on two pads, so one cue is reachable from two places.
  (-> (#'capture/model @#'capture/bank)
      (assoc-in [:registry :cues :c1] {:id :c1 :version 1 :effect-id :rig :name "Rig 2"})
      (assoc :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 7] :c0 [1 7] :c1 [2 7] :c0}}})))

(defn- press [controller] [[0xb4 controller 127] [0xb4 controller 0]])

(defn- tap [xy] (let [note (get-in pads [xy :note])] [[0x93 note 127] [0x83 note 0]]))

(defn- pad-leds [messages]
  (reduce (fn [acc [status note :as m]]
            (if (and (#{0x80 0x90} (bit-and status 0xf0)) (<= 92 note 94)) (assoc acc note m) acc))
          {} messages))

(defn- current [{:keys [runtime]}] (:model @(:state runtime)))

(defn- saved [h id] (mapv :cue-id (get-in (current h) [:compositions id :slots])))

(deftest a-pad-draft-saves-a-macro-without-playing-it
  (let [{:keys [input!] :as h} (#'capture/harness (model))
        runtime (:runtime h)]
    (try
      (let [device (#'capture/connect-3! h "push3" {:layout layout :macro-editor editor :vector-encoders nil})
            refresh! #(#'capture/refresh-3! h device)
            instances #(count (:instances (current h)))
            input-all! (fn [& groups] (apply input! "push3" (apply concat groups)))
            before (instances)]
        (refresh!)
        (#'capture/take-sent! h "push3")
        (input-all! (press 40) (tap [0 7]))
        (refresh!)
        (let [leds (pad-leds (#'capture/take-sent! h "push3"))]
          (is (= (peek (get leds 92)) (peek (get leds 94))) "Every pad of a drafted cue lights alike")
          (is (not= (peek (get leds 92)) (peek (get leds 93))) "An undrafted cue lights dim"))
        (is (= "push-macro-draft" (get-in (show/scene-draft runtime) [:draft :id])) "The Room auditions the draft")
        ;; c1 joins; the second c0 pad removes c0; tapping c0 again re-adds it last.
        (input-all! (tap [1 7]) (tap [2 7]) (tap [0 7]))
        (is (= before (instances)) "Draft taps never launch on the live show")
        (is (= 3 (get-in (show/scene-draft runtime) [:draft :revision])) "Each change restages the preview")
        (input-all! (press 41))
        (is (= [:c1 :c0] (saved h :push-macro-1)))
        (is (= "Push macro 1" (get-in (current h) [:compositions :push-macro-1 :name])))
        (is (= before (instances)) "Saving launches nothing")
        (is (nil? (show/scene-draft runtime)) "Closing ends the Room preview")
        (refresh!)
        ;; Live mode pads then show their cues in their own palette slots (#1439).
        (is (every? #(or (= 0x80 (first %)) (and (= 0x90 (first %)) (<= 1 (peek %) 64)))
                    (vals (pad-leds (#'capture/take-sent! h "push3"))))
            "Save closes the overlay: what it lit goes off or back to the cue the pad launches")
        (testing "closed, a pad goes to the cue page again"
          (input-all! (tap [1 7]))
          (is (< before (instances))))
        (testing "Capture takes the running cues with their values"
          (input-all! (press 40) (press 43) (press 41))
          (is (= [:c1] (saved h :push-macro-2)))
          (is (map? (get-in (current h) [:compositions :push-macro-2 :slots 0 :params]))))
        (testing "Cancel discards the draft"
          (input-all! (press 40) (tap [0 7]) (press 42) (press 40) (press 41))
          (is (nil? (get-in (current h) [:compositions :push-macro-3])) "Nothing left to save after Cancel")))
      (finally (show/stop! runtime)))))

(deftest pads-held-across-opening-stay-below-and-save-buttons-wait-for-the-overlay
  (let [seen (atom [])
        below {:input (fn [state event _ _] (swap! seen conj (select-keys event [:type :pressed?])) {:state state :commands []})
               :feedback (fn [state _ _] {:state state :midi [[0x90 92 5]]})}
        profile (draft/with-macro-draft below (assoc editor :layout layout :leds push-3/default-leds
                                                     :pad-message push-3/pad-message :button-message push-3/button-message
                                                     :pad-caches [::below [::nested :sent]]))
        model {:epoch 0 :show-id :s :pages {:main {:cells {[0 7] :c0 [1 7] :c1}}} :registry {:cues {:c0 {:id :c0} :c1 {:id :c1}}}}
        run (fn [state event] ((:input profile) state event model {}))
        step (fn [state event] (:state (run state event)))
        button (fn [id pressed?] {:type :button :control-id id :pressed? pressed?})
        pad (fn [xy pressed?] {:type :pad :control-id xy :pressed? pressed?})
        initial (assoc (:initial-state profile) :page-id :main :origin [0 0])]
    (is (= [] (:commands (run initial (button :save true)))) "Save does nothing while closed")
    (let [state (-> initial
                    (step (pad [0 7] true))       ; held below
                    (step (button :draft true))   ; open
                    (step (pad [0 7] false)))]    ; its release still goes below
      (is (= [{:type :pad :pressed? true} {:type :pad :pressed? false}] @seen))
      (is (= [] (get-in state [::draft/draft :slots])) "A held pad's release drafts nothing")
      (testing "the Room preview follows the open draft"
        (let [tapped (run state (pad [0 7] true))]
          (is (= [[:scene-draft/stage "push-macro-draft" [:c0]]]
                 (mapv (juxt :op :draft-id #(mapv :cue-id (:operations %))) (:commands tapped))))
          (is (= [:scene-draft/discard] (mapv :op (:commands (run (:state tapped) (button :draft true)))))
              "Closing discards it")
          (is (= [:scene-draft/discard] (mapv :op (:commands ((:stop profile) (:state tapped) model {} true))))
              "So does ending the session")))
      (let [drafted (-> state (step (pad [0 7] true)) (step (pad [0 7] false)))]
        (is (= [{:cue-id :c0 :params {}}] (get-in drafted [::draft/draft :slots])))
        (is (= [{:op :composition/save-draft :slots [{:cue-id :c0 :params {}}] :show-id :s :epoch 0}]
               (:commands (run drafted (button :save true)))))
        (testing "one save at a time; a refused save keeps the draft open, an accepted or pending one closes and clears it"
          (let [command {:op :composition/save-draft}
                saving (step drafted (button :save true))
                refused (:state ((:ack profile) saving command {:status :rejected}))
                accepted (:state ((:ack profile) saving command {:status :accepted :id :push-macro-1}))
                pending (:state ((:ack profile) saving command {:status :pending}))
                retapped (:state ((:ack profile) (step saving (pad [1 7] true)) command {:status :accepted}))]
            (is (= [] (:commands (run saving (button :save true)))) "A second Save waits for the receipt")
            (is (= [true 1] [(get-in refused [::draft/draft :open?]) (count (get-in refused [::draft/draft :slots]))]))
            (is (= 1 (count (:commands (run refused (button :save true))))) "A refused save can be retried")
            (is (= [false []] [(get-in accepted [::draft/draft :open?]) (get-in accepted [::draft/draft :slots])]))
            (is (= [false []] [(get-in pending [::draft/draft :open?]) (get-in pending [::draft/draft :slots])]))
            (is (= [:c0 :c1] (mapv :cue-id (get-in retapped [::draft/draft :slots]))) "A cue tapped after Save stays drafted")))
        (testing "open, the overlay drops pad LEDs from below; closing resets the caches it names"
          (let [{midi :midi s :state} ((:feedback profile) drafted model {})
                closed ((:feedback profile) (-> (step s (button :draft true)) (assoc ::below {:x 1} ::nested {:sent {:y 1}}))
                                            model {})]
            (is (not-any? #(= [0x90 92 5] %) midi))
            (is (= [{} {}] [(::below (:state closed)) (get-in (:state closed) [::nested :sent])]))))))))

(deftest the-display-lists-the-draft-and-a-touched-encoder-inspects-its-slot
  (let [seen (atom [])
        below {:input (fn [state event _ _] (swap! seen conj (:type event)) {:state state :commands []})
               :feedback (fn [state _ _] {:state state :display {:title "Tolglow"}})}
        profile (draft/with-macro-draft below (assoc editor :layout layout :leds push-3/default-leds :encoders [:e0 :e1]
                                                     :pad-message push-3/pad-message :button-message push-3/button-message
                                                     :pad-caches []))
        model {:epoch 0 :show-id :s :pages {:main {:cells {[0 7] :c0}}}
               :registry {:effects {:rig {:id :rig :params {:a {:type :number :name "Level"}}}}
                          :cues {:c0 {:id :c0 :name "Wash" :effect-id :rig :color [1 0 0]}}}}
        step (fn [state event] (:state ((:input profile) state event model {})))
        open (-> (:initial-state profile) (assoc :page-id :main :origin [0 0])
                 (step {:type :button :control-id :draft :pressed? true})
                 (assoc-in [::draft/draft :slots] [{:cue-id :c0 :params {:a 0.25}}]))
        shown (:display ((:feedback profile) open model {}))]
    (is (= {:layout :macro-draft :title "Macro draft" :count 1 :more 0 :preview? false
            :slots [{:index 0 :name "Wash" :color [1 0 0] :param-count 1 :touched? false}]}
           (:pad-overlay shown)))
    (is (= "Tolglow" (:title shown)) "The draft decorates the device's own view")
    (let [touched (step open {:type :encoder-touch :control-id :e0 :pressed? true})
          turned ((:input profile) touched {:type :encoder :control-id :e0 :delta 1} model {})]
      (is (= {:index 0 :name "Wash" :params [{:name "Level" :value 0.25}]}
             (get-in ((:feedback profile) touched model {}) [:display :pad-overlay :inspect])))
      (is (= [] (:commands turned)))
      (is (= [] @seen) "Open, the encoders reach nothing below")
      (testing "releasing another encoder keeps the inspected slot"
        (let [both (-> touched (step {:type :encoder-touch :control-id :e1 :pressed? true})
                       (step {:type :encoder-touch :control-id :e0 :pressed? false}))]
          (is (= 1 (get-in both [::draft/draft :touched])))))
      (testing "an encoder touch releases where it began"
        (reset! seen [])
        (let [held-below (-> (:initial-state profile)
                             (step {:type :encoder-touch :control-id :e0 :pressed? true})
                             (step {:type :button :control-id :draft :pressed? true})
                             (step {:type :encoder-touch :control-id :e0 :pressed? false}))]
          (is (= [:encoder-touch :encoder-touch] @seen))
          (reset! seen [])
          (-> held-below
              (step {:type :encoder-touch :control-id :e1 :pressed? true})
              (step {:type :button :control-id :draft :pressed? true})
              (step {:type :encoder :control-id :e1 :delta 1})
              (step {:type :encoder-touch :control-id :e1 :pressed? false}))
          (is (= [] @seen) "A touch begun in the draft keeps its turns and release after closing")))
      (reset! seen [])
      (let [closed (step touched {:type :button :control-id :draft :pressed? true})
            {:keys [display state]} ((:feedback profile) (assoc-in closed [::draft/draft :shown] (:display ((:feedback profile) touched model {})))
                                     model {})]
        (is (nil? (:pad-overlay display)) "Closing restores the plain view")
        (is (nil? (get-in state [::draft/draft :touched])))))))

(deftest save-draft-drops-deleted-cues-and-refuses-an-empty-result
  (let [model (assoc (#'capture/model @#'capture/bank) :compositions {:push-macro-1 {:id :push-macro-1}})
        result (composition/save-draft model {:slots [{:cue-id :c0 :params {:a 0.2 :gone 1}} {:cue-id :deleted}]})]
    (is (= :push-macro-2 (:id result)) "The first free ID")
    (is (= [:deleted] (:skipped result)))
    (is (= [{:cue-id :c0 :params {:a 0.2}}]
           (mapv #(select-keys % [:cue-id :params]) (get-in (:model result) [:compositions :push-macro-2 :slots]))))
    (is (thrown? clojure.lang.ExceptionInfo (composition/save-draft model {:slots [{:cue-id :deleted}]})))
    (is (thrown? clojure.lang.ExceptionInfo (composition/save-draft model {:slots "c0"})))))

(deftest the-macro-editor-refuses-buttons-it-cannot-own
  (doseq [options [{:macro-editor (assoc editor :save-button :draft)}
                   {:macro-editor (dissoc editor :cancel-button)}
                   {:macro-editor (assoc editor :button :not-captured)}
                   {:macro-editor (assoc editor :extra 1)}
                   {:macro-editor editor :step-editor {:button :grab :mute-button :hold}}
                   {:macro-editor editor :expression-mode :mpe}
                   {:macro-editor editor :cue-variation-pads? true}]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (push-3/validate-macro-editor! (merge {:layout layout :expression-mode :poly-aftertouch} options)))
        (pr-str options)))
  (is (= editor (push-3/validate-macro-editor! {:layout layout :expression-mode :poly-aftertouch :macro-editor editor}))))
