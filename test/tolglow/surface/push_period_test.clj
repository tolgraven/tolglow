(ns tolglow.surface.push-period-test
  (:require [afterglow.control.codecs.push-2 :as push-2-midi]
            [afterglow.control.devices.session :as session]
            [afterglow.control.display :as display]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push :as push]
            [tolglow.surface.push-2 :as push-2]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private fractional-pad [0 3])

(def ^:private whole-pad [3 6])

(def ^:private layout
  (-> @#'capture/push-3-layout
      (assoc :pads {fractional-pad {:channel 3 :note 12}
                    whole-pad {:channel 3 :note 13}})
      (assoc-in [:buttons :right] {:channel 4 :controller 23})
      (assoc-in [:buttons :note] {:channel 4 :controller 28})))

(def ^:private initial-binding
  {:type :lfo :waveform :saw :period {:beats 4} :from 0.1 :to 0.8})

(defn- binding! [{:keys [runtime owner!]} instance param binding]
  (owner! #(deref (show/submit! runtime :modulation-bind {:instance-id instance :param param :binding binding})
                  1000 ::timeout)))

(defn- current-binding [{:keys [runtime]} instance param]
  (get-in @(:state runtime) [:model :instances instance :parameter-bindings param :binding]))

(defn- connect! [{:keys [display] :as harness} device-family id settings]
  (case device-family
    :push-2 (#'capture/connect-2! harness id (merge {:cue-variations? true :active-cue-grid? true} settings))
    :push-3 (#'capture/connect-3!
             harness id
             (merge {:layout layout
                     :display (assoc (display id) :device :push-3 :input :view :presentation-receipts? true)
                     :cue-variation-pads? true
                     :button-bindings {:note :variation/cycle}}
                    settings))))

(defn- pad-message
  ([device-family position pressed?] (pad-message device-family layout position pressed?))
  ([device-family layout [x y :as position] pressed?]
   (case device-family
     :push-2 [(if pressed? 0x90 0x80) (push-2-midi/pad-note x y) (if pressed? 127 0)]
     :push-3 [(if pressed? 0x93 0x83) (get-in layout [:pads position :note]) (if pressed? 127 0)])))

(defn- button-messages [device-family]
  (case device-family
    :push-2 [[0xb0 90 127] [0xb0 90 0]]
    :push-3 [[0xb4 23 127] [0xb4 23 0]]))

(defn- pair! [emit! [down up]]
  (emit! down up))

(defn- present! [{:keys [settle! owner!] :as harness} device-family id]
  (case device-family
    :push-2 (settle! id)
    :push-3 (owner! #(display/presented! (#'capture/view harness id)))))

(defn- refresh! [harness device-family id device]
  (case device-family
    :push-2 (#'capture/refresh! harness id device)
    :push-3 (#'capture/refresh-3! harness device)))

(defn- prepared
  ([harness] (prepared harness initial-binding))
  ([harness binding]
   (let [instance (:instance-id (#'capture/submit! harness {:op :cue/launch :cue-id :c0 :launch {:mode :persistent}}))]
     (is (string? instance))
     (is (= :accepted (:status (binding! harness instance :a binding))))
     instance)))

(deftest native-period-picker-stages-and-applies-the-exact-shared-ratio
  (doseq [[device-family settings] [[:push-2 {}]
                                    [:push-3 {:expression-mode :poly-aftertouch}]
                                    [:push-3 {:expression-mode :mono-aftertouch}]]]
    (testing (str [device-family settings])
      (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
            id "period"
            emit! (partial input! id)
            period! #(pair! emit! (button-messages device-family))
            pad! (fn [position down?] (emit! (pad-message device-family position down?)))
            frame #(get (#'capture/view h id) :pad-overlay)
            present #(present! h device-family id)]
        (try
          (let [instance (prepared h)
                device (connect! h device-family id settings)
                original (current-binding h instance :a)
                current #(current-binding h instance :a)
                [press release] (button-messages device-family)]
            (refresh! h device-family id device)
            (period!)
            (is (nil? (frame)) "A button press alone cannot pick a parameter")
            (emit! [0x90 0 127])
            (period!)
            (is (= :waveform-period (:layout (frame))))
            (is (= [:cycles [:cycles] nil] ((juxt :mode :modes :next-mode) (frame))))
            (is (= "4 beats" (:current-period (frame))))
            (is (= ["1/4" "1/2" "1" "2" "3" "4" "6" "8"] (:cycles (frame))))
            (is (= (if (= :push-2 device-family) 64 2) (count (:cells (frame))))
                "Partial Push 3 captures leave the original matrix positions intact")
            (pad! fractional-pad true)
            (pad! fractional-pad false)
            (is (nil? (:pending-period (frame))) "The first frame has no presentation receipt")
            (present)
            (pad! fractional-pad true)
            (is (= "1/3 beats" (:pending-period (frame))))
            (is (= [fractional-pad] (into [] (comp (filter :selected?) (map :position)) (:cells (frame)))))
            (is (= original (current)) "Staging changes feedback only")
            (period!)
            (is (= original (current)) "Apply waits for the staged frame as well")
            (present)
            ;; A second encoder retains its normal edit path without moving the
            ;; LFO draft away from the originating hold.
            (emit! [0x90 1 127] [0xb0 72 1] [0x80 1 0])
            (is (< 0.5 (:b (#'capture/params h instance))))
            (emit! press press release)
            (tick!)
            (is (= (assoc original :period {:beats 1/3}) (current)))
            (is (= :accepted (:status (push/period-receipt device))))
            (pad! fractional-pad false)
            (is (empty? (get-in (session/snapshot device)
                                [:local (if (= :push-2 device-family) :pad-overlay-pressed :pad-overlay-pads)])))
            (refresh! h device-family id device)
            (present)
            (period!)
            (is (= "1/3 beats" (:current-period (frame))))
            (present)
            (pad! whole-pad true)
            (pad! whole-pad false)
            (present)
            (is (= "16 beats" (:pending-period (frame))))
            (emit! [0x80 0 0])
            (period!)
            (tick!)
            (is (= {:beats 1/3} (:period (current))) "Lift before Apply discards the draft")
            (refresh! h device-family id device)
            (present)
            (emit! [0x90 0 127])
            (period!)
            (present)
            (pad! whole-pad true)
            (pad! whole-pad false)
            (present)
            (period!)
            (tick!)
            (is (= (assoc original :period {:beats 16}) (current)))
            (is (= :accepted (:status (push/period-receipt device))))
            (refresh! h device-family id device)
            (present)
            (period!)
            (present)
            (pad! fractional-pad true)
            (pad! fractional-pad false)
            (present)
            (let [previous-apply (push/period-receipt device)]
              (is (= :accepted (:status (binding! h instance :a (assoc initial-binding :period {:beats 8} :from 0.2)))))
              (period!)
              (tick!)
              (is (= {:beats 8} (:period (current))) "A rebind invalidates the presented draft")
              (is (= 0.2 (:from (current))))
              (is (= previous-apply (push/period-receipt device))))
            (emit! [0x80 0 0])
            (is (empty? (:errors (session/snapshot device)))))
          (finally (show/stop! runtime)))))))

(deftest both-push-profiles-pick-width-and-slope-with-the-period-button
  (doseq [[device-family settings] [[:push-2 {}]
                                    [:push-3 {:expression-mode :poly-aftertouch}]
                                    [:push-3 {:expression-mode :mono-aftertouch}]]]
    (testing (str [device-family settings])
      (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
            id "pulse-shape"
            width-pad [3 4]
            slope-pad [0 2]
            shape-layout (update layout :pads assoc
                                 width-pad {:channel 3 :note 14}
                                 slope-pad {:channel 3 :note 15})
            emit! (partial input! id)
            buttons (button-messages device-family)
            [press release] buttons
            period! #(pair! emit! buttons)
            pad! (fn [position down?] (emit! (pad-message device-family shape-layout position down?)))
            wrong-channel #(update % 0 bit-xor 1)
            frame #(get (#'capture/view h id) :pad-overlay)
            present #(present! h device-family id)
            pulse (assoc initial-binding :waveform :pulse :phase 1/8 :phase-reference :transport
                                          :inputs {:duty 1/4 :slope 0})
            ledger (if (= :push-2 device-family) :pad-overlay-pressed :pad-overlay-pads)]
        (try
          (let [instance (prepared h pulse)
                device (connect! h device-family id (cond-> settings (= :push-3 device-family) (assoc :layout shape-layout)))
                current #(current-binding h instance :a)
                original (current)
                local #(:local (session/snapshot device))]
            (refresh! h device-family id device)
            (emit! [0x90 0 127] press)
            (present)
            (is (= [:cycles [:cycles :width :slope] :width]
                   ((juxt :mode :modes :next-mode) (frame))))
            (emit! (wrong-channel release) press)
            (is (= :cycles (:mode (frame))) "An unrelated CC channel cannot release Period")
            (emit! release)
            (period!)
            (is (= [:width :slope "Pulse width" "25%"]
                   ((juxt :mode :next-mode :shape-name :current-shape) (frame))))
            (pad! fractional-pad true)
            (pad! fractional-pad false)
            (is (nil? (:pending-period (frame))) "A new axis requires its own presentation")
            (present)
            (pad! fractional-pad true)
            (is (= 1 (count (get (local) ledger))))
            (emit! (wrong-channel (pad-message device-family fractional-pad false)))
            (is (= 1 (count (get (local) ledger))) "An unrelated note channel cannot release the pad")
            (pad! fractional-pad false)
            (is (= ["1 beat" "50%" nil] ((juxt :pending-period :pending-shape :next-mode) (frame))))
            (present)
            (pad! width-pad true)
            (pad! width-pad false)
            (is (= ["8 beats" "33⅓%"] ((juxt :pending-period :pending-shape) (frame))))
            (is (= [width-pad] (into [] (comp (filter :selected?) (map :position)) (:cells (frame)))))
            (is (= original (current)) "Mode changes and replacing the staged pad produce no writes")
            (period!)
            (is (= original (current)) "The replaced draft must be presented before Apply")
            (present)
            (emit! press press release)
            (tick!)
            (is (= (-> original (assoc :period {:beats 8}) (assoc-in [:inputs :duty] 1/3)) (current)))
            (is (= :accepted (:status (push/period-receipt device))))

            (refresh! h device-family id device)
            (present)
            (period!)
            (present)
            (doseq [expected [:width :slope :cycles :width :slope]]
              (period!)
              (is (= expected (:mode (frame))))
              (present))
            (is (= ["Edge slope" "0%" :cycles] ((juxt :shape-name :current-shape :next-mode) (frame))))
            (let [width-applied (current)
                  width-receipt (push/period-receipt device)]
              (pad! fractional-pad true)
              (present)
              (is (= ["1 beat" "50%"] ((juxt :pending-period :pending-shape) (frame))))
              (emit! [0x80 0 0])
              (period!)
              (tick!)
              (is (= width-applied (current)) "Lifting cancels the slope and period together")
              (is (= width-receipt (push/period-receipt device)))
              (pad! fractional-pad false)
              (is (empty? (get (local) ledger)))

              (refresh! h device-family id device)
              (present)
              (emit! [0x90 0 127])
              (dotimes [_ 3]
                (period!)
                (present))
              (pad! slope-pad true)
              (pad! slope-pad false)
              (present)
              (is (= ["1 beat" "66⅔%"] ((juxt :pending-period :pending-shape) (frame))))
              (period!)
              (tick!)
              (is (= (-> width-applied (assoc :period {:beats 1}) (assoc-in [:inputs :slope] 2/3)) (current)))
              (is (= :accepted (:status (push/period-receipt device)))))
            (emit! [0x80 0 0])
            (is (empty? (:errors (session/snapshot device)))))
          (finally (show/stop! runtime)))))))

(deftest staged-cue-keeps-its-display-while-period-encoder-is-held
  (doseq [device-family [:push-2 :push-3]]
    (testing (name device-family)
      (let [model (assoc (#'capture/model @#'capture/bank)
                         :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 0] :c0}}})
            {:keys [runtime input!] :as h} (#'capture/harness model)
            id "stage-before-period"
            staged-layout (-> layout
                              (assoc-in [:pads [0 0]] {:channel 0 :note 36})
                              (assoc-in [:buttons :delete] {:channel 0 :controller 118})
                              (assoc-in [:buttons :undo] {:channel 0 :controller 119}))]
        (try
          (let [instance (prepared h)
                device (connect! h device-family id
                                 (case device-family
                                   :push-2 {:staged-cue-launch true}
                                   :push-3 {:staged-cue-launch {:cancel-button :delete :undo-button :undo}
                                            :layout staged-layout}))
                emit! (partial input! id)
                frame #(#'capture/view h id)]
            (refresh! h device-family id device)
            (emit! [0x90 0 127] [0xb0 49 127] [0x90 36 100] [0xb0 49 0])
            (refresh! h device-family id device)
            (is (some? (:stage-id (frame))))
            (pair! emit! (button-messages device-family))
            (refresh! h device-family id device)
            (is (some? (:stage-id (frame))))
            (is (nil? (get-in (session/snapshot device) [:local :pad-overlay]))
                "Period cannot open behind the staged launch")
            (is (= {:beats 4} (:period (current-binding h instance :a)))))
          (finally (show/stop! runtime)))))))

(deftest a-held-period-pad-keeps-ownership-when-the-select-grid-opens
  (doseq [device-family [:push-2 :push-3]]
    (testing (name device-family)
      (let [{:keys [runtime input!] :as h} (#'capture/harness)
            id "select-with-pad-held"
            emit! (partial input! id)
            grid-button (if (= :push-2 device-family)
                          [[0xb0 48 127] [0xb0 48 0]]
                          [[0xb4 28 127] [0xb4 28 0]])
            ledger (if (= :push-2 device-family) :pad-overlay-pressed :pad-overlay-pads)]
        (try
          (let [instance (prepared h)
                device (connect! h device-family id
                                 (if (= :push-3 device-family)
                                   {:cue-variation-pads? false :button-bindings {}
                                    :cue-grid {:buttons {:note :cue-grid/select}}} {}))
                local #(:local (session/snapshot device))]
            (refresh! h device-family id device)
            (emit! [0x90 0 127])
            (pair! emit! (button-messages device-family))
            (present! h device-family id)
            (emit! (pad-message device-family fractional-pad true))
            (is (= 1 (count (get (local) ledger))))
            (emit! [0x80 0 0])
            (refresh! h device-family id device)
            (present! h device-family id)
            (pair! emit! grid-button)
            (refresh! h device-family id device)
            (is (= :select (get-in (local) [:tolglow.surface.push/grid :mode])))
            (emit! (pad-message device-family fractional-pad true))
            (is (= 1 (count (get (local) ledger))))
            (is (empty? (get-in (local) [:tolglow.surface.push/grid :pads])))
            (emit! (pad-message device-family fractional-pad false))
            (is (empty? (get (local) ledger)))
            (is (= {:beats 4} (:period (current-binding h instance :a)))))
          (finally (show/stop! runtime)))))))

(deftest period-assignments-respect-the-existing-profile
  (let [push-3-options {:layout layout :expression-mode :poly-aftertouch
                        :display {:presentation-receipts? true}
                        :encoder-bindings {:e0 {:param :a}}}]
    (is (= 90 (push-2/period-button! {:native-display? true})))
    (is (nil? (push-2/period-button! {})))
    (is (nil? (push-2/period-button! {:period-button false})))
    (is (nil? (push-2/period-button! {:native-display? true :temporary-encoder-modifier 90})))
    (is (nil? (push-2/period-button! {:native-display? true :pad-overlay {:input identity :project identity}})))
    (is (= 117 (push-2/period-button! {:native-display? true :period-button 117})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"free button"
                          (push-2/period-button! {:native-display? true :period-button 90 :capture-button 90})))
    (is (= :right (push-3/period-button! push-3-options)))
    (is (nil? (push-3/period-button! (dissoc push-3-options :display))))
    (is (nil? (push-3/period-button! (assoc push-3-options :period-button false))))
    (is (nil? (push-3/period-button! (assoc push-3-options :button-bindings {:right :page-right}))))
    (is (nil? (push-3/period-button! (assoc push-3-options :capture-button :right))))
    (is (nil? (push-3/period-button! (assoc push-3-options :expression-mode :mpe))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"free captured button"
                          (push-3/period-button! (assoc push-3-options :button-bindings {:right :page-right}
                                                       :period-button :right))))))

;; Period buttons (#470)

(def ^:private period-button-layout
  (-> @#'capture/push-3-layout
      (assoc-in [:buttons :quarter] {:channel 4 :controller 36})
      (assoc-in [:buttons :eighth] {:channel 4 :controller 38})))

(defn- period-leds
  "The last value each period button CC (36, 38 on channel 4) was sent."
  [h id]
  (into {} (keep (fn [[status cc value :as m]] (when (and (= 3 (count m)) (= 0xb4 status) (#{36 38} cc)) [cc value])))
        (#'capture/take-sent! h id)))

(deftest period-buttons-jump-the-touched-lfo-to-a-note-value
  (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
        id "period-buttons"
        emit! (partial input! id)]
    (try
      (let [instance (prepared h)
            device (#'capture/connect-3! h id {:layout period-button-layout
                                              :period-buttons {:quarter (push-3/note-value-beats "1/4")
                                                               :eighth (push-3/note-value-beats "1/8")}})
            current #(:period (current-binding h instance :a))
            refresh #(#'capture/refresh-3! h device)]
        (refresh)
        (testing "with no encoder touched the buttons are dark and do nothing"
          (is (= {36 0 38 0} (period-leds h id)))
          (emit! [0xb4 38 127] [0xb4 38 0])
          (tick!)
          (is (= {:beats 4} (current))))
        (testing "touching the LFO's encoder lights them; a press sets the exact period"
          (emit! [0x90 0 127])
          (refresh)
          (is (= {36 20 38 20} (period-leds h id)))
          (emit! [0xb4 38 127] [0xb4 38 0])
          (tick!)
          (is (= {:beats 1/2} (current)))
          (is (= :accepted (:status (push/period-receipt device))))
          (refresh)
          (is (= {38 127} (period-leds h id)) "The current period is lit full; only changed LEDs are sent")
          (emit! [0xb4 36 127] [0xb4 36 0])
          (tick!)
          (is (= {:beats 1} (current))))
        (testing "lifting the encoder darkens them again"
          (emit! [0x80 0 0])
          (refresh)
          (is (= {36 0 38 0} (period-leds h id)))
          (emit! [0xb4 38 127] [0xb4 38 0])
          (tick!)
          (is (= {:beats 1} (current))))
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(deftest period-buttons-must-be-free-captured-buttons
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (doseq [[why options] [["not captured" {:period-buttons {:nope 1}}]
                             ["already a vector button" {:period-buttons {:b0 1}}]
                             ["not an exact number of beats" {:period-buttons {:quarter 0.5}}]
                             ["not positive" {:period-buttons {:quarter 0}}]
                             ["shorter than the show allows" {:period-buttons {:quarter 1/2048}}]]]
        (testing why
          (is (= :invalid-period-buttons
                 (try (#'capture/connect-3! h (str "bad-" (count why)) (merge {:layout period-button-layout} options))
                      nil
                      (catch clojure.lang.ExceptionInfo e (:push-3/error (ex-data e))))))))
      (finally (show/stop! runtime)))))

(defn- scene-leds
  "The last colour each Push 2 scene CC (36-43) was sent."
  [h id]
  (into {} (keep (fn [[status cc value :as m]] (when (and (= 3 (count m)) (= 0xb0 status) (<= 36 cc 43)) [cc value])))
        (#'capture/take-sent! h id)))

(deftest push-2-scene-buttons-jump-the-touched-lfo-to-their-note-value
  (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
        id "scene-periods"
        emit! (partial input! id)]
    (try
      (let [instance (prepared h)
            device (#'capture/connect-2! h id {:period-buttons push-2/scene-period-buttons})
            current #(:period (current-binding h instance :a))
            refresh #(#'capture/refresh! h id device)
            press! (fn [cc] (emit! [0xb0 cc 127] [0xb0 cc 0]) (tick!))]
        (is (= {36 1 38 1/2 40 1/4 42 1/8} (select-keys push-2/scene-period-buttons [36 38 40 42])))
        (is (= 1/6 (get push-2/scene-period-buttons 41)) "1/16t is two thirds of a sixteenth")
        (refresh)
        (testing "with no encoder touched the scene buttons stay dark and do nothing"
          (is (every? zero? (vals (scene-leds h id))))
          (press! 38)
          (is (= {:beats 4} (current))))
        (testing "touching the LFO's encoder lights them light grey; a press sets the printed note value"
          (emit! [0x90 0 127])
          (refresh)
          (is (= (zipmap (range 36 44) (repeat 123)) (scene-leds h id)))
          (press! 38)
          (is (= {:beats 1/2} (current)))
          (refresh)
          (is (= {38 122} (scene-leds h id)) "The current note value turns white; only changed LEDs are sent")
          (press! 41)
          (is (= {:beats 1/6} (current))))
        (testing "lifting the encoder darkens them again"
          (emit! [0x80 0 0])
          (refresh)
          (is (= (zipmap (range 36 44) (repeat 0)) (scene-leds h id)))
          (press! 36)
          (is (= {:beats 1/6} (current))))
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(deftest push-2-period-buttons-must-be-free-button-ccs
  (let [{:keys [runtime] :as h} (#'capture/harness)]
    (try
      (doseq [[why options] [["empty" {:period-buttons {}}]
                             ["not a CC" {:period-buttons {200 1}}]
                             ["already the Period button" {:period-buttons {90 1}}]
                             ["already the Mute selection button" {:period-buttons {60 1}}]
                             ["not an exact number of beats" {:period-buttons {36 0.5}}]
                             ["not positive" {:period-buttons {36 0}}]]]
        (testing why
          (is (= :invalid-period-buttons
                 (try (#'capture/connect-2! h (str "bad-" (count why)) options)
                      nil
                      (catch clojure.lang.ExceptionInfo e (:push-2/error (ex-data e))))))))
      (finally (show/stop! runtime)))))

(deftest push-2-scene-buttons-wait-for-a-staged-launch
  (let [model (assoc (#'capture/model @#'capture/bank)
                     :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 0] :c0}}})
        {:keys [runtime input! tick!] :as h} (#'capture/harness model)
        id "stage-before-scene-period"]
    (try
      (let [instance (prepared h)
            device (connect! h :push-2 id {:staged-cue-launch true :period-buttons push-2/scene-period-buttons})
            emit! (partial input! id)]
        (refresh! h :push-2 id device)
        (emit! [0x90 0 127] [0xb0 49 127] [0x90 36 100] [0xb0 49 0])
        (refresh! h :push-2 id device)
        (is (some? (:stage-id (#'capture/view h id))))
        (emit! [0xb0 38 127] [0xb0 38 0])
        (tick!)
        (is (= {:beats 4} (:period (current-binding h instance :a))) "A staged launch keeps the scene buttons from rebinding"))
      (finally (show/stop! runtime)))))
