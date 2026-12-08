(ns tolglow.surface.push-3-roles-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show.recovery]
            [tolglow.show :as show]
            [tolglow.surface.push :as push]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-3-roles :as roles]
            [tolglow.surface.push-studio :as studio]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private layout
  "A capture with one pad and the encoders, and no buttons."
  (dissoc @#'capture/push-3-layout :buttons))

(def ^:private palette (:palette push-3/default-leds))

(defn- blackout? [runtime] (boolean (get-in @(:state runtime) [:model :blackout?])))

(defn- playing? [runtime] (boolean (get-in @(:state runtime) [:model :transport :playing?])))

(defn- last-cc [sent cc] (last (filter #(and (= 3 (count %)) (= 0xb0 (first %)) (= cc (second %))) sent)))

(defn- press [cc] [[0xb0 cc 127] [0xb0 cc 0]])

(deftest the-factory-layout-names-every-uncaptured-button
  (let [captured {:buttons {:mine {:channel 0 :controller 83}} :encoders {:e {:channel 0 :controller 85}}}
        named (roles/factory-layout captured)]
    (is (= {:channel 0 :controller 83} (get-in named [:buttons :mine])) "A capture keeps its name")
    (is (not (contains? (:buttons named) :lock)) "and its address")
    (is (not (contains? (:buttons named) :play)) "An encoder's address is never a button")
    (is (= {:channel 0 :controller 43} (get-in named [:buttons :scene-1])) "Scene 1 is the top scene button")
    (is (= {:channel 0 :controller 92} (get-in named [:buttons :new])) "New is CC 92 on Push 3")
    (is (= named (roles/factory-layout named)))))

(deftest a-plain-push-3-gets-lock-blackout-play-and-a-backlight
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
            refresh! #(#'capture/refresh-3! h device)
            idle roles/backlight-slot]
        (refresh!)
        (let [sent (#'capture/take-sent! h "p3")]
          (is (= [0xf0 0x00 0x21 0x1d 0x01 0x01 0x03 121 20 0 25 0 30 0 12 0 0xf7] (first (filter #(= 0xf0 (first %)) sent)))
              "The backlight slot is written first")
          (is (= [0xb0 83 127] (last-cc sent 83)) "Lock waits in red")
          (is (= [0xb0 85 (if (playing? runtime) 126 (push/nearest-palette-index palette [0 0.35 0]))] (last-cc sent 85))
              "Play in green, bright while playing")
          (is (= [0xb0 92 idle] (last-cc sent 92)) "New, unassigned, is backlit")
          (is (= [0xb0 81 (push/nearest-palette-index palette [0.35 0.35 0.35])] (last-cc sent 81)) "Learn waits in dim white")
        (testing "Studio's mirror reads the colours the buttons show"
          (let [shown (get-in (show/snapshot runtime) [:status :push-buttons "p3"])]
            (is (= "#ff0000" (:lock shown)))
            (is (= "#14191e" (:new shown)) "The backlight as written (20 25 30)")
            (is (nil? (:pad-1 shown)))
            (let [bindable (get-in (show/snapshot runtime) [:status :push-bindable "p3"])]
              (is (contains? bindable :lock) "A role button can take a binding")
              (is (not (contains? bindable :learn)) "Learn keeps its role")
              (is (not (contains? bindable :undo)) "Undo keeps history")))))
        (testing "Lock toggles blackout, blinking red while on"
          (apply input! "p3" (press 83)) (tick!)
          (is (true? (blackout? runtime)))
          (let [t @(:time h)
                phase (fn [odd?] (reset! (:time h) (+ (* 2 roles/blink-ms (inc (quot t (* 2 roles/blink-ms)))) (if odd? roles/blink-ms 0))))]
            (phase true) (refresh!)
            (is (= 0 (peek (last-cc (#'capture/take-sent! h "p3") 83))) "Dark half of the blink")
            (is (= "#ff0000" (get-in (show/snapshot runtime) [:status :push-buttons "p3" :lock])) "The mirror stays steady")
            (phase false) (refresh!)
            (is (= 127 (peek (last-cc (#'capture/take-sent! h "p3") 83))) "Red half"))
          (apply input! "p3" (press 83)) (tick!)
          (is (false? (blackout? runtime))))
        (testing "Play starts and pauses the transport, bright while playing"
          (let [before (playing? runtime)]
            (apply input! "p3" (press 85)) (tick!)
            (is (= (not before) (playing? runtime)))
            (refresh!)
            (is (= (if before (push/nearest-palette-index palette [0 0.35 0]) 126)
                   (peek (last-cc (#'capture/take-sent! h "p3") 85))))))
        (testing "learn sees an uncaptured button, and a stored binding replaces its role"
          (show/controller-learn! runtime {:on? true})
          (apply input! "p3" (press 83)) (tick!)
          (is (= {:device-kind :push-3 :control :lock}
                 (select-keys (get-in (show/snapshot runtime) [:status :controller-learn :learned]) [:device-kind :control])))
          (is (false? (blackout? runtime)) "Learning runs nothing")))
      (finally (show/stop! runtime)))))

(deftest a-double-tap-toggles-twice-before-the-owner-catches-up
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (apply input! "p3" (concat (press 83) (press 83))) (tick!)
      (is (false? (blackout? runtime)) "On, then off again")
      (testing "a stored binding takes the button from its role"
        (let [reply (show/submit! runtime :settings {:scope :controllers :values {:action-bindings {:push-3 {:lock :show/pause}}}})]
          (tick!)
          (is (= :accepted (:status (deref reply 1000 ::missing)))))
        (apply input! "p3" (press 83)) (tick!)
        (is (false? (blackout? runtime))))
      (finally (show/stop! runtime)))))

(deftest roles-can-be-turned-off-or-moved
  (is (thrown? clojure.lang.ExceptionInfo (roles/validate-button-roles! {:stop-clip :black-out})))
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                    :button-roles {:lock false :stop-clip :blackout}})
      (apply input! "p3" (press 83)) (tick!)
      (is (false? (blackout? runtime)) "Lock is off")
      (apply input! "p3" (press 29)) (tick!)
      (is (true? (blackout? runtime)) "Stop Clip has the role")
      (finally (show/stop! runtime)))))

(defn- running [runtime] (into #{} (keep (fn [[id i]] (when-not (= :releasing (:phase i)) id))) (get-in @(:state runtime) [:model :instances])))

(deftest stop-clip-ends-every-running-launch
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)]
    (try
      (#'capture/submit! h {:op :cue/launch :cue-id :c0 :launch {:mode :persistent}})
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (is (seq (running runtime)))
      (apply input! "p3" (press 29)) (tick!)
      (is (empty? (running runtime)) "Every launch releases")
      (finally (show/stop! runtime)))))

(deftest session-and-browse-open-the-cue-grid-and-studio-by-default
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        mode #(get-in (show/snapshot runtime) [:status :push-modes "p3"])]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (is (= :push/live (mode)))
      (apply input! "p3" (press 51)) (tick!)
      (is (= :push/cue-grid (mode)) "Session opens the cue grid")
      (apply input! "p3" (press 51)) (tick!)
      (apply input! "p3" (press 111)) (tick!)
      (is (= :push/studio (mode)) "Browse opens the Studio mode")
      (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/cue-grid})))
          "The registry's mode actions reach the defaults")
      (finally (show/stop! runtime))))
  (testing "a session's own parts win, and a taken upper row leaves Studio without view buttons"
    (let [with (roles/with-default-modes {:layout (roles/factory-layout layout) :cue-grid {:buttons {:select :cue-grid/select}}}
                                         {:cue-grid (constantly nil) :studio-mode #(when (:view-buttons (:studio-mode %))
                                                                                     (throw (ex-info "taken" {})))})]
      (is (= {:buttons {:select :cue-grid/select}} (:cue-grid with)))
      (is (= {:button :browse :user-button :user} (:studio-mode with)))
      (is (nil? (:studio-mode (roles/with-default-modes {:layout layout :factory-buttons? false} {}))))
      (let [ok {:cue-grid (constantly nil) :studio-mode (constantly nil)}
            named (roles/factory-layout layout)]
        (is (= {:buttons {:session :cue-grid/select :duplicate :cue-grid/reorder :page-right :cue-grid/page-down}}
               (:cue-grid (roles/with-default-modes {:layout named :period-button :page-left} ok)))
            "A button another part holds is left out, not the whole grid")
        (is (nil? (:studio-mode (roles/with-default-modes {:layout named} ok {:browse :show/pause})))
            "A stored binding keeps its button")
        (is (:cue-grid (roles/with-default-modes {:layout named :staged-cue-launch false} ok)) "A disabled part is no pad user")))))

(deftest clip-opens-the-step-editor-over-the-cue-grid
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        mode #(get-in (show/snapshot runtime) [:status :push-modes "p3"])]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (apply input! "p3" (press 113)) (tick!)
      (is (= :push/step-editor (mode)) "Clip opens the step editor")
      (apply input! "p3" (press 51)) (tick!)
      (is (= :push/cue-grid (mode)) "Session closes it and opens the grid")
      (apply input! "p3" (press 113)) (tick!)
      (is (= :push/step-editor (mode)))
      (apply input! "p3" (press 51)) (tick!)
      (is (= :push/cue-grid (mode)) "Session over an open grid leaves the grid open")
      (apply input! "p3" (press 88)) (tick!)
      (apply input! "p3" (press 113)) (tick!)
      (apply input! "p3" (press 113)) (tick!)
      (is (= :push/cue-grid (mode)) "Closed, the step editor leaves Duplicate to the grid")
      (apply input! "p3" (press 113)) (apply input! "p3" (press 111)) (tick!)
      (is (= :push/studio (mode)))
      (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/live})))
          "Live is reachable from Studio over the step editor over a Reorder grid")
      (is (= :push/live (mode)))
      (finally (show/stop! runtime))))
  (testing "the default shares grid buttons and skips taken ones"
    (let [ok {:cue-grid (constantly nil) :step-editor (constantly nil) :studio-mode (constantly nil)}
          named (roles/factory-layout layout)]
      (is (= {:button :clip :mute-button :mute :delete-button :delete :copy-button :duplicate :page-buttons [:page-left :page-right]}
             (:step-editor (roles/with-default-modes {:layout named} ok))))
      (is (nil? (:step-editor (roles/with-default-modes {:layout named} ok {:clip :show/pause})))
          "A stored binding keeps Clip")
      (is (nil? (:step-editor (roles/with-default-modes {:layout named :macro-editor {:button :new}} ok)))
          "Another pad user keeps the pads")
      (is (nil? (:step-editor (roles/with-default-modes {:layout named :button-roles {:clip :record}} ok)))
          "A role set by hand keeps Clip")
      (is (false? (:step-editor (roles/with-default-modes {:layout named :step-editor false} ok))) "false turns it off")
      (is (= {:button :clip :mute-button :mute :copy-button :duplicate :page-buttons [:page-left :page-right]}
             (:step-editor (roles/with-default-modes {:layout named :button-bindings {:delete :blackout}} ok)))
          "An unusable optional button is left out, not the whole editor"))))

(deftest tap-tempo-sets-the-tempo-from-three-taps
  (is (= [[0] nil] (roles/tap [] 0)))
  (is (= [[0 500] nil] (roles/tap [0] 500)) "Two taps are not enough")
  (is (= [[0 500 1000] 120.0] (roles/tap [0 500] 1000)))
  (is (= [[5000] nil] (roles/tap [0 500 1000] 5000)) "A long pause starts over")
  (is (= [[500 1000 1500 2000] 120.0] (roles/tap [0 500 1000 1500] 2000)) "The last four taps count")
  (let [{:keys [input! runtime tick! time] :as h} (#'capture/harness)]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (doseq [t [10000 10400 10800]]
        (reset! time t)
        (apply input! "p3" (press 3)) (tick!))
      (is (= 150.0 (get-in @(:state runtime) [:model :transport :bpm])))
      (finally (show/stop! runtime)))))

(deftest save-saves-where-the-show-was-last-saved
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        saved #(:status (show/push-save-status runtime))]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (with-redefs [show/save-show! (fn [_ path] path)]
        (testing "no save yet: refused, and the button shows red"
          (apply input! "p3" (press 82)) (tick!)
          (await-for 2000 @#'show/push-save-queue)
          (is (= :rejected (saved))))
        (testing "after a save by hand, Save writes there again"
          (with-redefs [show/push-save! (let [f show/push-save!]
                                          (fn [rt payload]
                                            (with-redefs [tolglow.show.recovery/latest-file (fn [& _] (java.io.File. "/tmp/show.edn"))]
                                              (f (assoc rt :recovery (atom {})) payload))))]
            (apply input! "p3" (press 82)) (tick!)
            (await-for 2000 @#'show/push-save-queue)
            (is (= :accepted (saved)))))
        (testing "agents can't save from a controller"
          (is (= :human-only (:code (show/push-save! runtime {:source {:adapter :agent}}))))
          (is (= :human-only (:code (show/push-save! runtime {}))) "Nor anything without a source")))
      (finally (show/stop! runtime)))))

(deftest record-saves-the-launches-between-two-presses
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        compositions #(get-in @(:state runtime) [:model :compositions])]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (apply input! "p3" (press 86)) (tick!)
      (is (empty? (compositions)) "The first press only starts recording")
      (#'capture/submit! h {:op :cue/launch :cue-id :c0 :launch {:mode :persistent}})
      (apply input! "p3" (press 86)) (tick!)
      (is (= [:c0] (mapv :cue-id (get-in (compositions) [:push-recording-1 :slots]))))
      (is (= "Push recording 1" (get-in (compositions) [:push-recording-1 :name])))
      (is (= [0xb0 86 (push/nearest-palette-index palette [0 1 0])] (last-cc (#'capture/take-sent! h "p3") 86)) "Saved: a green flash")
      (testing "what already ran when recording started is not recorded"
        (apply input! "p3" (press 86)) (tick!)
        (apply input! "p3" (press 86)) (tick!)
        (is (= [:push-recording-1] (keys (compositions)))))
      (finally (show/stop! runtime)))))

(deftest learn-arms-learn-and-the-next-button-opens-the-palette
  (let [{:keys [input! runtime tick! time] :as h} (#'capture/harness)
        learn #(get-in (show/snapshot runtime) [:status :controller-learn])]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (show/studio-claim! runtime {:tab-id "tab-1"})
      (apply input! "p3" (press 81)) (tick!)
      (is (:learning? (learn)) "Learn arms learn")
      (is (:pick? (learn)))
      (testing "a second Learn press ends it, and is not learned itself"
        (apply input! "p3" (press 81)) (tick!)
        (is (not (:learning? (learn))))
        (is (nil? (:learned (learn)))))
      (testing "over a learn a Studio row started, Learn arms a pick"
        (show/controller-learn! runtime {:on? true})
        (apply input! "p3" (press 81)) (tick!)
        (is (and (:learning? (learn)) (:pick? (learn)))))
      (swap! time + 100)
      (apply input! "p3" (press 20)) (tick!)
      (is (= {:device-kind :push-3 :control :lower-1 :pick? true :tab-id "tab-1"}
             (select-keys (:learned (learn)) [:device-kind :control :pick? :tab-id]))
          "The touched display button is learned for the claiming tab's palette")
      (is (not (:learning? (learn))))
      (finally (show/stop! runtime)))))

(deftest user-opens-a-page-of-pads-bound-from-learn
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        mode #(get-in (show/snapshot runtime) [:status :push-modes "p3"])
        tap-pad #(do (input! "p3" [0x90 36 100]) (input! "p3" [0x80 36 0]) (tick!))]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (#'capture/submit! h {:op :transport/set :transport {:playing? false}})
      ;; The one captured pad, [0 0], is the bottom-left pad: :pad-57.
      (let [reply (show/submit! runtime :settings {:scope :controllers :values {:action-bindings {:push-3 {:pad-57 :show/play}}}})]
        (tick!)
        (is (= :accepted (:status (deref reply 1000 ::missing)))))
      (apply input! "p3" (press 59)) (tick!)
      (is (= :push/user (mode)) "User opens the pad page")
      (tap-pad)
      (is (playing? runtime) "The bound pad runs its action")
      (testing "while learning, a User page pad is learned instead"
        (#'capture/submit! h {:op :transport/set :transport {:playing? false}})
        (apply input! "p3" (press 81)) (tick!)
        (tap-pad)
        (is (= {:device-kind :push-3 :control :pad-57}
               (select-keys (get-in (show/snapshot runtime) [:status :controller-learn :learned]) [:device-kind :control])))
        (is (not (playing? runtime)) "Learning runs nothing"))
      (testing "Browse switches to Studio's page; User again closes"
        (show/controller-learn! runtime {:on? false})
        (apply input! "p3" (press 111)) (tick!)
        (is (= :push/studio (mode)))
        (apply input! "p3" (press 59)) (tick!)
        (is (= :push/user (mode)))
        (apply input! "p3" (press 59)) (tick!)
        (is (= :push/live (mode))))
      (testing "the registry's mode actions reach the User page, and leave it for Studio's"
        (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/user}))))
        (is (= :push/user (mode)))
        (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/studio}))))
        (is (= :push/studio (mode))))
      (finally (show/stop! runtime)))))

(deftest user-page-knobs-run-one-action-per-direction
  (let [{:keys [input! runtime tick!] :as h} (#'capture/harness)
        turn (fn [value n] (dotimes [_ n] (input! "p3" [0xb0 71 value])) (tick!))]
    (try
      (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
      (#'capture/submit! h {:op :transport/set :transport {:playing? false}})
      (let [reply (show/submit! runtime :settings {:scope :controllers
                                                   :values {:action-bindings {:push-3 {:knob-1-right :show/play :knob-1-left :show/pause}}}})]
        (tick!)
        (is (= :accepted (:status (deref reply 1000 ::missing)))))
      (apply input! "p3" (press 59)) (tick!)
      (turn 1 (dec studio/knob-ticks))
      (is (not (playing? runtime)) "Less than a step runs nothing")
      (turn 1 1)
      (is (playing? runtime) "Turning right runs the right action")
      (turn 127 studio/knob-ticks)
      (is (not (playing? runtime)) "Turning left runs the left action")
      (testing "while learning, a turned knob is learned by direction"
        (apply input! "p3" (press 81)) (tick!)
        (turn 127 1)
        (is (= {:device-kind :push-3 :control :knob-1-left}
               (select-keys (get-in (show/snapshot runtime) [:status :controller-learn :learned]) [:device-kind :control]))))
      (finally (show/stop! runtime)))))

(deftest user-page-knob-input-edges
  (let [knob-input #'studio/knob-input
        play {:id :show/play :title "Play"}
        options {:knob-names {:enc-1 :knob-1} :user-knobs (constantly {:knob-1-right play})
                 :modes #{} :session-id "p3"}
        turn (fn [delta] {:type :encoder :control-id :enc-1 :delta delta})
        model {}]
    (with-redefs-fn {#'studio/user-runnable? (constantly true)
                     #'push/fence (fn [_ commands] commands)}
     #(do
      (testing "an unbound direction keeps the parameter below"
        (is (nil? (knob-input options {} (turn -1) model {:time-ms 0}))))
      (testing "a touch is swallowed only when taken, and so is its release"
        (let [{state :state} (knob-input options {} {:type :encoder-touch :control-id :enc-1 :pressed? true} model {:time-ms 0})]
          (is (= #{:knob-1} (get-in state [::studio/studio :knob-touched])))
          (is (= [] (:commands (knob-input options state {:type :encoder-touch :control-id :enc-1 :pressed? false} model {:time-ms 1}))))
          (is (nil? (knob-input options {} {:type :encoder-touch :control-id :enc-1 :pressed? false} model {:time-ms 1})))))
      (testing "the rest of a learned turn moves nothing"
        (let [learning (assoc options :learning? (constantly true))
              {state :state commands :commands} (knob-input learning {} (turn 1) model {:time-ms 0})]
          (is (= [:controllers/learned] (map :op commands)))
          (let [{rest-state :state rest-commands :commands} (knob-input options state (turn 1) model {:time-ms 500})]
            (is (= [] rest-commands))
            (is (= 1300 (get-in rest-state [::studio/studio :learned-knob :until])))
            (is (seq (:commands (knob-input options rest-state (turn studio/knob-ticks) model {:time-ms 2000})))))))))))
