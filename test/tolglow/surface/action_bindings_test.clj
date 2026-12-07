(ns tolglow.surface.action-bindings-test
  (:require [afterglow.control.devices.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.studio.actions :as actions]
            [tolglow.surface.action-bindings :as action-bindings]
            [tolglow.surface.push-2 :as push-2]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private layout
  (assoc-in @#'capture/push-3-layout [:buttons :note] {:channel 4 :controller 28}))

(defn- blackout? [runtime] (boolean (get-in @(:state runtime) [:model :blackout?])))

(deftest device-commands-come-from-the-registry
  (is (= {:op :blackout/set :value true} (actions/device-command [:show/blackout-set {:value true}] :push)))
  (is (= {:op :transport/set :transport {:playing? true}} (actions/device-command :show/play :midi)))
  (is (:error (actions/device-command :show/blackout-toggle :push)) "A Studio-only action never reaches a device")
  (is (:error (actions/device-command :nope :push)))
  (is (:error (actions/device-command :show/blackout-set :push)) "A missing argument")
  (is (= "Push 3: Note" (actions/device-control-label {:device-kind :push-3 :control :note})))
  (is (= "Push 2: CC 90" (actions/device-control-label {:device-kind :push-2 :control 90})))
  (is (= "MIDI: ch 1 CC 20" (actions/device-control-label {:device-kind :midi :control {:channel 0 :controller 20}})))
  (is (= {:show/play ["Push 3: Note" "Push 2: CC 85"]}
         (actions/device-binding-labels [{:device-kind :push-3 :control :note :target :show/play}
                                         {:device-kind :push-2 :control 85 :target [:show/play nil]}]))))

(deftest bindings-can-be-limited-to-a-push-mode
  (let [rows [{:mode :push/cue-grid :target :show/pause} {:target :show/play}]]
    (is (= :show/pause (actions/device-target rows :push/cue-grid)))
    (is (= :show/play (actions/device-target rows :push/live)) "A row without :mode is the fallback")
    (is (nil? (actions/device-target {:mode :push/cue-grid :target :show/play} :push/live)))
    (is (= :show/play (actions/device-target :show/play :push/step-editor)))
    (is (nil? (actions/device-rows-error rows :push)))
    (is (actions/device-rows-error [{:mode :normal :target :show/play}] :push) "A Studio mode")
    (is (actions/device-rows-error [{:mode :push/live :target :show/play} {:mode :push/live :target :show/pause}] :push))
    (is (actions/device-rows-error [{:mode :push/live}] :push) "A row needs a target")
    (is (actions/device-rows-error [] :push))
    (is (= {:show/pause ["Push 2: CC 87 (Push: cue grid (Select or Reorder))"] :show/play ["Push 2: CC 87"]}
           (actions/device-binding-labels [{:device-kind :push-2 :control 87 :target rows}]))))
  (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)]
    (try
      (let [device (#'capture/connect-2! h "modes" {:active-cue-grid? true :action-bindings {87 {:mode :push/cue-grid :target [:show/blackout-set {:value true}]}}})]
      (input! "modes" [0xb0 87 127]) (input! "modes" [0xb0 87 0]) (tick!)
      (is (false? (blackout? runtime)) "Outside the cue grid the button is unbound")
      (is (= {"modes" :push/live} (get-in (show/snapshot runtime) [:status :push-modes])))
      (is (= {"modes" :push-2} (get-in (show/snapshot runtime) [:status :controller-sessions])))
      (input! "modes" [0xb0 48 127]) (input! "modes" [0xb0 48 0]) (tick!)
      (is (= :push/cue-grid (push-2/mode (:local (session/snapshot device)))))
      (is (= {"modes" :push/cue-grid} (get-in (show/snapshot runtime) [:status :push-modes]))
          "Studio sees the session's mode")
      (input! "modes" [0xb0 87 127]) (tick!)
      (is (true? (blackout? runtime)) "In the cue grid it runs its action"))
      (finally (show/stop! runtime)))))

(deftest a-show-stores-bindings-every-push-of-that-kind-reads-live
  (testing "JSON text becomes typed bindings"
    (is (= {:action-bindings {:push-2 {87 :show/play 89 [{:mode :push/cue-grid :target [:show/blackout-set {:value true}]}]}
                              :push-3 {:note :show/pause}}}
           (action-bindings/normalize-settings
            {:action-bindings {:push-2 {:87 "show/play" "89" [{:mode "push/cue-grid" :target ["show/blackout-set" {:value true}]}]}
                               "push-3" {"note" "show/pause"}}}))))
  (testing "stored bindings are checked when written"
    (doseq [bad [{:action-bindings {:x-touch {1 :show/play}}}
                 {:action-bindings {:push-2 {71 :show/play}}}
                 {:action-bindings {:push-2 {87 :show/blackout-toggle}}}
                 {:action-bindings {:push-3 {"note" :show/play}}}
                 {:action-bindings []}]]
      (is (thrown? clojure.lang.ExceptionInfo (action-bindings/validate-settings! bad)) (pr-str bad))))
  (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)]
    (try
      (#'capture/connect-2! h "stored" {})
      (let [store! (fn [bindings]
                     (let [reply (show/submit! runtime :settings {:scope :controllers :values {:action-bindings bindings}})]
                       (tick!)
                       (:status (deref reply 1000 ::missing))))]
        (is (= :accepted (store! {"push-2" {"87" ["show/blackout-set" {:value true}]}})))
        (input! "stored" [0xb0 87 127] [0xb0 87 0]) (tick!)
        (is (true? (blackout? runtime)) "A session already connected picks up the stored binding")
        (is (= :rejected (store! {:push-2 {71 :show/play}})) "An encoder CC is refused")
        (testing "a Push 3 with no Tolglow parts of its own still reads them"
          (is (= :accepted (store! {:push-3 {"note" ["show/blackout-set" {:value false}]}})))
          (#'capture/connect-3! h "stored-3" {:layout layout :vector-encoders nil})
          (input! "stored-3" [0xb4 28 127] [0xb4 28 0]) (tick!)
          (is (false? (blackout? runtime)))))
      (finally (show/stop! runtime)))))

(deftest device-rebinding-matches-keyboard-rebinding
  (let [stored {:push-2 {87 :show/play 89 [:show/blackout-set {:value true}]} :push-3 {:note :show/play}}]
    (is (= {:push-2 {86 :show/play 89 [:show/blackout-set {:value true}]} :push-3 {:note :show/play}}
           (actions/device-rebind stored :push-2 86 :show/play))
        "The action's other control on that device is cleared, other devices keep theirs")
    (is (= {:push-2 {87 :show/play 89 :show/pause} :push-3 {:note :show/play}}
           (actions/device-rebind stored :push-2 89 :show/pause))
        "A control taken from another action moves over")
    (is (= {:push-2 {89 [:show/blackout-set {:value true}]} :push-3 {:note :show/play}}
           (actions/device-unbind stored :push-2 :show/play)))
    (is (= {:push-2 {87 :show/play 89 [:show/blackout-set {:value true}]}}
           (actions/device-reset stored :push-3 :show/play)))
    (is (= {:push-3 {:new :show/pause}} (actions/device-rebind nil :push-3 :new :show/pause)))))

(deftest learn-names-the-next-push-press-instead-of-running-it
  (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
        learn #(get-in (show/snapshot runtime) [:status :controller-learn])]
    (try
      (#'capture/connect-2! h "learn" {:action-bindings {88 [:show/blackout-set {:value true}]}})
      (is (= {:status :accepted :learning? true} (show/controller-learn! runtime {:on? true})))
      (is (true? (:learning? (learn))))
      (input! "learn" [0xb0 88 127] [0xb0 88 0]) (tick!)
      (is (true? (blackout? runtime)) "A button the session binds itself still runs while learning")
      (is (true? (:learning? (learn))))
      (#'capture/submit! h {:op :blackout/set :value false})
      (input! "learn" [0xb0 87 127] [0xb0 87 0]) (tick!)
      (is (= {:device-kind :push-2 :control 87 :session-id "learn"}
             (select-keys (:learned (learn)) [:device-kind :control :session-id])))
      (is (nil? (:learning? (learn))) "One press ends learn")
      (input! "learn" [0xb0 88 127] [0xb0 88 0]) (tick!)
      (is (true? (blackout? runtime)) "After learn, bindings run again")
      (show/controller-learn! runtime {:on? true})
      (show/controller-learn! runtime {:on? false})
      (is (nil? (:learning? (learn))) "Learn can be turned off")
      (is (not (#'show/controller-learning? runtime (+ (#'show/now-ms runtime) show/controller-learn-ms 1))))
      (finally (show/stop! runtime)))))

(deftest push-buttons-run-their-bound-registry-actions
  (doseq [[device-family press release]
          [[:push-3 [0xb4 28 127] [0xb4 28 0]]
           [:push-2 [0xb0 87 127] [0xb0 87 0]]]]
    (testing (name device-family)
      (let [{:keys [runtime input! tick!] :as h} (#'capture/harness)
            id (str "actions-" (name device-family))]
        (try
          (let [bindings {(if (= :push-3 device-family) :note 87) [:show/blackout-set {:value true}]}]
            (case device-family
              :push-3 (#'capture/connect-3! h id {:layout layout :vector-encoders nil :action-bindings bindings})
              :push-2 (#'capture/connect-2! h id {:action-bindings bindings}))
            (is (false? (blackout? runtime)))
            (input! id press)
            (tick!)
            (is (true? (blackout? runtime)) "The press runs the action's owner command")
            (input! id release)
            (tick!)
            (is (true? (blackout? runtime)) "The release runs nothing"))
          (finally (show/stop! runtime)))))))

(defn- refusal [connect]
  (try (connect) nil
       (catch clojure.lang.ExceptionInfo e
         (let [data (ex-data e)] (or (:push-3/error data) (:push-2/error data) (:code data))))))

(deftest action-bindings-must-name-device-actions-on-free-buttons
  (let [{:keys [runtime] :as h} (#'capture/harness)
        push-3 (fn [id bindings & [options]]
                 #(#'capture/connect-3! h id (merge {:layout layout :vector-encoders nil :action-bindings bindings} options)))]
    (try
      (doseq [[why connect] [["Studio-only action" (push-3 "a" {:note :show/blackout-toggle})]
                             ["missing argument" (push-3 "b" {:note :show/blackout-set})]
                             ["not captured" (push-3 "c" {:nope :show/play})]
                             ["Push 3 Undo keeps history" (push-3 "g" {:undo :show/play}
                                                                 {:layout (assoc-in layout [:buttons :undo] {:channel 4 :controller 40})})]
                             ["a Push 2 encoder" #(#'capture/connect-2! h "h" {:timeline-zoom-encoder false
                                                                               :action-bindings {14 :show/play}})]
                             ["a malformed target" (push-3 "i" {:note [:show/play nil :oops]})]
                             ["a Push 2 CC the profile uses" #(#'capture/connect-2! h "f" {:action-bindings {85 :show/play}})]
                             ["not a Push" #(show/connect-device! runtime :x-touch {:session-id "e" :action-bindings {1 :show/play}})]]]
        (testing why
          (is (= :invalid-action-bindings (refusal connect)))))
      (testing "a vector button is refused by whichever part checks it first"
        (is (#{:invalid-action-bindings :invalid-vector-encoders}
             (refusal #(#'capture/connect-3! h "d" {:layout layout :action-bindings {:b0 :show/play}})))))
      (finally (show/stop! runtime)))))

(deftest generic-midi-controls-run-stored-actions-and-learn
  (testing "controls, labels and validation"
    (is (= {:channel 0 :type :note :number 36} (actions/midi-control :ch1-note-36)))
    (is (nil? (actions/midi-control :ch17-cc-1)))
    (is (= "MIDI: ch 2 CC 20" (actions/device-control-label {:device-kind :midi :control :ch2-cc-20})))
    (is (= {:action-bindings {:midi {:ch1-note-36 :show/play}}}
           (action-bindings/normalize-settings {:action-bindings {"midi" {"ch1-note-36" "show/play"}}})))
    (doseq [bad [{:action-bindings {:midi {:note-36 :show/play}}}
                 {:action-bindings {:midi {:ch1-cc-20 {:mode :push/live :target :show/play}}}}]]
      (is (thrown? clojure.lang.ExceptionInfo (action-bindings/validate-settings! bad)) (pr-str bad)))
    (is (false? ((action-bindings/midi-free [{:event {:type :control-change :controller 20}}]) :ch3-cc-20))
        "A pattern without a channel takes every channel")
    (is (true? ((action-bindings/midi-free [{:event {:type :note-on :channel 0 :note 36} :cue-id "a"}]) :ch1-note-37))))
  (let [{:keys [runtime input! tick! transport]} (#'capture/harness)
        learn #(get-in (show/snapshot runtime) [:status :controller-learn])
        store! (fn [bindings]
                 (let [reply (show/submit! runtime :settings {:scope :controllers :values {:action-bindings bindings}})]
                   (tick!)
                   (:status (deref reply 1000 ::missing))))]
    (try
      (show/connect-device! runtime :midi {:session-id "pads" :transport (transport "pads") :schedule! nil
                                           :bindings [{:event {:type :note-on :channel 0 :note 40} :cue-id "nope"}]})
      (tick!)
      (is (= {"pads" :midi} (get-in (show/snapshot runtime) [:status :controller-sessions]))
          "Studio sees a generic MIDI session it can learn from")
      (is (= :accepted (store! {"midi" {"ch1-cc-20" ["show/blackout-set" {:value true}]
                                        "ch1-note-36" ["show/blackout-set" {:value false}]
                                        "ch1-note-40" ["show/blackout-set" {:value true}]}})))
      (input! "pads" [0xb0 20 1] [0xb0 20 90]) (tick!)
      (is (true? (blackout? runtime)) "A CC above 0 runs the action")
      (show/submit! runtime {:op :blackout/set :value false}) (tick!)
      (input! "pads" [0xb0 20 127]) (tick!)
      (is (false? (blackout? runtime)) "A CC still held does not run again")
      (input! "pads" [0xb0 20 0] [0xb0 20 64]) (tick!)
      (is (true? (blackout? runtime)) "Back to 0 and up again is a new press")
      (input! "pads" [0x90 36 100] [0x80 36 0]) (tick!)
      (is (false? (blackout? runtime)) "A note runs its action")
      (input! "pads" [0x90 40 100] [0x80 40 0]) (tick!)
      (is (false? (blackout? runtime)) "The session's own binding keeps its control")
      (show/controller-learn! runtime {:on? true})
      (input! "pads" [0x91 50 100] [0x81 50 0]) (tick!)
      (is (= {:device-kind :midi :control :ch2-note-50 :session-id "pads"}
             (select-keys (:learned (learn)) [:device-kind :control :session-id])))
      (finally (show/stop! runtime)))))

(deftest generic-midi-review-cases
  (is (= {:action-bindings {:midi {:ch1-note-36 :show/play}}}
         (action-bindings/normalize-settings {:action-bindings {:midi {"ch01-note-036" "show/play"}}}))
      "One spelling per control")
  (is (thrown? clojure.lang.ExceptionInfo (action-bindings/validate-settings! {:action-bindings {:midi {:ch01-note-36 :show/play}}})))
  (is (nil? (action-bindings/midi-button {:type :control-change :controller 20 :value 1.0})) "No channel, no control")
  (is (= [:ch1-cc-20 true] (action-bindings/midi-button {:type :control-change :channel 0 :controller 20 :value 1.0})))
  (is (true? ((action-bindings/midi-free [{:event {:type :note-on :channel 0} :cue-id "a"}]) :ch1-cc-20))
      "A note cue binding never takes a CC")
  (is (= {:action-bindings {:push-3 {:push3/foo :show/play}}}
         (action-bindings/normalize-settings {:action-bindings {:push-3 {:push3/foo :show/play}}}))))

(deftest the-palette-switches-push-modes-by-pressing-overlay-buttons
  (is (= {:push/step-editor [[0xb4 28 127] [0xb4 28 0]]}
         (push-3/mode-buttons {:layout layout :step-editor {:button :note}})))
  (is (= {:push/cue-grid [[0xb0 88 127] [0xb0 88 0]]} (push-2/mode-buttons {:cue-grid {:buttons {88 :cue-grid/reorder}}}))
      "A grid with only Reorder opens and closes with it")
  (let [{:keys [runtime tick!] :as h} (#'capture/harness)
        modes #(get-in (show/snapshot runtime) [:status :push-modes])]
    (try
      (#'capture/connect-2! h "grid" {:active-cue-grid? true :action-bindings {87 :push/open-cue-grid}})
      (testing "a button on the same Push opens it without waiting on its own lock"
        (let [started (System/nanoTime)]
          ((:input! h) "grid" [0xb0 87 127] [0xb0 87 0])
          (is (< (- (System/nanoTime) started) 2e9) "The press doesn't wait out the 5 s device reply"))
        (loop [n 0] (when (and (< n 100) (not= {"grid" :push/cue-grid} (modes))) (Thread/sleep 20) (recur (inc n))))
        (is (= {"grid" :push/cue-grid} (modes)))
        (show/push-mode-set! runtime {:mode :push/live}))
      (is (= {:status :accepted :sessions {"grid" :push/cue-grid}} (show/push-mode-set! runtime {:mode :push/cue-grid})))
      (is (= {"grid" :push/cue-grid} (modes)))
      (testing "quick repeated commands run in order and don't undo each other"
        (let [replies (doall (repeatedly 3 #(show/submit! runtime {:op :push/mode-set :mode :push/cue-grid})))]
          (is (every? #(= :accepted (:status (deref % 2000 ::missing))) replies))
          (is (= {"grid" :push/cue-grid} (modes)))))
      (is (= :rejected (:status (show/push-mode-set! runtime {:mode :push/step-editor}))) "Push 2 has no step editor")
      (is (= :rejected (:status (show/push-mode-set! runtime {:mode :normal}))) "A Studio mode")
      (is (= :human-only (:code (show/push-mode-set! runtime {:mode :push/live :source {:adapter :agent}}))))
      (testing "the registry action runs through the command path"
        (let [command (actions/device-command :push/close-overlay :midi)
              reply (show/submit! runtime command)]
          (tick!)
          (is (= :accepted (:status (deref reply 2000 ::missing))))
          (is (= {"grid" :push/live} (modes)))))
      (finally (show/stop! runtime)))))
