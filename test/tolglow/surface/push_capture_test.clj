(ns tolglow.surface.push-capture-test
  "The Push Capture button (#671): recorded Push 2 and Push 3 MIDI through
  show/connect-device! runs the same retrospective capture as Studio's
  Capture button and show/capture-phrase!. Capture transports only; Live is
  not involved (sending a capture to Live is separate work)."
  (:require [afterglow.control.codecs.push-2 :as codec]
            [afterglow.control.devices.session :as session]
            [afterglow.control.model :as control]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [tolglow.integrations.phrase-clip :as clip]
            [tolglow.show :as show]
            [tolglow.studio :as studio]))

(def ^:private registry
  {:effects {:wash {:id :wash :version 1 :category :light
                    :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                    :outputs {:dimmer {:op :param :key :level}}}}
   :cues {:wash {:id :wash :effect-id :wash :version 1}}})

(defn- runtime [options]
  (show/create-runtime
   (merge {:model (control/new-show {:show-id :push-capture :transport {:playing? true :beat 0.0 :bpm 120.0}
                                     :registry registry
                                     :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
           :sink {:send! (fn [_ _])} :workspace-options nil}
          options)))

(defn- at! [rt beat payload]
  (let [reply (show/submit! rt :command (assoc payload :source {:adapter :repl :session-id "capture"}))]
    (show/tick! rt (long (* 500 beat)))
    (deref reply 1000 ::missing)))

(defn- perform!
  "One launch of :wash from beat 1 to beat 3, then four more beats."
  [rt]
  (show/tick! rt 0)
  (let [id (:instance-id (at! rt 1 {:op :cue/launch :cue-id :wash :launch {:mode :persistent :params {:level 0.25}}}))]
    (at! rt 3 {:op :instance/end :instance-id id})
    (doseq [b (range 3 8)] (show/tick! rt (* 500 b)))))

(defn- transport [receiver sent]
  {:open! (fn [receive!] (reset! receiver receive!) :capture)
   :send! (fn [_ batch] (swap! sent into batch))
   :close! (fn [_])})

(defn- captures [rt] (:captures (show/capture-action! rt :status {})))

(deftest a-push-2-capture-button-captures-the-last-bars
  (let [rt (runtime {:phrase-capture {:bars 2}})
        receiver (atom nil) sent (atom [])]
    (try
      (perform! rt)
      (let [device (show/connect-device! rt :push-2 {:session-id "push2-capture" :schedule! nil :led-batch-size 16
                                                     :capture-button 87 :midi (transport receiver sent)})
            input! #(@receiver %)]
        (doseq [index (range 128)] (input! (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
        (is (zero? (captures rt)))
        (testing "a press captures once through repeated down messages and release"
          (input! [0xb0 87 127])
          (is (= 1 (captures rt)))
          (input! [0xb0 87 127])
          (input! [0xb0 87 127])
          (is (= 1 (captures rt)))
          (input! [0xb0 87 0])
          (is (= 1 (captures rt)))
          (is (= {:capture-id 1 :bars 2 :notes 1 :cues [:wash]}
                 (select-keys (:last (show/capture-action! rt :status {})) [:capture-id :bars :notes :cues]))
              "The same capture Studio shows, from the same buffer"))
        (testing "the next press is the next capture, and Studio's MIDI download is that capture"
          (input! [0xb0 87 127])
          (input! [0xb0 87 0])
          (is (= 2 (captures rt)))
          (is (= "tolglow-capture-2.mid" (:filename (show/capture-action! rt :smf {})))))
        (is (not-any? #(= [0xb0 87] (when (vector? %) (subvec % 0 2))) @sent) "The button sends nothing back")
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! rt)))))

(deftest a-push-3-capture-button-is-a-captured-user-mode-button
  (let [rt (runtime {:phrase-capture {:bars 2}})
        receiver (atom nil) sent (atom [])]
    (try
      (perform! rt)
      (let [device (show/connect-device! rt :push-3
                                         {:session-id "push3-capture" :user-mode? true :factory-buttons? false :schedule! nil
                                          :expression-mode :poly-aftertouch
                                          :layout {:pads {[0 0] {:channel 0 :note 36}}
                                                   :buttons {:capture {:channel 0 :controller 65}}}
                                          :capture-button :capture :transport (transport receiver sent)})]
        (testing "repeated down messages and release keep the first take"
          (@receiver [0xb0 65 127])
          (is (= 1 (captures rt)))
          (@receiver [0xb0 65 127])
          (@receiver [0xb0 65 127])
          (is (= 1 (captures rt)))
          (@receiver [0xb0 65 0])
          (is (= 1 (captures rt)))
          (is (= [:wash] (get-in (show/capture-action! rt :status {}) [:last :cues]))))
        (testing "a fresh press captures again"
          (@receiver [0xb0 65 127])
          (@receiver [0xb0 65 0])
          (is (= 2 (captures rt))))
        (is (empty? @sent) "Nothing is sent to the Push")
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! rt)))))

(deftest a-push-capture-cannot-store-a-take-after-the-show-stops
  (let [rt (runtime {:phrase-capture {:bars 2}})
        receiver (atom nil)
        allocating (promise)
        resume (promise)
        allocate clip/allocate-layout]
    (try
      (perform! rt)
      (show/connect-device! rt :push-3
                            {:session-id "push3-capture" :user-mode? true :factory-buttons? false :schedule! nil
                             :expression-mode :poly-aftertouch
                             :layout {:pads {[0 0] {:channel 0 :note 36}}
                                      :buttons {:capture {:channel 0 :controller 65}}}
                             :capture-button :capture :transport (transport receiver (atom []))})
      (let [receive! @receiver
            stored #(select-keys @(:phrase-capture rt) [:captures :last :layout])
            before (stored)]
        (with-redefs [clip/allocate-layout (fn [layout registry targets]
                                           (deliver allocating true)
                                           (when-not (deref resume 5000 false)
                                             (throw (ex-info "Push capture did not resume" {})))
                                           (allocate layout registry targets))]
          (let [pending (future (receive! [0xb0 65 127]) :returned)]
            (try
              (is (true? (deref allocating 5000 false)))
              (is (= :stopped (deref (future (show/stop! rt) :stopped) 1000 nil)))
              (finally (deliver resume true)))
            (is (= :returned (deref pending 5000 nil)))))
        (is (= before (stored)))
        (receive! [0xb0 65 0])
        (receive! [0xb0 65 127])
        (is (= before (stored))))
      (finally (deliver resume true) (show/stop! rt)))))

(deftest capture-buttons-are-checked-and-a-disabled-capture-keeps-the-session
  (let [rt (runtime {:phrase-capture false})
        receiver (atom nil) sent (atom [])]
    (try
      (testing "a Push 3 Capture button must be captured and unbound"
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Capture button"
                              (show/connect-device! rt :push-3 {:session-id "p3" :user-mode? true :factory-buttons? false :schedule! nil
                                                                :expression-mode :poly-aftertouch
                                                                :layout {:pads {[0 0] {:channel 0 :note 36}}}
                                                                :capture-button :capture
                                                                :transport (transport (atom nil) (atom []))}))))
      (let [device (show/connect-device! rt :push-2 {:session-id "push2-off" :schedule! nil
                                                     :capture-button 87 :midi (transport receiver sent)})]
        (doseq [index (range 128)] (@receiver (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
        (@receiver [0xb0 87 127])
        (is (empty? (:errors (session/snapshot device))) "A refused capture is logged, not a device error")
        (is (= :active (:status (session/snapshot device)))))
      (finally (show/stop! rt)))))

(def ^:private mpe-capture-options
  {:session-id "push3-mpe-capture" :user-mode? true :factory-buttons? false :schedule! nil
   :expression-mode :mpe :zone {:manager-channel 0 :member-channels [1 2 3]}
   :mpe-note-cells {36 [0 0]}
   :capture-button :capture-probe :button-bindings {:other :shift}
   ;; CC 74 is also the standard MPE Slide controller on member channels.
   :layout {:buttons {:capture-probe {:channel 4 :controller 74}
                      :other {:channel 4 :controller 66}}}})

(deftest push-3-mpe-capture-uses-the-configured-fixed-button
  (doseq [gestures? [false true]]
    (testing (str "Cue gestures " (if gestures? "enabled" "disabled"))
      (let [rt (runtime {:phrase-capture {:bars 2}})
            receiver (atom nil) sent (atom [])
            app (studio/handler rt)
            options (assoc mpe-capture-options :cue-gestures? gestures?
                           :transport (transport receiver sent))
            connect! #(show/connect-device! rt :push-3 options)
            down [0xb4 74 127] up [0xb4 74 0]]
        (try
          (perform! rt)
          (let [device (connect!)
                receive! @receiver
                local #(:local (session/snapshot device))
                decoder #(get-in (local) [:mpe :decoder])]
            (testing "only the configured fixed channel and controller capture"
              (receive! [0xb5 74 127])
              (receive! [0xb4 66 127])
              (is (contains? (get-in (local) [:controls :buttons]) :other))
              (receive! [0xb4 66 0])
              (is (not (contains? (get-in (local) [:controls :buttons]) :other)))
              (receive! up)
              (is (zero? (captures rt))))
            (testing "member notes and Slide keep their independent expression"
              (receive! [0x91 36 100])
              (receive! [0x92 36 101])
              (receive! [0xb1 74 127])
              (receive! [0xb2 74 0])
              (is (= #{[1 36] [2 36]} (set (keys (:voices (decoder))))))
              (is (= [1.0 0.0] (mapv #(get-in (decoder) [:channels % :slide]) [1 2])))
              (receive! [0x81 36 0])
              (is (= #{[2 36]} (set (keys (:voices (decoder))))))
              (receive! [0x82 36 0])
              (is (empty? (:voices (decoder))))
              (is (zero? (captures rt))))
            (testing "the first press publishes the same take to the REPL and Studio"
              (receive! down)
              (let [take-summary (get-in (show/capture-action! rt :status {}) [:last])
                    studio-status (app {:request-method :get :uri "/api/capture"
                                        :headers {"host" "localhost"}})]
                (is (= {:capture-id 1 :bars 2 :notes 1 :cues [:wash]}
                       (select-keys take-summary [:capture-id :bars :notes :cues])))
                (is (= 200 (:status studio-status)))
                (is (= [1 1 ["wash"]]
                       ((juxt :captures #(get-in % [:last :capture-id]) #(get-in % [:last :cues]))
                        (json/read-str (:body studio-status) :key-fn keyword)))))
              (receive! [0xb4 74 1])
              (receive! [0xb1 74 0])
              (receive! down)
              (is (= 1 (captures rt)))
              (receive! up)
              (is (= 1 (captures rt)))
              (receive! down)
              (is (= 2 (captures rt)))
              (is (empty? (:errors (session/snapshot device)))))
            (testing "reconnecting while held starts a new hold and retires old callbacks"
              (show/disconnect-device! rt (:session-id options))
              (is (= :closed (:status (session/snapshot device))))
              (let [replacement (connect!)]
                (receive! up)
                (receive! down)
                (is (= 2 (captures rt)))
                (@receiver down)
                (receive! up)
                (@receiver down)
                (is (= 3 (captures rt)))
                (is (empty? (:errors (session/snapshot replacement)))))
              (is (empty? @sent))))
          (finally (show/stop! rt)))))))

(deftest push-3-mpe-capture-refuses-a-member-channel-binding-before-open
  (let [rt (runtime {})
        receiver (atom nil)
        options (-> mpe-capture-options
                    (assoc :transport (transport receiver (atom [])))
                    (assoc-in [:layout :buttons :capture-probe :channel] 1))]
    (try
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"outside MPE member channels"
                            (show/connect-device! rt :push-3 options)))
      (is (nil? @receiver))
      (finally (show/stop! rt)))))

(deftest push-3-mpe-capture-hold-survives-a-scheduled-cue-receipt
  (doseq [gestures? [false true]]
    (testing (str "Cue gestures " (if gestures? "enabled" "disabled"))
      (let [rt (runtime
                {:phrase-capture {:bars 2}
                 :model (control/new-show
                         {:show-id :push-capture-scheduled :transport {:playing? true :beat 0.0 :bpm 120.0}
                          :registry (assoc-in registry [:cues :member-wash]
                                              {:id :member-wash :version 1 :effect-id :wash :held true})
                          :pages {:main {:id :main :cells {[0 0] :member-wash}}}
                          :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})})
            receiver (atom nil)
            time-ms (atom 3500)
            submit! show/submit!
            options (assoc mpe-capture-options :cue-gestures? gestures? :launch-grid {:beats 4}
                           :param-mappings {:level :slide} :transport (transport receiver (atom [])))
            down [0xb4 74 127] up [0xb4 74 0]]
        (try
          (perform! rt)
          (with-redefs [show/now-ms (fn [_] @time-ms)
                        show/submit! (fn submit-and-tick
                                       ([owner command] (submit-and-tick owner :command command nil))
                                       ([owner type command] (submit-and-tick owner type command nil))
                                       ([owner type command authority]
                                        (let [reply (submit! owner type command authority)]
                                          (show/tick! owner (swap! time-ms inc))
                                          reply)))]
            (let [device (show/connect-device! rt :push-3 options)
                  receive! @receiver]
              (receive! down)
              (is (= 1 (captures rt)))
              (receive! [0x91 36 100])
              (let [{:keys [command-id status]} (:last-ack (session/snapshot device))]
                (is (= :pending status))
                (show/tick! rt (reset! time-ms 4100))
                (session/refresh! device)
                (let [{:keys [status instance-id]} (show/quantized-cue-status rt command-id)
                      path (if gestures? [:local :controls :cue-gesture :selection :instance-id]
                               [:local :mpe :selected-instance])]
                  (is (= :fired status))
                  (is (string? instance-id))
                  (is (= instance-id (get-in (session/snapshot device) path)))))
              (receive! down)
              (is (= 1 (captures rt)))
              (receive! up)
              (is (= 1 (captures rt)))
              (receive! down)
              (is (= 2 (captures rt)))
              (receive! [0x81 36 0])
              (is (empty? (:errors (session/snapshot device))))))
          (finally (show/stop! rt)))))))
