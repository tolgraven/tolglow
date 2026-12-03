(require '[afterglow.control.devices.session :as device-session]
         '[afterglow.control.model :as model]
         '[tolglow.cue-timing :as cue-timing]
         '[tolglow.effects.post :as post]
         '[tolglow.show :as show])

(def source {:adapter :repl :session-id "review"})
(def fixtures
  [{:id :a :universe 1 :address 1 :channels {:dimmer 1} :position [-1 1 0]}
   {:id :b :universe 1 :address 2 :channels {:dimmer 1} :position [1 1 0]}])
(def ordinary {:id :retunable :version 1 :params {} :outputs {:dimmer 0.6}})
(def under {:id :under :version 1 :params {} :outputs {:dimmer 0.6}})
(def mask-v1 (post/group-blackout :retunable))
(def mask-v2 (assoc mask-v1 :version 2))
(def cue {:id :tested :version 1 :effect-id :retunable :selector {:fixture-ids [:a]} :priority 1000})
(def emit show/submit!)

(defn scenario! [scenario effect-at-press publish? off-ms]
  (let [initial (-> (model/new-show {:show-id "press-review" :rig {:fixtures fixtures}
                                     :transport {:beat 0 :bpm 120 :playing? true}})
                    (assoc-in [:registry :effects] {:retunable effect-at-press :under under})
                    (assoc-in [:registry :cues] {:tested cue :under {:id :under :version 1 :effect-id :under}})
                    (assoc-in [:pages :main :cells] {[0 0] :tested}))
        output (atom nil)
        rt (show/create-runtime {:model initial :batch? true :workspace-options nil
                                 :worker-timeout-ms 10000 :background-compile false :background-observers false
                                 :effect-log! (fn [_])
                                 :sink {:send! (fn [universes _]
                                                 (reset! output (mapv #(bit-and 255 %) (take 2 (get universes 1)))))}})
        clock (atom 0)
        received (atom nil)
        dispatched (atom [])
        launch-id (atom nil)
        steps (atom [])]
    (letfn [(tick! [at]
              (reset! clock at)
              (show/tick! rt at)
              (assert (nil? (get-in @(:state rt) [:status :error])) (:status @(:state rt))))
            (input! [at bytes]
              (reset! clock at)
              (@received bytes))
            (record! [step]
              (let [state (:model @(:state rt))
                    published (get-in state [:registry :effects :retunable])
                    receipt (when @launch-id (cue-timing/receipt state @launch-id))
                    instances (filter #(= :tested (:cue-id %)) (vals (:instances state)))]
                (swap! steps conj {:step step :ms @clock :dimmer @output :beat (get-in state [:transport :beat])
                                   :current-version (:version published) :current-mask? (boolean (:blackout-mask? published))
                                   :receipt (select-keys receipt [:status :code :mode :reason :due-beat :instance-id])
                                   :instances (mapv #(assoc (select-keys % [:id :launch-mode :effect-version])
                                                            :mask? (boolean (get-in % [:definition :blackout-mask?]))) instances)})))
            (submit-from-pad!
              ([owner payload] (submit-from-pad! owner :command payload nil))
              ([owner type payload] (submit-from-pad! owner type payload nil))
              ([owner type payload authority]
               (when (= :cue/launch (:op payload)) (reset! launch-id (:command-id payload)))
               (swap! dispatched conj (assoc (select-keys payload [:op :cue-id :launch :grid :launch-command-id]) :at @clock))
               (let [reply (emit owner type payload authority)]
                 (tick! @clock)
                 reply)))]
      (try
        (let [reply (emit rt :command {:op :cue/launch :cue-id :under :source source} nil)]
          (tick! 0)
          (assert (= :accepted (:status (deref reply 1000 {})))))
        (record! :before)
        (assert (= [153 153] @output) @steps)
        (with-redefs [show/now-ms (fn [_] @clock)
                      show/submit! submit-from-pad!]
          (let [transport {:open! #(reset! received %) :send! (fn [_ _]) :close! (fn [_] (reset! received nil))}
                device (show/connect-device! rt :push-3
                          {:session-id "review-push" :schedule! nil :transport transport :user-mode? true
                           :expression-mode :poly-aftertouch :launch-mode :persistent :launch-grid {:beats 1}
                           :layout {:pads {[0 0] {:channel 0 :note 36}}}})]
            (input! 125 [0x90 36 127])
            (record! :press)
            (assert (= {:status :pending :due-beat 1} (select-keys (:receipt (peek @steps)) [:status :due-beat])) @steps)
            (when publish?
              (let [reply (emit rt :definition {:kind :effects :definition mask-v2 :origin source} nil)]
                (tick! 250)
                (assert (= :accepted (:status (deref reply 1000 {}))) (deref reply 1000 {})))
              (record! :publish))
            (when (< off-ms 500)
              (input! off-ms [0x80 36 0])
              (tick! off-ms)
              (record! :release))
            (tick! 500)
            (record! :beat)
            (when (> off-ms 500)
              (input! off-ms [0x80 36 0])
              (tick! off-ms)
              (record! :release))
            (tick! 750)
            (record! :later)
            (let [result {:scenario scenario :commands @dispatched :stages @steps :errors (:errors (device-session/snapshot device))}]
              (assert (empty? (:errors result)) result)
              (prn result)
              result)))
        (finally (show/stop! rt))))))

(defn by-step [result stage]
  (some #(when (= stage (:step %)) %) (:stages result)))

(let [race (scenario! :retune-release-before ordinary true 375)
      race-after (scenario! :retune-release-after ordinary true 525)
      held (scenario! :stable-mask-release-after mask-v1 false 525)
      cancelled (scenario! :stable-mask-release-before mask-v1 false 375)]
  (doseq [result [race race-after]]
    (assert (empty? (:instances (by-step result :later))) result)
    (assert (= [153 153] (:dimmer (by-step result :beat)) (:dimmer (by-step result :later))) result)
    (assert (= [:missed :held-cue] ((juxt :status :code) (:receipt (by-step result :beat)))) result)
    (assert (= [[:cue/launch :persistent]] (mapv (juxt :op #(get-in % [:launch :mode])) (:commands result))) result))
  (assert (= [0 153] (:dimmer (by-step held :beat))) held)
  (assert (= [153 153] (:dimmer (by-step held :release))) held)
  (assert (= :cancelled (get-in (by-step cancelled :beat) [:receipt :status])) cancelled)
  (assert (= [153 153] (:dimmer (by-step cancelled :beat))) cancelled)
  (prn {:stable-hold-controls :pass :stale-persistent-launch-rejected true}))
(shutdown-agents)
