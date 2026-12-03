(require '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.audio.shape :as shape]
         '[tolglow.effects.parameter-sources :as sources]
         '[tolglow.demo :as demo]
         '[tolglow.qa.audio-lfo-studio :as studio]
         '[tolglow.show :as show])

(defn await-accepted [reply]
  (let [result (deref reply 5000 nil)]
    (assert (= :accepted (:status result)) (pr-str result))
    result))

(defn check-change [old value waveform]
  (let [status (:status value)
        geometry [:from :to :morph-start-beat :morph-beats :commits :history]
        held? (or (= :low-confidence status)
                  (and (= :silent status) (= :hold (get-in value [:config :on-silence]))))]
    (when (and old held?)
      (assert (= (select-keys (:value old) geometry) (select-keys value geometry)) (str "Lost held shape " (:id value)))
      (assert (= (:waveform old) waveform) "Changed the published waveform while holding"))
    (when (and (= :silent status) (= :release (get-in value [:config :on-silence])))
      (assert (every? zero? (:to value)) "Silence did not release to low"))
    {:value value :waveform waveform
     :event {:status status :seq (get-in value [:source-seq :seq])
             :bar (get-in value [:last :window :index]) :version (:version waveform)
             :confidence (get-in value [:last :confidence])}}))

(defn observe [model id state]
  (let [value (get-in model [:audio-lfos :lfos id])
        seq-id (get-in value [:source-seq :seq])]
    (if (or (nil? seq-id) (= seq-id (get-in state [:last id :event :seq])))
      state
      (let [result (check-change (get-in state [:last id]) value
                                 (get-in model [:waveforms :waveforms (:waveform-id value)]))]
        (-> state (assoc-in [:last id] result) (update-in [:events id] (fnil conj []) (:event result)))))))

(defn run [passage-id]
  (let [ref-rt (atom nil) mute? (atom false) bpm 180.0
        stop-at (+ (System/nanoTime) 90000000000)
        passage (fixtures/passage passage-id {:bpm bpm :bars 8})
        now-ms (fn [] (let [{:keys [origin-nanos time-ms]} @(:clock @ref-rt)]
                        (+ time-ms (/ (- (System/nanoTime) origin-nanos) 1.0e6))))
        transport (fn [] (cond-> (get-in @(:state @ref-rt) [:model :transport])
                           (= passage-id :delay-synth) (update :beat - (* bpm (/ 30.0 60000.0)))))
        rt (show/start! {:model (assoc-in (demo/model) [:transport :bpm] bpm)
                         :workspace-options nil :recovery false
                         :audio-options {:open-source! (studio/paced-source now-ms transport passage bpm #(deref mute?))}})]
    (reset! ref-rt rt)
    (try
      (doseq [id [:hold :release]]
        (await-accepted (show/submit! rt {:op :audio-lfo/configure :lfo-id id :config {:band :full :extract :cycle
                          :on-silence id :rest-shape :low :morph {:bars 2}}})))
      (let [launch (await-accepted (show/submit! rt {:op :cue/launch :cue-id :breathe :launch {:mode :persistent}}))
            instance (:instance-id launch)]
        (await-accepted (show/submit! rt :modulation-bind {:instance-id instance :param :level
                        :binding {:type :lfo :waveform :audio/hold :period {:beats 1} :from 0.0 :to 1.0 :phase-reference :transport}}))
        (show/audio-action! rt :start {:default? true :sample-rate 48000 :channels 1 :block-frames 480})
        (loop [state {} max-error 0.0 last-frame nil frames 0]
          (let [{:keys [model]} @(:state rt)
                state (reduce #(observe model %2 %1) state [:hold :release])
                held (get-in state [:last :hold :value]) beat (get-in model [:transport :beat])
                expected (when held (shape/table-value (lfo/shape-at held beat) beat))
                computed (when held (get-in (sources/sample model {:beat beat :time-ms (get-in model [:transport :time-ms])} {})
                                            [:overrides instance :level]))
                err (if held (Math/abs (- expected computed)) 0.0)
                frames (if (and held (not= beat last-frame)) (inc frames) frames)
                max-error (max err max-error)]
            (assert (< (System/nanoTime) stop-at) "Owner failed to advance in the allotted time")
            (reset! mute? (<= 32 beat 49))
            (if (< beat 84)
              (do (Thread/sleep 15) (recur state max-error beat frames))
              (do
                (doseq [id [:hold :release] :let [events (get-in state [:events id])]]
                  (println id (pr-str events))
                  (assert (some #(and (= :low-confidence (:status %))
                                      (if (= passage-id :guitar-phrase) (even? (:bar %)) (< (:bar %) 8))) events)
                          "No low-confidence played window")
                  (when (= passage-id :delay-synth)
                    (assert (some (fn [[prior current]]
                                    (and (= :ok (:status prior)) (= :low-confidence (:status current))
                                         (= (:version prior) (:version current))))
                                  (partition 2 1 events))
                            "A rejected extraction must preserve the preceding accepted shape"))
                  (assert (some #(and (= :silent (:status %)) (<= 9 (:bar %) 11)) events) "No deliberately muted window")
                  (assert (some #(and (= :ok (:status %)) (>= (:bar %) 13)) events) "No recovery after silence"))
                (prn {:sampled-owner-frames frames :maximum-bound-parameter-error max-error})
                (assert (< max-error 1.0e-9))
                (assert (> frames 100)))))))
      (finally (show/stop! rt)))))

(try (run (keyword (or (first *command-line-args*) "guitar-phrase")))
     (finally (shutdown-agents)))
