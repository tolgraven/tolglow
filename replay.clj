(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.gesture-curve :as curve]
         '[tolglow.signal-tracks.recorder :as recorder]
         '[tolglow.transit :as wire])

(def out (io/file (or (first *command-line-args*) ".")))
(def packets (atom []))
(def model (assoc-in (demo/model) [:registry :effects :ember :params :steps]
                     {:type :integer :default 0 :bounds [0 8]}))
(defn runtime []
  (show/create-runtime {:model model :recovery false :workers 1 :workspace-options nil}))
(defn submit-at! [rt time-ms commands]
  (let [pending (mapv (fn [[cmd auth]] (show/submit! rt :command cmd auth)) commands)]
    (show/tick! rt time-ms)
    (mapv #(deref % 1000 nil) pending)))
(defn start! [rt]
  (:instance-id (first (submit-at! rt 0 [[{:op :cue/launch :cue-id :ember :launch {:params {:level 0.12}}} nil]]))))
(defn current [rt id]
  (let [state @(:state rt)]
    {:level (get-in state [:model :instances id :params :level])
     :steps (get-in state [:model :instances id :params :steps])
     :dimmer-byte (Byte/toUnsignedInt (aget ^bytes (get-in state [:output :universes 1]) 0))}))
(defn overwrite [id]
  {:op :param/set :instance-id id :param :level :value 0.42 :source {:adapter :automation}})
(defn replay! [bundle original-ticks]
  (let [rt (runtime)]
    (try
      (let [id (start! rt)
            cursor (tracks/replay-start (tracks/replay-cursor bundle) (:model @(:state rt)))]
        (loop [times original-ticks cursor cursor frames []]
          (if-let [time-ms (first times)]
            (let [[rows cursor] (tracks/due cursor time-ms)
                  commands (mapv #(vector (tracks/replay-command %) nil) rows)
                  commands (cond-> commands (= time-ms 2100) (conj [(overwrite id) nil]))
                  receipts (submit-at! rt time-ms commands)]
              (assert (every? #(= :accepted (:status %)) receipts))
              (recur (next times) (tracks/replay-observe cursor (:model @(:state rt)))
                     (conj frames (assoc (current rt id) :time-ms time-ms
                                         :ordered-writes (mapv (comp (juxt :param :value) first) commands)))))
            {:frames frames :delivered (:delivered cursor) :skipped (:skipped cursor)})))
      (finally (show/stop! rt)))))

(.mkdirs out)
(with-redefs [show/device-command-wait-ms 0]
  (let [rt (runtime)
        id (start! rt)
        receive (atom nil)
        ticks (atom [])
        original (atom [])
        authority {:operator-id "studio/trace-fixture"}
        integer-gesture {:instance-id id :param :steps :control-id :steps :gesture-id "steps"
                         :source {:adapter :studio :session-id "gesture-510-demo"}}
        send! (fn [time-ms bytes]
                (swap! packets conj {:time-ms time-ms :bytes bytes})
                (@receive bytes))
        tick! (fn [t]
                (show/tick! rt t)
                (swap! ticks conj t)
                (swap! original conj (assoc (current rt id) :time-ms t)))
        capture (recorder/attach! rt {:id "gesture-510-demo" :attached-to {:kind :rehearsal-take}
                                      :record-gestures? true :sources #{:control}})]
    (try
      (show/connect-device!
        rt :push-3 {:session-id "gesture-510-demo" :user-mode? true :expression-mode :poly-aftertouch
                    :layout {:encoder-touches {:level {:channel 2 :note 9}}
                             :encoders {:level {:channel 2 :controller 19}}
                             :encoder-slots {:level 0}}
                    :encoder-bindings {:level {:param :level :step 0.010}}
                    :schedule! (fn [_] (fn []))
                    :display {:device :push-3 :input :view :open! (constantly :capture-display)
                              :render! (fn [_ _]) :close! (fn [_])}
                    :midi {:open! (fn [callback] (reset! receive callback) :capture)
                           :send! (fn [_ _] (throw (ex-info "Unexpected MIDI output" {})))
                           :close! (fn [_])}})
      (send! 25 [0x92 9 127])
      (tick! 25)
      (doseq [index (range 64)]
        (let [t (* 25 (+ index 2))]
          (when (= index 30)
            (show/submit! rt :command (assoc integer-gesture :op :gesture/begin) authority)
            (doseq [[sequence step] [[1 3] [2 7] [3 2]]]
              (show/submit! rt :command (assoc integer-gesture :op :gesture/sample :sequence sequence :value step) authority))
            (show/submit! rt :command (assoc integer-gesture :op :gesture/end :last-sequence 3) authority))
          (send! t [0xb2 19 (if (= 3 (mod index 8)) 2 (if (= 4 (mod index 8)) 127 1))])
          (tick! t)))
      (send! 1650 [0x82 9 0])
      (tick! 1650)
      (send! 1975 [0xb0 57 127])
      (tick! 1975)
      (send! 2000 [0x92 9 127])
      (tick! 2000)
      (send! 2025 [0xb0 57 0])
      (tick! 2025)
      (send! 2100 [0xb2 19 12])
      (send! 2100 [0x82 9 0])
      (show/submit! rt :command (overwrite id))
      (tick! 2100)
      (let [raw (recorder/finish! capture)
            track (tracks/track raw "control/push-3/ember/level@gesture-510-demo")
            compact (curve/compact track 0.024)
            expanded (curve/expand compact)
            approximated (curve/replay-bundle raw compact)
            raw-replay (replay! raw @ticks)
            compact-replay (replay! approximated @ticks)
            raw-values (mapv :level (:frames raw-replay))
            compact-values (mapv :level (:frames compact-replay))
            metrics {:raw-rows (count (:rows track))
                     :knots (count (get-in compact [:track :knots]))
                     :raw-bytes (alength (.getBytes (wire/encode track) "UTF-8"))
                     :compact-bytes (alength (.getBytes (wire/encode compact) "UTF-8"))
                     :tolerance 0.024
                     :sample-error (:max-error compact)
                     :committed-replay-error (reduce max 0.0 (map #(Math/abs (double (- %1 %2))) raw-values compact-values))
                     :dimmer-byte-error (reduce max 0 (map #(Math/abs (long (- %1 %2)))
                                                          (map :dimmer-byte (:frames raw-replay))
                                                          (map :dimmer-byte (:frames compact-replay))))
                     :deliveries [(:delivered raw-replay) (:delivered compact-replay)]}]
        (assert (= 66 (:raw-rows metrics)))
        (assert (= [69 69] (:deliveries metrics)))
        (assert (< (:knots metrics) (:raw-rows metrics)))
        (assert (< (:compact-bytes metrics) (:raw-bytes metrics)))
        (assert (<= (:committed-replay-error metrics) (:tolerance metrics)))
        (assert (= (mapv :level @original) raw-values))
        (assert (= (mapv :dimmer-byte @original) (mapv :dimmer-byte (:frames raw-replay))))
        (assert (= [3 7 2] (mapv second (filter #(= :steps (first %)) (mapcat :ordered-writes (:frames raw-replay))))))
        (assert (= [0.8 0.68 0.42]
                   (mapv (fn [[_ value]] (/ (Math/round (* 100.0 value)) 100.0))
                         (-> raw-replay :frames peek :ordered-writes))))
        (spit (io/file out "raw-recording.transit.json") (wire/encode raw))
        (spit (io/file out "compact-curve.transit.json") (wire/encode compact))
        (spit (io/file out "replay.json")
              (json/write-str {:metrics metrics :midi @packets :original @original
                               :raw-replay raw-replay :compact-replay compact-replay
                               :raw-rows (:rows track) :expanded-rows (:rows expanded)
                               :knots (get-in compact [:track :knots])}))
        (prn metrics))
      (finally (show/stop! rt)))))
(shutdown-agents)
(System/exit 0)
