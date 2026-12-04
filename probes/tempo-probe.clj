(require '[afterglow.control.model :as control]
         '[afterglow.output.artnet :as artnet]
         '[tolglow.show :as show])

(def repl {:adapter :repl :session-id "beat-roundoff"})

(defn runtime-for [origin]
  (let [latest (atom nil)
        effect {:id :wash :version 1 :category :light
                :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                :outputs {:dimmer {:op :param :key :level}}}
        model (control/new-show
                {:show-id :beat-roundoff
                 :transport {:beat origin :bpm 120.0 :playing? true
                             :meter {:beats-per-bar 4 :bars-per-phrase 4}}
                 :registry {:effects {:wash effect} :cues {:wash {:id :wash :effect-id :wash :version 1}}}
                 :rig {:fixtures (mapv (fn [id n] {:id id :universe 1 :address n :channels {:dimmer 1}})
                                       [:grid5 :grid8 :scheduled :ramp] [1 2 3 4])}})
        sink {:send! (fn [universes _]
                       (let [packet (artnet/artdmx-packet 1 1 (get universes 1))]
                         (reset! latest (mapv #(bit-and 255 (aget ^bytes packet %)) [18 19 20 21]))))}]
    [(show/create-runtime {:model model :sink sink :workspace-options nil :serial-effects? true}) latest]))

(defn apply-at! [rt operation payload ms]
  (let [submission (show/submit! rt operation payload)]
    (show/tick! rt ms)
    (deref submission 1000 :missing)))

(defn require-status [receipt status]
  (when-not (= status (:status receipt))
    (throw (ex-info "Unexpected receipt" {:status status :receipt receipt})))
  receipt)

(defn cue [command-id target level]
  {:command-id command-id :op :cue/launch :cue-id :wash :source repl
   :launch {:mode :persistent :targets [target] :params {:level level}}})

(defn sample [rt dmx ms]
  (let [model (:model @(:state rt))
        schedule (show/schedule rt)]
    {:ms ms :beat (get-in model [:transport :beat])
     :cue-5 (select-keys (show/quantized-cue-status rt "grid5") [:due-beat :status :admitted-at])
     :cue-8 (select-keys (show/quantized-cue-status rt "grid8") [:due-beat :status :admitted-at])
     :upcoming (mapv :event-id (:upcoming schedule))
     :recent (mapv #(select-keys % [:event-id :status :due-beat :actual-beat :time-ms]) (:recent schedule))
     :ramps (mapv #(select-keys % [:event-id :start :end]) (:ramps schedule))
     :dmx @dmx}))

(defn verify [mode origin times tempo-changes marks]
  (let [[rt dmx] (runtime-for origin)
        ramp-id (:instance-id (require-status (apply-at! rt :command (cue "ramp-base" :ramp 0.0) 0) :accepted))
        scheduled-id (:instance-id (require-status (apply-at! rt :command (cue "set-base" :scheduled 0.0) 0) :accepted))
        grid-submissions [(show/submit! rt :cue-schedule {:grid {:beats 5} :command (cue "grid5" :grid5 1.0)})
                          (show/submit! rt :cue-schedule {:grid {:bars 2} :command (cue "grid8" :grid8 1.0)})]
        plan (show/submit! rt :command
                          {:command-id "plan" :op :schedule/post :source repl
                           :events [{:id "set-on-5" :op :param/set :instance-id scheduled-id :param :level :value 0.8
                                     :at {:beat 5}}
                                    {:id "ramp-on-8" :op :param/ramp :instance-id ramp-id :param :level
                                     :to 1.0 :over {:beats 1} :at {:beat 8}}]})]
    (try
      (println mode)
      (show/tick! rt 25)
      (doseq [s grid-submissions] (require-status (deref s 1000 :missing) :pending))
      (require-status (deref plan 1000 :missing) :accepted)
      (doseq [ms times]
        (if-let [bpm (get tempo-changes ms)]
          (require-status (apply-at! rt :command {:op :transport/set :transport {:bpm bpm} :source repl} ms) :accepted)
          (show/tick! rt ms))
        (when (contains? marks ms) (prn (sample rt dmx ms))))
      (finally (show/stop! rt)))))

(verify :piecewise 0.0 (range 50 6451 25) {1000 80, 5875 60}
        #{1000 3225 3250 3275 5475 5500 5525 5875 6350 6375 6400 6425})
(let [before (Math/nextDown 2500.0)]
  (verify :adjacent-time 0.0 (concat (range 100 2500 100) [before 2500.0]) nil #{2400 before 2500.0}))
(shutdown-agents)
