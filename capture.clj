(require '[afterglow.output.artnet :as artnet]
         '[afterglow.output.scheduler :as scheduler]
         '[afterglow.output.timeline :as timeline]
         '[afterglow.runtime.keyframes :as keyframes]
         '[tolglow.effects.cadence :as cadence]
         '[tolglow.perf.admission-cost :as admission]
         '[tolglow.perf.effect-samples :as samples]
         '[tolglow.perf.output-deadlines :as deadlines]
         '[tolglow.perf.weighted-live.producer-stages :as stages]
         '[tolglow.perf.weighted-live.scene :as weighted]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase])
(import '[java.util.concurrent ScheduledExecutorService TimeUnit])

(def ^:dynamic *slot-inputs* nil)

(defn- observe-sampling [begin! runtime state model]
  (let [session (begin! runtime state model)]
    (when *slot-inputs*
      (vreset! *slot-inputs* (get-in session [:inputs :keyframe-intervals])))
    session))

(defn- channel [[fixture attribute]]
  (when-let [address (get-in fixture [:channels attribute])]
    (let [offset (+ (dec (:address fixture)) (dec address))]
      [(+ (:universe fixture) (quot offset 512)) (mod offset 512)])))

(defn- bytes-at [universes channels header]
  (into {} (keep (fn [[label [universe index]]]
                   (when-let [^bytes data (get universes universe)]
                     (when (< (+ index header) (alength data))
                       [label (bit-and 255 (aget data (+ index header)))])))) channels))

(defn- memory-sink [clock wire channels]
  (let [sequence (volatile! 0)]
    {:description {:type :artdmx-capture :network false}
     :close! (fn [])
     :send! (fn [universes id]
              (let [number (vswap! sequence #(inc (mod % 255)))
                    packets (into {} (map (fn [[u bytes]] [u (artnet/artdmx-packet u number bytes)])) universes)]
                (swap! wire conj {:id id :at-ms (clock) :sequence number
                                  :coverage (into (sorted-map) (map (fn [[u ^bytes packet]] [u (- (alength packet) 18)])) packets)
                                  :bytes (bytes-at packets channels 18)})))}))

(defn- observe! [source field out]
  (add-watch source [::capture field]
             (fn [_ _ before after]
               (when-let [row (get after field)]
                 (when-not (identical? (get before field) row)
                   (swap! out conj row))))))

(defn- fixture-witness [model instance attributes]
  (when-let [attribute (attributes (:effect-id instance))]
    [(or (first (:targets instance))
         (first (get-in instance [:definition :targets]))
         (:id (first (get-in model [:rig :fixtures])))) attribute]))

(defn- sample-row [model attributes applied windows observed gov legacy [id instance]]
  (let [window (get windows id)
        [fixture attribute] (fixture-witness model instance attributes)
        same-endpoints? (and (some? (:origin window)) (identical? (:origin window) (:target window)))
        same-result? (and (some? (:target window)) (identical? (:target window) (:result window)))]
    [id (cond-> {:effect-id (:effect-id instance)
                 :cue-id (:cue-id instance)
                 :phase (:phase instance)
                 :instance-start-ms (:started-at-ms instance)
                 :instance-start-beat (:started-at-beat instance)
                 :worker (get observed id)
                 :policy (get gov id)
                 :applied (get applied id)
                 :legacy-report (get-in legacy [id :outcome])}
          window (assoc :retains-identical-origin-target-result? (and same-endpoints? same-result?)
                        :witness [fixture attribute]
                        :window (keyframes/inspect window fixture attribute)))]))

(defn- observe-render [render! sink rows channels attributes runtime slot]
  (if-not (identical? sink (:sink runtime))
    (render! runtime slot)
    (let [applied (volatile! nil)
          frame-before (get-in @(:state runtime) [:model :frame-number])
          result (binding [*slot-inputs* applied] (render! runtime slot))
          {:keys [model keyframes cadence status fault-events output] :as state} @(:state runtime)
          {:keys [samples versions]} (:observed-samples cadence)
          frame-number (:frame-number model)
          fresh? (= frame-number (get-in cadence [:observed-samples :frame-number]))
          effect-map (when fresh? (:effect-sampling (samples/capture {:ready-at-ms 0} state)))]
      (when (not= frame-before frame-number)
        (swap! rows assoc (:slot slot)
               {:frame frame-number :show-ms (:time-ms model) :beat (get-in model [:transport :beat])
                :status (select-keys status [:frame-ms :error :output-error])
                :cadence (select-keys (:state cadence) [:frame :frame-ms :late-rate :over-budget-frames :under-budget-frames])
                :faults (mapv #(select-keys % [:type :effect-id :instance-id :reason]) fault-events)
                :packed (bytes-at (:universes output) channels 0)
                :recent (mapv #(select-keys % [:event-id :status :due-beat :at-beat :reason])
                              (get-in model [:event-subscribers :recent]))
                :intents (mapv #(select-keys % [:type :effect-id :cue-id :reason :instance-id]) (:last-intents status))
                :effects (into {} (map (partial sample-row model attributes @applied keyframes
                                                (when fresh? samples) (get-in cadence [:state :effects]) effect-map))
                               (:instances model))
                :retired-samples (when fresh?
                                   (into {} (keep (fn [[id sample]]
                                                    (when-not (contains? (:instances model) id)
                                                      [id (assoc sample :effect-id (first (get versions id)))])))
                                         samples))}))
      result)))

(defn- drain! [owner]
  (let [^ScheduledExecutorService executor @(:scheduler owner)]
    (scheduler/close! owner)
    (when-not (.awaitTermination executor 20 TimeUnit/SECONDS)
      (throw (ex-info "Scheduled capture owner did not stop" {})))))

(defn- wait-last! [owner clock last-slot]
  (let [due (timeline/deadline @(:timeline owner) (+ 2 last-slot))]
    (loop []
      (when-let [remaining (when (< (clock) due) (- due (clock)))]
        (.sleep TimeUnit/NANOSECONDS (long (max 0 (* remaining 1e6))))
        (recur)))))

(defn- event [beat]
  {:id (str "qualification-shutter-" beat) :in {:beats beat}
   :op :cue/launch :cue-id :shutter
   :launch {:mode :one-shot :duration {:beats 1}}})

(defn- scenario [label pixels]
  (case label
    "showcase" {:model (showcase/model) :setup showcase/play!
                :attributes {:tube-sparkle :color :aim-lfo :aim :bloom-halo :color :beam-shafts :color
                             :ember-wash :color :colour-drift :color}}
    "weighted" (assoc (weighted/build pixels) :attributes {:wash-0 :color :wash-1 :color :spatial :color})
    "mixed" (let [{:keys [model fixtures]} (admission/workload pixels 128)]
              {:model model :setup (fn [runtime]
                                     (deref (show/post-events! runtime (mapv event [2 5 8 11]))
                                            10000 ::receipt-timeout))
               :channels (into {} (keep (fn [[label spec]]
                                           (when-let [location (channel spec)] [label location])))
                               {:pulse [(first fixtures) :red]
                                :shutter [(nth fixtures pixels) :shutter]})
               :attributes {:wash :color :steer :aim :pulse :dimmer :shutter :shutter}})))

(defn- capture! [label pixels slots adaptive?]
  (let [{:keys [model setup attributes channels]} (scenario label pixels)
        started (System/nanoTime)
        clock-ns #(- (System/nanoTime) started)
        clock #(/ (clock-ns) 1e6)
        wire (atom []) rows (atom {}) renders (atom []) outputs (atom []) missed-wakes (atom [])
        sink (memory-sink clock wire channels)
        options (cond-> {:model model :workers 2 :workspace-options nil :recovery false
                         :physical-now-ms clock :capture-effect-samples? true}
                  (not adaptive?) (assoc :adaptive-keyframes {:enabled? false}))
        start! scheduler/start!
        capture! (fn []
                   (with-redefs [scheduler/start!
                                 (fn [owner period renderer]
                                   (observe! (:timeline owner) :last renders)
                                   (observe! (:timeline owner) :last-missed-wake missed-wakes)
                                   (observe! (:status owner) :output-timing outputs)
                                   (start! owner period renderer))]
                     (let [runtime (show/start! options (constantly sink))
                           owner (:publisher runtime)]
                       (try
                         (let [setup-result (when setup (setup runtime))]
                           (wait-last! owner clock slots)
                           (drain! owner)
                           {:options {:adaptive-keyframes (:adaptive-keyframes runtime) :workers 2 :slots slots :frame-rate 40
                                      :scenario label :pixels pixels :fixtures (count (get-in model [:rig :fixtures]))}
                            :setup (if (= "showcase" label) (showcase/status setup-result)
                                       (select-keys setup-result [:status :event-ids :due-beats :reason :message :error :details :errors]))
                            :output-grid (select-keys @(:timeline owner) [:origin-ms :period-ms])
                            :renders (mapv (fn [render] (merge render (get @rows (:slot render)))) @renders)
                            :missed-wakes @missed-wakes :outputs (deadlines/match-sink-entries @outputs @wire)
                            :wire @wire :scheduler-status (dissoc (scheduler/status owner) :output-timing)})
                         (finally (show/stop! runtime))))))]
    (with-redefs [cadence/begin (partial observe-sampling cadence/begin)
                  show/render-slot! (partial observe-render show/render-slot! sink rows channels attributes)]
      (stages/observe {:sink sink :first-slot 1 :last-slot slots} clock-ns capture!))))

(try
  (doseq [[label pixels slots mode output] (partition 5 *command-line-args*)]
    (let [report (capture! label (parse-long pixels) (parse-long slots) (not= mode "off"))]
      (spit output (str (pr-str report) "\n"))
      (prn (select-keys report [:options :setup :output-grid]))
      (prn {:ready (count (filter :ready-at-ms (:renders report)))
            :sent (count (filter :sink-at-ms (:outputs report)))})
      (when (some #(seq (:faults %)) (:renders report))
        (throw (ex-info "Effect fault in capture" {:output output})))))
  (when-let [fixed (System/getenv "CLASSIFICATION_FIX")]
    (require 'clojure.test 'tolglow.perf.effect-samples-test 'tolglow.perf.weighted-live-test)
    (load-file fixed)
    (let [result ((resolve 'clojure.test/run-tests) 'tolglow.perf.effect-samples-test 'tolglow.perf.weighted-live-test)]
      (when (pos? (+ (:error result) (:fail result)))
        (throw (ex-info "Telemetry checks did not pass" result)))))
  (finally (shutdown-agents)))
