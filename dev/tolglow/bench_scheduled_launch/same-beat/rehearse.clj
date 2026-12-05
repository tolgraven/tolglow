(require '[afterglow.output.artnet :as artnet]
         '[clojure.pprint :as pprint]
         '[tolglow.bench-scheduled-launch :as fixture]
         '[tolglow.bench-show :as bench]
         '[tolglow.show :as show])

(import '[java.security MessageDigest]
        '[java.util HexFormat])

(def due-beat 4)

(def due-ms (#'fixture/ms-at due-beat))

(def operator-cue "bench-operator-pixel")

(def operator-source {:adapter :repl :session-id "operator"})

(def operator-event
  {:id "operator-pixel"
   :op :cue/launch
   :cue-id operator-cue
   :at {:beat due-beat}
   :launch {:mode :one-shot :duration {:beats 0.5}}})

(defn check! [predicate label details]
  (when-not predicate (throw (ex-info label details))))

(defn with-operator-cue [model]
  (-> model
      (bench/command :operator-effect
                     {:op :registry/publish :kind :effects
                      :definition {:id operator-cue :version 1 :targets ["pixel-0"]
                                   :outputs {:color [0.9 0.1 0.4] :white 0.6}}})
      (bench/command :operator-cue
                     {:op :cue/put
                      :cue {:id operator-cue :effect-id operator-cue :priority 50}})))

(defn sample [host targets]
  (let [{:keys [runtime capture]} host
        {:keys [model status]} @(:state runtime)
        {:keys [frame-number universes]} @capture
        digest (MessageDigest/getInstance "SHA-256")
        ordered (sort-by key universes)
        schedule (show/schedule runtime)
        operator-instances (filter #(= operator-cue (:cue-id %)) (vals (:instances model)))]
    (doseq [[universe buffer] ordered]
      (.update digest ^bytes (artnet/artdmx-packet universe 1 buffer)))
    (check! (and (= frame-number (:frame-number model))
                 (seq ordered) (not-any? status [:error :output-error]))
            "The owner did not commit and capture this frame" {:status status :frame-number frame-number})
    {:frame-number frame-number
     :logical-beat (get-in model [:transport :beat])
     :logical-ms (:time-ms model)
     :artdmx-packet-count (count ordered)
     :artdmx-sha256 (.formatHex (HexFormat/of) (.digest digest))
     :agent-instances (#'fixture/instance-targets (:instances model))
     :dimmer-bytes (mapv #(#'fixture/dimmer-byte @capture %) targets)
     :operator-instance (mapv (fn [{:keys [targets definition system]}]
                                {:targets (vec (or targets (:targets definition)))
                                 :rendered? (some? (:last-frame-number system))})
                              operator-instances)
     :pixel-0-rgbw (mapv #(bit-and 255 (aget ^bytes (get universes 1) %)) (range 4))
     :upcoming (mapv #(select-keys % [:event-id :due-beat]) (:upcoming schedule))
     :recent (mapv #(select-keys % [:event-id :status :due-beat :at-beat :time-ms :source :reason :code])
                   (:recent schedule))}))

(defn arm! [{:keys [runtime] :as host} targets post-agents?]
  (show/tick! runtime 0.0)
  (let [events (#'fixture/events-for targets due-beat)
        post-ms 1000.0
        agent-post (if post-agents?
                     (#'fixture/tool-at! runtime post-ms events "same-line-agent-packet")
                     (show/tick! runtime post-ms))
        operator-post (show/post-events! runtime [operator-event]
                                         {:source operator-source :command-id "same-line-operator-packet"})
        _ (show/tick! runtime 1025.0)
        operator-post (deref operator-post 1000 :timeout)
        forecast (when-let [read-forecast (ns-resolve 'tolglow.show 'launch-forecast)]
                   (read-forecast runtime))
        samples (mapv (fn [ms]
                        (show/tick! runtime ms)
                        (sample host targets))
                      [(- due-ms 25.0) due-ms (+ due-ms 25.0)])
        oversize (when post-agents?
                   (#'fixture/tool-at! runtime (+ due-ms 50.0)
                     (conj (#'fixture/events-for targets (+ due-beat 1))
                           {:id "too-many" :op "cue/launch" :cue-id (:cue-id (first targets))
                            :at {:beat (+ due-beat 1)}})
                     "same-line-oversize-packet"))]
    (check! (= [:accepted ["operator-pixel"] [4.0]]
               ((juxt :status :event-ids :due-beats) operator-post))
            "Operator post refused" {:operator-post operator-post})
    (when post-agents?
      (check! (= [:accepted (mapv :id events) (vec (repeat 64 4.0))]
                 ((juxt :status :event-ids :due-beats) agent-post))
              "Agent post refused" {:agent-post agent-post})
      (check! (= [:rejected :invalid-schedule "Post between 1 and 64 events"]
                 ((juxt :status :code :message) oversize))
              "Unexpected 65-event receipt" {:oversize oversize})
      (check! (empty? (:upcoming (show/schedule runtime)))
              "Oversize post modified the queue" {})
      (when forecast
        (check! (= [{:due-beat 4.0 :launch-count 64 :unestimated-event-count 0 :estimated-cost nil}]
                   (:beats forecast))
                "Launch forecast did not count the exact agent batch" {:forecast forecast})))
    (when (and forecast (not post-agents?))
      (check! (empty? (:beats forecast)) "Operator consumed forecast budget" {:forecast forecast}))
    {:agent-post (when post-agents? (select-keys agent-post [:status :event-ids :due-beats]))
     :operator-post (select-keys operator-post [:status :event-ids :due-beats])
     :oversize-post (select-keys oversize [:status :code :message])
     :forecast-before-due forecast
     :samples samples}))

(defn run! []
  (let [{:keys [model cues]} (#'fixture/register-cues (bench/corpus 2048 64))
        model (with-operator-cue model)
        operator-only (#'fixture/host model)
        same-line (#'fixture/host model)]
    (try
      (let [control (arm! operator-only cues false)
            test-arm (arm! same-line cues true)
            [before due after] (:samples test-arm)
            [control-before control-due control-after] (:samples control)
            joined (mapv vector (:dimmer-bytes control-due) (:dimmer-bytes due))
            expected (into {} (map (fn [{:keys [id cue-id]}] [cue-id {:targets [id] :rendered? true}])) cues)
            recent-agents (filter #(= :agent (get-in % [:source :adapter])) (:recent due))
            recent-human (filter #(= :repl (get-in % [:source :adapter])) (:recent due))
            missing-agent-ids (filterv (complement (set (map :event-id recent-agents)))
                                       (get-in test-arm [:agent-post :event-ids]))]
        (check! (and (= 65 (count (:upcoming before)))
                     (empty? (:upcoming due))
                     (= (:logical-beat due) 4.0)
                     (empty? (:agent-instances before))
                     (empty? (:operator-instance before))
                     (= (:artdmx-sha256 before) (:artdmx-sha256 control-before)))
                "Launches must first appear on the due frame" {:before before :due due})
        (check! (and (= expected (:agent-instances due) (:agent-instances after))
                     (= [{:targets ["pixel-0"] :rendered? true}]
                        (:operator-instance control-due) (:operator-instance due) (:operator-instance after))
                     (every? (fn [[prior current]] (> current prior)) joined)
                     (= (:pixel-0-rgbw control-due) (:pixel-0-rgbw due))
                     (= (:pixel-0-rgbw control-after) (:pixel-0-rgbw after)))
                "Exact agent targets and the independent operator pixel must render on the due frame"
                {:due due :control-due control-due})
        (check! (and (= 64 (count (:recent due)))
                     (= 63 (count recent-agents))
                     (= 1 (count recent-human))
                     (= [(first (get-in test-arm [:agent-post :event-ids]))] missing-agent-ids)
                     (every? #(and (= :fired (:status %)) (= 4.0 (:due-beat %) (:at-beat %))) (:recent due)))
                "The recent projection must keep the last 64 due outcomes" {:recent (:recent due)})
        {:revisions {:tolglow (System/getProperty "tolglow.rehearsal.product")
                     :afterglow (System/getProperty "tolglow.rehearsal.afterglow")
                     :fixture (System/getProperty "tolglow.rehearsal.fixture")}
         :java (System/getProperty "java.runtime.version")
         :rig {:pixels 2048 :moving-heads 64 :base-effects 4 :bpm 120.0}
         :method {:clock :manual-owner-ticks :output :in-memory-artdmx :measured-time? false
                  :capture-sha256 :concat-of-artdmx-packets-in-universe-order
                  :capture-offsets-ms [-25 0 25]}
         :summary {:accepted-agent-events (count (get-in test-arm [:agent-post :event-ids]))
                   :accepted-operator-events (count (get-in test-arm [:operator-post :event-ids]))
                   :due-beat (:logical-beat due)
                   :agent-instances-with-exact-target-and-output (count (:agent-instances due))
                   :agent-targets-brighter-than-operator-only (count (filter (fn [[base actual]] (> actual base)) joined))
                   :before-due-capture-matches-operator-only (= (:artdmx-sha256 before) (:artdmx-sha256 control-before))
                   :operator-rgbw-due (:pixel-0-rgbw due)
                   :operator-rgbw-matches-control (= (:pixel-0-rgbw due) (:pixel-0-rgbw control-due))
                   :retained-recent-agent-fired (count recent-agents)
                   :retained-recent-operator-fired (count recent-human)
                   :evicted-from-recent missing-agent-ids
                   :remaining-upcoming (count (:upcoming due))}
         :agent-and-operator test-arm
         :operator-only control})
      (finally
        (show/stop! (:runtime operator-only))
        (show/stop! (:runtime same-line))))))

(let [record (run!)]
  (spit (first *command-line-args*) (with-out-str (pprint/pprint record)))
  (pprint/pprint (:summary record)))
