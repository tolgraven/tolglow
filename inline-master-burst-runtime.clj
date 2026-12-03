(defn- burst-runtime
  "A mixed-rig show in background mode with the probes, per-head fan
  launches and burst cue of `profile`, ready for grid bursts."
  [prepare?]
  (let [{:keys [model fan-heads]} (mixed-rig)
        rt (show/create-runtime {:model (-> model
                                            (bench/command [:fan :definition] {:op :registry/publish :kind :effects
                                                                               :definition (fan-effect fan-heads 1 1.0)})
                                            (bench/command [:burst :definition] {:op :registry/publish :kind :effects
                                                                                 :definition (burst-effect fan-heads 1)})
                                            (bench/command [:burst :cue] {:op :cue/put :cue {:id :burst :effect-id :burst}}))
                                 :workers 2 :sink (bench/capture-sink) :background-compile true :background-observers true
                                 :workspace-options nil :effect-log! (fn [_]) :worker-timeout-ms 60000})
        clock (volatile! 0)]
    (doseq [i (range probes)] (launch! rt clock (probe-id i) {:level level-binding}))
    (doseq [fixture fan-heads]
      (let [ack (request! rt clock :command {:op :effect/launch :effect-id :fan
                                              :launch {:reload-policy :preserve-state :targets [(:id fixture)]}})]
        (request! rt clock :modulation-bind {:instance-id (:instance-id ack) :param :level :binding level-binding})))
    {:rt rt :clock clock :heads fan-heads}))

