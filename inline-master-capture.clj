(defn- frame-digest [packets]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (doseq [^bytes packet packets] (.update digest packet))
    (format "%064x" (BigInteger. 1 (.digest digest)))))

(defn capture
  "Grid bursts of 64 launches on the mixed rig with manual ticks, compiling
  on the owner so every frame is deterministic. Returns the SHA-256 of each
  frame's captured Art-Net packets and how admission used prepared work, for
  one :prepare-launches mode (#918). With `selector?` each launch names its
  head through a fixture-ID selector."
  [rounds mode selector?]
  (let [{:keys [model fan-heads]} (mixed-rig)
        sink (bench/capture-sink)
        rt (show/create-runtime {:model (-> model
                                            (bench/command [:fan :definition] {:op :registry/publish :kind :effects
                                                                               :definition (fan-effect fan-heads 1 1.0)})
                                            (bench/command [:burst :definition] {:op :registry/publish :kind :effects
                                                                                 :definition (burst-effect fan-heads 1)})
                                            (bench/command [:burst :cue] {:op :cue/put :cue {:id :burst :effect-id :burst}}))
                                 :workers 2 :sink sink
                                 :workspace-options nil :effect-log! (fn [_]) :worker-timeout-ms 60000})
        clock (volatile! 0)
        digests (volatile! [])
        tick! (fn [] (show/tick! rt (vswap! clock + 25)) (vswap! digests conj (frame-digest @(:latest sink))))]
    (try
      (doseq [i (range probes)] (launch! rt clock (probe-id i) {:level level-binding}))
      (doseq [fixture fan-heads]
        (let [ack (request! rt clock :command {:op :effect/launch :effect-id :fan
                                                :launch {:reload-policy :preserve-state :targets [(:id fixture)]}})]
          (request! rt clock :modulation-bind {:instance-id (:instance-id ack) :param :level :binding level-binding})))
      (dotimes [_ 20] (tick!))
      (dotimes [round rounds]
        (let [version (inc (get-in @(:state rt) [:model :registry :effects :burst :version]))]
          (show/submit! rt :definition {:kind :effects :definition (burst-effect fan-heads version)})
          (doseq [[i fixture] (map-indexed vector fan-heads)]
            (show/submit! rt :command {:op :cue/launch :cue-id :burst :grid {:beats 1}
                                       :command-id (str "burst-" version "-" i) :source {:adapter :repl :session-id "bench"}
                                       :launch (assoc {:mode :one-shot :duration {:beats 1/2}}
                                                      (if selector? :selector :targets)
                                                      (if selector? {:fixture-ids [(:id fixture)]} [(:id fixture)]))}))
          (dotimes [_ 40] (tick!))))
      (when-let [error (get-in @(:state rt) [:status :error])] (throw (ex-info "Show error during the capture" {:error error})))
      {:mode mode :frames (count @digests) :digests @digests
       :prepared-launches nil}
      (finally (show/stop! rt)))))

