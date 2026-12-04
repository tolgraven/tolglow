(require '[afterglow.control.codecs.push-2 :as codec]
         '[afterglow.control.devices.session :as session]
         '[tolglow.effects.selection-test]
         '[tolglow.show :as show])

(defn replay [options]
  (let [runtime (show/create-runtime {:model (#'tolglow.effects.selection-test/three-effects)
                                      :workers 1 :workspace-options nil})
        receiver (atom nil)
        outgoing (atom [])
        submissions (atom [])
        clock (atom 0)
        transport {:open! (fn [receive!] (reset! receiver receive!) :midi)
                   :send! (fn [_ packets] (swap! outgoing into packets))
                   :close! (fn [_])}
        display {:device :push-2 :input :view :open! (constantly :display)
                 :render! (fn [_ _]) :close! (fn [_])}
        connect-options (merge {:session-id "push-2-allowlist-owner" :schedule! nil
                                :display display :transport transport}
                               options)
        show-submit! show/submit!
        send! (fn send-and-tick
                ([owner payload] (send-and-tick owner :command payload nil))
                ([owner type payload] (send-and-tick owner type payload nil))
                ([owner type payload authority]
                 (let [reply (show-submit! owner type payload authority)]
                   (show/tick! owner (swap! clock inc))
                   (when (= :push-2 (get-in payload [:source :adapter]))
                     (swap! submissions conj {:command payload :receipt (deref reply 1000 :timeout)}))
                   reply)))
        observe (fn []
                  (let [selection (:effect-selection (show/snapshot runtime))
                        target (some #(when (= "0:3" (:id %)) %) (:instances selection))]
                    {:selection (select-keys target [:soloed? :muted?])
                     :included (:included-instance-ids selection)
                     :zoom (:request (show/timeline runtime))}))]
    (try
      (show/tick! runtime 0)
      (with-redefs [show/submit! send! show/now-ms (fn [& _] @clock)]
        (let [device (show/connect-device! runtime :push-2 connect-options)
              before-ready (get-in (session/snapshot device) [:local :ready?])]
          (assert (false? before-ready))
          (@receiver [0xb0 60 127])
          (assert (empty? @submissions))
          (doseq [index (range 128)]
            (@receiver (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
          (let [requests (mapv #(codec/palette-request 0 %) (range 128))
                observed-requests (filterv (set requests) @outgoing)
                ready? (get-in (session/snapshot device) [:local :ready?])]
            (assert (= requests observed-requests))
            (assert (true? ready?))
            (assert (empty? @submissions))
            (let [initial (observe)
                  events (mapv (fn [packet]
                                 (let [offset (count @submissions)]
                                   (@receiver packet)
                                   {:midi packet :show-commands (subvec @submissions offset)
                                    :committed (observe)}))
                               [[0xb0 60 127] [0xb0 60 0] [0xb0 61 127] [0xb0 61 0] [0xb0 14 1]])]
              (assert (empty? (:errors (session/snapshot device))))
              {:palette {:before-ready before-ready :requests (count observed-requests) :ready ready?}
               :initial initial :events events}))))
      (finally (show/stop! runtime)))))

(try
  (let [[revision generation] *command-line-args*
        defaults [[:mute] [] [:solo] [] [:timeline/zoom]]
        cases [[:omitted {} defaults {:muted? true :soloed? true} {:bars 4}]
               [:empty {:effect-selection-buttons #{}}
                (if (= generation "baseline") defaults [[] [] [] [] [:timeline/zoom]])
                (if (= generation "baseline") {:muted? true :soloed? true} {:muted? false :soloed? false}) {:bars 4}]
               [:partial {:effect-selection-buttons #{61}}
                (if (= generation "baseline") defaults [[] [] [:solo] [] [:timeline/zoom]])
                {:muted? (= generation "baseline") :soloed? true} {:bars 4}]
               [:collision {:effect-selection-buttons #{60 61} :timeline-zoom-encoder 60}
                [[:timeline/zoom] [] [:solo] [] []] {:muted? false :soloed? true} {:bars 16}]]]
    (doseq [[scenario options expected selection zoom] cases]
      (let [replay (replay options)
            events (:events replay)
            commands (mapv (fn [{:keys [show-commands]}]
                             (mapv (comp #(or (:control %) (:op %)) :command) show-commands))
                           events)]
        (prn (merge {:revision revision :scenario scenario :options options} replay))
        (assert (= expected commands) [scenario :commands expected commands])
        (assert (every? #(= :accepted (get-in % [:receipt :status])) (mapcat :show-commands events)) [scenario :receipts])
        (assert (= selection (get-in (peek events) [:committed :selection])) [scenario :selection])
        (assert (= zoom (get-in (peek events) [:committed :zoom])) [scenario :zoom])
        (when (= :collision scenario)
          (assert (= -1 (get-in (first events) [:show-commands 0 :command :steps])))))))
  (finally (shutdown-agents)))
