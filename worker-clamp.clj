(require '[clojure.pprint :as pprint]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.audio.capture :as capture]
         '[tolglow.audio.fixtures :as fixtures])

(let [rate 48000.0
      block-frames 480
      block-ms 10.0
      origin 1000.0
      target-block 6038
      block-count 6500
      block-bytes (* 2 block-frames)
      samples (fixtures/pcm16-bytes (fixtures/passage :dry-sine {:bpm 120.0 :bars 1}))
      now (volatile! origin)
      clock (fn [] {:time-ms @now :beat (/ (- @now origin) 500.0) :bpm 120.0 :playing? true
                    :meter {:beats-per-bar 4} :source :manual})
      rows (volatile! [])
      windows (atom [])
      specs (lfo/extractor-specs (lfo/configure {:transport (clock)}
                                                {:lfo-id :sine :config {:extract :cycle :band :full}}))
      manager (capture/create-manager
               {:now-ms #(deref now)
                :open-source! (fn [_]
                                (let [reads (volatile! 0)]
                                  {:started-at-ms origin :sample-clock :device
                                   :read! (fn [^bytes bytes offset length]
                                            (let [before @reads]
                                              (if (>= before block-count)
                                                -1
                                                (let [block (vswap! reads inc)
                                                      latency (if (= block target-block) 0.05 4.0)]
                                                  (assert (= block-bytes length))
                                                  (System/arraycopy samples (int (mod (* before block-bytes) (alength samples)))
                                                                    bytes offset length)
                                                  (vreset! now (+ origin (* block block-ms) latency))
                                                  {:bytes length :buffered-frames 0}))))
                                   :close! (fn [])}))})
      observe (fn [_]
                (let [{:keys [sample-counter waveform metrics timing-valid?]} (capture/status manager)
                      block (quot sample-counter block-frames)]
                  (when (<= (dec target-block) block (inc target-block))
                    (vswap! rows conj {:block block :generation (:generation waveform)
                                       :declared-valid? timing-valid? :arrived-ms @now :end-ms (:end-time-ms waveform)
                                       :drift (select-keys (:clock-drift metrics) [:state :correction-ms :clamps])}))))]
  (try
    (let [[output mode] *command-line-args*
          started (capture/start! manager {:default? true :sample-rate rate :channels 1 :block-frames block-frames}
                                  {:events! (constantly true) :clock! clock :features! observe
                                   :shape-specs! (constantly specs) :shapes! #(swap! windows conj (:sine %))})
          outcome (deref (:result started) 120000 {:status :timeout})
          window (fn [index] (some #(when (= index (get-in % [:window :index]))
                                    (select-keys % [:status :window :confidence])) @windows))
          report {:expected-drop {:block target-block :nominal-ms (* block-ms target-block)
                                  :ordinary-delay-ms 4.0 :one-block-delay-ms 0.05}
                  :result (select-keys outcome [:status :error]) :blocks @rows
                  :shape-window-containing-clamp (window 30) :next-whole-window (window 31)}]
      (spit output (with-out-str (pprint/pprint report)))
      (if (= mode "corrected")
        (do (assert (= :completed (:status outcome)) report)
            (assert (= [1 2 2] (mapv :generation @rows)) report)
            (assert (= [true false true] (mapv :declared-valid? @rows)) report)
            (assert (nil? (window 30)) report)
            (assert (= :ok (:status (window 31))) report))
        (do (assert (= :error (:status outcome)) report)
            (assert (= "Audio blocks must not overlap or regress" (get-in outcome [:error :message])) report))))
    (finally (capture/close! manager) (shutdown-agents))))
