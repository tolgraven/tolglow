(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[ring.adapter.jetty :as jetty]
         '[tolglow.integrations.reference-position :as position]
         '[tolglow.integrations.track-profile :as profile]
         '[tolglow.integrations.track-profile-test :as fixture]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.timeline :as timeline]
         '[tolglow.timeline-test :as studio-test])

(defn check! [label truth details]
  (if truth
    (prn {:pass label :details details})
    (throw (ex-info (name label) {:details details}))))

(defn scan! [input cache]
  (#'fixture/write-wave! (.toPath (io/file input)) (+ (* 24 4000) 37))
  (let [start (System/nanoTime)
        track (profile/analyze-file input {:beat-grid {:bpm 120}})
        elapsed (/ (- (System/nanoTime) start) 1e6)
        sections (mapv (juxt :start-position-ms :end-position-ms :family-id) (:sections track))]
    (check! :offline-scan (< elapsed (:duration-ms track))
            {:decoded-ms (:duration-ms track) :scan-ms elapsed :reference (:reference track)})
    (check! :sections (= [[0.0 4000.0 0] [4000.0 8000.0 1] [8000.0 12004.625 0]] sections) sections)
    (check! :evidence (= [[:bass-pattern] [:bass-pattern]]
                         (mapv #(get-in % [:evidence :drivers]) (:events track)))
            (mapv #(select-keys % [:position-ms :confirmation-position-ms :confidence]) (:events track)))
    (spit cache (pr-str track))
    (check! :portable-profile (= track (edn/read-string (slurp cache))) (.length (io/file cache)))))

(defn close? [a b]
  (< (Math/abs (- (double a) (double b))) 1e-9))

(defn run-show! [track limit]
  (let [base-ms 27000.0
        clock (atom base-ms)
        provenance {:source-id :manual-deck :session-id "test-deck" :clock-id :physical}
        runtime (show/create-runtime {:workspace-options nil :workers 1 :physical-now-ms #(deref clock)
                                      :section-patterns {:enabled? true :on :bar :show-seed 514
                                                         :patterns [:sweep :pulse :warm]}
                                      :section-reference {:profile track :provenance provenance}})
        events (atom [])
        last-evidence (atom (position/new-state provenance))
        {:keys [publish!]} (show/section-reference-callbacks runtime)
        rate 1.25
        point (fn [state t seek?]
                (let [now (reset! clock (+ base-ms t))
                      observation {:type (if seek? :loop :match) :provenance provenance
                                   :occurrence (:occurrence state) :observed-at-ms now}
                      match (cond-> {:reference (:reference track) :position-ms (+ 4000.0 (* rate (- t 4000.0)))
                                     :rate rate :score 0.95}
                              limit (assoc :until-position-ms limit))]
                  (let [next (position/advance state now (cond-> observation (not seek?) (assoc :match match)))]
                    (assert (publish! next))
                    (reset! last-evidence next))))
        tick! (fn [t] (reset! clock (+ base-ms t)) (show/tick! runtime t))
        query [timeline/query-id {:bars 4}]
        sampled (fn [view] (get-in view [:subscriptions query :value]))
        server (jetty/run-jetty (studio/handler runtime) {:host "127.0.0.1" :port 0 :join? false})]
    (try
      (show/attach-observer! runtime :receipt
        (fn [] {:events! (fn [_ emitted _ _]
                           (swap! events into (filter #(= :music/section-pattern (:type %)) emitted)))
                :frame! (fn [_]) :tracing? (constantly false) :close! (fn [])}))
      (let [registered (mapv (fn [pattern]
                               (show/register-event-subscriber! runtime
                                 {:id pattern :match {:type :music/section-pattern :pattern pattern}
                                  :actions [{:op :effect/launch :select {:ids [:ember] :pick :first}}]}))
                             [:sweep :pulse :warm])]
        (tick! 0)
        (assert (every? #(= :accepted (:status (deref % 1000 nil))) registered)))
      (let [client (#'studio-test/connect server "direct-file&view=queries")]
        (try
          (let [base (#'studio-test/await-view client nil :baseline (constantly true))]
            (#'studio-test/send-control client {:op :queries :queries [query]})
            (let [locked (reduce #(point %1 %2 false) (position/new-state provenance) [3750 3800 3850])
                  _ (tick! 3850)
                  preview (#'studio-test/await-view client base :reference-available
                             #(true? (get-in (sampled %) [:audio :reference :available?])))
                  view (sampled preview)
                  lane (filterv #(= :reference (:source %)) (get-in view [:sections :items]))
                  waveform (get-in view [:audio :reference :placement :to-beat])
                  geometry (mapv (juxt :label :start-beat :end-beat) lane)]
              (check! :studio-repl-parity (= view (show/timeline runtime {:bars 4}))
                      {:sections geometry :waveform-end-beat waveform :rate (get-in view [:sections :match :rate])})
              (if limit
                (do
                  (check! :loop-caps-both-lanes
                          (if (= limit 4000.0)
                            (and (empty? lane) (close? waveform 8.0))
                            (and (= ["B"] (mapv :label lane)) (close? waveform (:end-beat (last lane)))))
                          {:limit-ms limit :sections geometry :waveform-end-beat waveform})
                  (point locked 3900 true)
                  (tick! 3900)
                  (let [lost (#'studio-test/await-view client preview :loop-revokes
                               #(= :loop (get-in (sampled %) [:audio :reference :reason])))]
                    (check! :loop-revokes
                            (and (= (sampled lost) (show/timeline runtime {:bars 4}))
                                 (empty? (get-in (sampled lost) [:sections :items])))
                            (get-in (sampled lost) [:sections :match]))))
                (check! :natural-boundaries
                        (and (= ["B" "A"] (mapv first geometry))
                             (every? true? (map close? [8.0 14.4 14.4 20.8074]
                                                   (mapcat rest geometry))))
                        geometry))))
          (finally (.abort ^java.net.http.WebSocket (:socket client)))))
      (tick! 4000)
      (tick! 4100)
      (when-not limit
        (doseq [time-ms [7000 7050 7100]] (point @last-evidence time-ms false))
        (tick! 7100)
        (tick! 7200)
        (point @last-evidence 7500 false)
        (tick! 7500)
        (point @last-evidence 7980 false)
        (tick! 8001)
        (tick! 8100))
      (let [rows (mapv #(select-keys (:data %) [:pattern :reference :decision-seed :delivery-id :mode :show-beat :time-ms]) @events)
            effects (mapv :effect-id (:instances (show/snapshot runtime)))]
        (check! :subscriber-outcome
                (if limit (and (empty? rows) (empty? effects))
                    (and (= [[:reference 4000] [:reference 8001]]
                            (mapv (juxt :mode :time-ms) rows))
                         (every? true? (map close? [8.0 16.002] (map :show-beat rows)))
                         (= #{:ember} (set effects))))
                {:limit-ms limit :decisions rows :effects effects})
        rows)
      (finally (show/stop! runtime) (.stop server)))))

(let [[mode input cache] *command-line-args*]
  (case mode
    "scan" (scan! input cache)
    "replay" (let [track (edn/read-string (slurp cache))]
               (check! :original-audio-absent (not (.exists (io/file input))) input)
               (check! :deterministic-replay (= (run-show! track nil) (run-show! track nil)) nil)
               (run-show! track 4500.0)
               (run-show! track 4000.0)))
  (shutdown-agents))
