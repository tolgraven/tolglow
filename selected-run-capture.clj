(require '[tolglow.integrations.live-runs :as live-runs]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.routing :as routing]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as signal-tracks]
         '[tolglow.signal-tracks.recorder :as tracks])

(let [start-time 5000.0
      start-beat 2.0
      pitch "audio/bass-pitch-hz"
      patch {:version 1 :id :pitch :revision 1
             :sources {pitch {:kind :audio :range [20 180] :timeout {:beats 16}}}
             :destinations {:wash {:cue-id :chorus-wash :param :level :range [0.0 1.0] :base 0.0 :combine :max}}
             :routes [{:id :pitch-to-wash :source pitch :destination :wash}]}
      model (-> (passage/model 120.0) (routing/save patch 0.0) (routing/set-enabled true 0.0)
                (assoc :time-ms start-time) (update :transport assoc :beat start-beat :time-ms start-time))
      p (assoc (passage/concert 670 :b {:sections [(assoc (first passage/concert-sections) :bars 1)] :agent-lag-beats 8})
               :routes {} :onsets [] :levels []
               :gestures [{:beat start-beat :label "Launch" :command {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent}}}
                          {:beat (+ start-beat 1.0) :label "End" :command {:op :instance/end :force? true} :select {:cue-id :chorus-wash}}])
      capture (atom nil)
      output-digests (atom {})
      runtime (show/create-runtime {:model model :sink {:send! (fn [universes _] (reset! capture (update-vals universes vec)))}
                                    :live-runs {:record-id "selected"} :workers 1 :workspace-options nil})
      restored (show/create-runtime {:workers 1 :workspace-options nil})
      tick! (fn [t]
              (show/tick! runtime (+ start-time t))
              (swap! output-digests assoc t (hash (into (sorted-map) @capture))))
      submit! (fn [command t]
                (let [ack (show/submit! runtime :command (assoc command :source passage/push))]
                  (tick! t)
                  (deref ack 3000 {:status :missing})))
      input! (:features! (show/audio-callbacks runtime))]
  (try
    (let [writer (tracks/attach-run! runtime {:id "selected.pitched" :launch-command-id "washed"})
          _ (tick! 0.0)
          launch (submit! (assoc (get-in p [:gestures 0 :command]) :command-id "washed") 125.0)
          instance (:instance-id launch)
          phases (mapv (fn [[t hz confidence]]
                         (input! {:time-ms (+ start-time t) :bass-pitch-hz hz :bass-pitch-confidence confidence})
                         (tick! (+ t 125.0))
                         {:resolved-at-ms (+ start-time t 125.0)
                          :level (get-in @(:state runtime) [:model :instances instance :params :level])
                          :dmx-digest (get @output-digests (+ t 125.0))})
                       [[125.0 60.0 0.76] [250.0 nil 0.21] [375.0 72.0 0.82]])
          end (submit! {:op :instance/end :instance-id instance :force? true} 625.0)
          take (first (live-runs/takes (show/live-runs-record runtime)))
          bundle (tracks/finish! writer)
          saved (tracks/store! runtime bundle)
          _ (tick! 750.0)
          saved-receipt (deref saved 3000 nil)
          restored-receipt (show/submit! restored :import {:source (show/export-show-source runtime)})
          _ (show/tick! restored 0.0)
          loaded (tracks/bundle restored "selected.pitched")
          replay (rehearsal/run-take p {:model model :signal-tracks loaded :max-frames 5})
          control (rehearsal/run-take p {:model model :max-frames 5})
          source-digests (mapv @output-digests [125.0 250.0 375.0 500.0 625.0])
          replay-digests (mapv :dmx-hash (:frames replay))
          control-digests (mapv :dmx-hash (:frames control))]
      (assert (= [:accepted :accepted :accepted :accepted]
                 (mapv :status [launch end saved-receipt (deref restored-receipt 3000 nil)])))
      (assert (= bundle loaded))
      (assert (= (:take-id take) (get-in loaded [:recording :attached-to :take-id])))
      (assert (= 5125.0 (get-in replay [:frames 0 :t])))
      (assert (= source-digests replay-digests))
      (assert (not= source-digests control-digests))
      (assert (zero? (get-in replay [:signal-replay :undelivered])))
      (prn {:baseline {:beat start-beat :time-ms start-time} :replay-first-frame-ms (get-in replay [:frames 0 :t])
            :take (select-keys take [:take-id :command-id :instance-id :start-beat :end-beat :phase :moves])
            :recording (select-keys (:recording loaded) [:attached-to :tracks :truncated?])
            :pitch (select-keys (signal-tracks/track loaded pitch) [:rows :closed-pitch-rows])
            :captured-output phases :source-digests source-digests :replay-digests replay-digests
            :without-signals-digests control-digests :restored? (= bundle loaded)}))
    (finally (show/stop! restored) (show/stop! runtime))))
