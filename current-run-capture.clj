(require '[tolglow.integrations.live-runs :as live-runs]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.routing :as routing]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks.recorder :as tracks])

(let [pitch "audio/bass-pitch-hz"
      patch {:version 1 :id :pitch :revision 1
             :sources {pitch {:kind :audio :range [20 180] :timeout {:beats 16}}}
             :destinations {:wash {:cue-id :chorus-wash :param :level :range [0.0 1.0] :base 0.0 :combine :max}}
             :routes [{:id :pitch-to-wash :source pitch :destination :wash}]}
      model (-> (passage/model 120.0) (routing/save patch 0.0) (routing/set-enabled true 0.0))
      captured (atom nil)
      rt (show/create-runtime {:model model :sink {:send! (fn [universes _] (reset! captured (update-vals universes vec)))}
                               :workers 1 :workspace-options nil})
      submit! (fn [command t]
                (let [ack (show/submit! rt :command command)]
                  (show/tick! rt t)
                  (deref ack 3000 {:status :missing})))
      input! (:features! (show/audio-callbacks rt))]
  (try
    (show/tick! rt 0.0)
    (let [launch (submit! {:op :cue/launch :command-id "run-pitch" :cue-id :chorus-wash} 125.0)
          instance (:instance-id launch)
          phases (mapv (fn [[t hz confidence]]
                         (input! {:time-ms t :bass-pitch-hz hz :bass-pitch-confidence confidence})
                         (show/tick! rt (+ t 125.0))
                         {:resolved-at-ms (+ t 125.0)
                          :level (get-in @(:state rt) [:model :instances instance :params :level])
                          :dmx-digest (hash (into (sorted-map) @captured))})
                       [[125.0 60.0 0.76] [250.0 nil 0.21] [375.0 72.0 0.82]])
          end (submit! {:op :instance/end :instance-id instance :force? true} 625.0)
          take (first (live-runs/takes (show/live-runs-record rt)))]
      (prn {:launch (:status launch) :end (:status end)
            :take (select-keys take [:take-id :command-id :instance-id :start-beat :end-beat :phase :moves])
            :captured-output phases :signal-track-recordings (tracks/recordings rt)}))
    (finally (show/stop! rt))))
