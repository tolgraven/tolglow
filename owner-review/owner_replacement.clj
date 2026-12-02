(require '[tolglow.show :as show]
         '[tolglow.knob-typed-destinations-test :as fixture])

(defn send! [runtime t command]
  (let [reply (show/submit! runtime :command command {:operator-id "studio-review"})]
    (show/tick! runtime t)
    (let [ack (deref reply 3000 nil)]
      (assert (= :accepted (:status ack)) (pr-str ack))
      ack)))

(let [rt (show/create-runtime {:model (#'fixture/running-model) :workspace-options nil})]
  (try
    (send! rt 0 {:op :cue-stage/open :cue-id :typed :stage-id "warm" :command-id "open-original"})
    (let [old-ack (send! rt 10 {:op :cue-stage/edit :stage-id "warm" :param :level :value 0.7
                               :command-id "edit-original"})
          old (first (show/staged-cues rt))]
      (send! rt 20 {:op :cue-stage/cancel :stage-id "warm" :command-id "cancel-original"})
      (send! rt 30 {:op :cue-stage/open :cue-id :typed :stage-id "warm" :params {:level 0.15}
                    :command-id "open-replacement"})
      (let [replacement (first (show/staged-cues rt))
            ;; Matches the request emitted by old-edit-ack-cannot-launch-a-replacement-stage-in-the-same-show.
            launch-ack (send! rt 40 {:op :cue-stage/launch :stage-id "warm" :command-id "late-launch-original"})
            running (get-in @(:state rt) [:model :instances (:instance-id launch-ack)])]
        (assert (= "warm" (:stage-id old) (:stage-id replacement)))
        (assert (= 0.7 (get-in old [:params :level])))
        (assert (= 0.15 (get-in replacement [:params :level]) (get-in running [:params :level])))
        (prn {:old-edit (select-keys old-ack [:status :revision])
              :old (select-keys old [:stage-id :status :params])
              :replacement (select-keys replacement [:stage-id :status :params])
              :late-launch (select-keys launch-ack [:status :revision :instance-id])
              :running-level (get-in running [:params :level])})))
    (finally (show/stop! rt))))
(shutdown-agents)
