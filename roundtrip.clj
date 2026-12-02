(require '[tolglow.show :as show]
         '[tolglow.knob-typed-destinations-test :as fixture])

(defn send! [rt t command]
  (let [reply (show/submit! rt :command command {:operator-id "offline/913"})]
    (show/tick! rt t)
    (let [ack (deref reply 3000 ::timeout)]
      (assert (= :accepted (:status ack)) (pr-str ack)))))

(defn check-roundtrip [version link]
  (let [rt (show/create-runtime {:model (#'fixture/running-model) :workspace-options nil})]
    (try
      (send! rt 0 {:op :knob/create :knob-id "k" :name "Master" :links [link]})
      (send! rt 10 {:op :cue-stage/open :cue-id :typed :stage-id "preflight"})
      (send! rt 20 {:op :cue-stage/edit :stage-id "preflight" :param :level :value 0.73})
      (let [stage (first (show/staged-cues rt))
            saved (:model (show/export-show rt))
            reply (show/submit! rt :import {:source (show/export-show-source rt)})]
        (assert (= 0.73 (get-in stage [:params :level])))
        (assert (= version (get-in saved [:knobs :schema-version])))
        (assert (nil? (get-in saved [:control :tolglow.cue-staging/stages])))
        (show/tick! rt 30)
        (assert (= :accepted (:status (deref reply 3000 ::timeout))))
        (assert (empty? (show/staged-cues rt)))
        (assert (= [link] (mapv #(select-keys % (keys link)) (get-in saved [:knobs :knobs "k" :links]))))
        (let [reloaded (:model (show/export-show rt))]
          (assert (= (:knobs saved) (:knobs reloaded)))
          (prn {:knob-version version :edited-level (get-in stage [:params :level])
                :restored-stage-count (count (show/staged-cues rt)) :reexport-identical-knobs true})))
      (finally (show/stop! rt)))))

(doseq [[v link] [[1 {:id "level" :destination {:kind :param :cue-id :typed :param :level} :range [0.0 1.0]}]
                  [2 {:id "zoom" :destination {:kind :param :cue-id :typed :param :zoom}
                      :range [0.0 4.0] :quantize {:step 0.25}}]]]
  (check-roundtrip v link))
(shutdown-agents)
