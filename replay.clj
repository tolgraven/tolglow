(require '[afterglow.control.model :as control]
         '[afterglow.output.artnet :as artnet]
         '[clojure.data.json :as json]
         '[tolglow.show :as show])

(def operator {:operator-id :front-of-house})
(def push {:adapter :push-3 :session-id "capture-operator"})
(def repl {:adapter :repl :session-id "capture-repl"})
(def agent-source {:adapter :agent :session-id "end-admission-agent"})

(defn receipt [result]
  (select-keys result [:status :code :message :event-ids :due-beats :details]))

(defn command! [runtime beat command & [authority]]
  (let [result (show/submit! runtime :command command authority)]
    (show/tick! runtime (* beat 500.0))
    (deref result 3000 :timed-out)))

(defn post-end! [runtime current-beat due-beat instance event-id]
  (let [result (future
                 (show/dispatch-tool!
                  runtime "schedule_events"
                  {:events [{:id event-id :op "instance/end"
                             :instance-id instance :at {:beat due-beat}}]}
                  {:run-id "capture-run" :conversation-id (:session-id agent-source)
                   :command-id event-id}))]
    ;; The application waits for the owner. Keep this fixed transport position
    ;; until the owner has taken the queued tool command and answered.
    (loop [attempt 0]
      (if (or (realized? result) (>= attempt 1000))
        (deref result 3000 :timed-out)
        (do
          (show/tick! runtime (* current-beat 500.0))
          (Thread/sleep 2)
          (recur (inc attempt)))))))

(defn effect-model []
  (let [effect {:id :wash :version 1 :category :light
                :params {:accent {:type :number :default 0.0 :bounds [0.0 1.0]}
                         :level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                :outputs {:dimmer {:op :param :key :level}}}]
    (control/new-show
     {:show-id :hold-replay
      :transport {:playing? true :beat 0.0 :bpm 120.0}
      :registry {:effects {:wash effect}
                 :cues {:wash {:id :wash :effect-id :wash :version 1}}}
      :rig {:fixtures [{:id :wash :universe 1 :address 1 :channels {:dimmer 1}}]}})))

(defn checked! [expected actual label]
  (when-not (= expected actual)
    (throw (ex-info label {:expected expected :actual actual})))
  actual)

(defn replay [flow]
  (let [packets (atom [])
        sink {:send! (fn [universes _]
                       (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}
        runtime (show/create-runtime {:model (effect-model) :sink sink :workspace-options nil})
        event-id "agent-end"
        move? (= flow :move)]
    (try
      (let [launched (command! runtime 0 {:op :cue/launch :cue-id :wash :source push
                                         :launch {:mode :persistent}})
            instance (:instance-id launched)
            gesture {:instance-id instance :param :accent :control-id :encoder-1
                     :gesture-id :accent-touch :source push}
            begin (command! runtime 1 (assoc gesture :op :gesture/begin) operator)
            sample (command! runtime 1.5 (assoc gesture :op :gesture/sample :sequence 1 :value 0.5) operator)
            ramp (command! runtime 4 {:op :param/ramp :instance-id instance :param :level
                                      :event-id "operator-ramp" :over {:bars 5}
                                      :to 1.0 :source repl} operator)
            pending (fn [] (first (filter #(= event-id (:event-id %)) (:upcoming (show/schedule runtime)))))
            outcome (fn [] (select-keys (last (filter #(= event-id (:event-id %)) (:recent (show/schedule runtime))))
                                        [:event-id :status :reason :held-by :due-beat :fired-beat]))
            packet (fn []
                     (let [raw (peek @packets)
                           values (mapv #(bit-and 255 %) raw)]
                       (checked! [65 114 116 45 78 101 116 0 0 80] (subvec values 0 10) "Expected ArtDMX header")
                       {:universe (+ (nth values 14) (* 256 (nth values 15)))
                        :channel 1 :dimmer-byte (nth values 18)}))
            snapshot (fn [beat]
                       {:beat beat :instance-phase (->> (:instances (show/snapshot runtime))
                                                        (some #(when (= instance (:id %)) (:phase %))))
                        :artdmx (packet) :agent-event (outcome)})
            at! (fn [beat] (show/tick! runtime (* beat 500.0)) (snapshot beat))
            posted (when move? (post-end! runtime 4 28 instance event-id))
            attempt-beat (if move? 4.5 4)
            before (at! attempt-beat)
            holds (:holds (show/schedule runtime))
            pending-before (some-> (pending) (select-keys [:event-id :due-beat :op]))
            attempted (if move?
                        (command! runtime attempt-beat {:op :schedule/move :event-id event-id
                                                       :at {:beat 12} :source agent-source})
                        (post-end! runtime attempt-beat 12 instance event-id))
            pending-after (some-> (pending) (select-keys [:event-id :due-beat :op]))
            after (snapshot attempt-beat)
            released (command! runtime 5 (assoc gesture :op :gesture/end :last-sequence 1) operator)
            output (into [(assoc before :point :before-attempt) (assoc after :point :after-attempt) (snapshot 5)]
                         (map at! [8 11 12 13 16 20 24 27 28 29]))]
        (checked! (repeat 5 :accepted) (map :status [launched begin sample ramp released]) "Owner setup receipts")
        (checked! true (some #(when (= :accent (get-in % [:destination :param])) (:touched? %)) holds)
                  "Expected the accent gesture to remain open at the admission attempt")
        (checked! 28.0 (some #(when (= :level (get-in % [:destination :param])) (:until-beat %)) holds)
                  "Expected the level hold to remain known through beat 28")
        (when move?
          (checked! :accepted (:status posted) "Original beat-28 event admission")
          (checked! 28.0 (:due-beat pending-before) "Original owner schedule position"))
        (checked! (:artdmx before) (:artdmx after) "The attempt should leave the current ArtDMX value intact")
        {:flow flow
         :operator {:gesture :accent
                    :begin-beat 1 :sample-beat 1.5 :lift-beat 5
                    :ramp :level :ramp-start 4 :ramp-end 24 :hold-end 28
                    :receipts (mapv receipt [begin sample ramp released])}
         :holds-at-attempt (mapv #(update % :destination dissoc :instance-id) holds)
         :attempt {:beat attempt-beat :requested-due-beat 12
                   :operation (if move? "schedule/move" "schedule_events")
                   :scheduled-operation "instance/end"
                   :before-receipt (when posted (receipt posted))
                   :pending-before pending-before
                   :receipt (receipt attempted)
                   :pending-after pending-after}
         :samples output})
      (finally
        (show/stop! runtime)))))

(defn verify [revision-case {:keys [flow attempt samples] :as replay}]
  (let [move? (= flow :move)
        candidate? (= revision-case "candidate")
        due-frame (first (filter #(= 12 (:beat %)) samples))
        ramp-end (first (filter #(= 24 (:beat %)) samples))
        original-frame (first (filter #(= 28 (:beat %)) samples))]
    (checked! (if candidate? [:rejected :human-held] [:accepted nil])
              ((juxt :status :code) (:receipt attempt)) "Beat-12 admission")
    (when candidate?
      (checked! [:level 28.0]
                [(get-in attempt [:receipt :details :destination :param])
                 (get-in attempt [:receipt :details :until-beat])]
                "The refusal names the level hold known through beat 28"))
    (checked! (cond (not candidate?) 12.0 move? 28.0)
              (get-in attempt [:pending-after :due-beat]) "Owner schedule position after the attempt")
    (checked! (if candidate? nil [:cancelled :human-held])
              (some-> (:agent-event due-frame) not-empty ((juxt :status :reason))) "Beat-12 outcome")
    (checked! :running (:instance-phase due-frame) "Instance remains running at beat 12")
    (checked! 102 (get-in due-frame [:artdmx :dimmer-byte]) "ArtDMX level at beat 12")
    (checked! 255 (get-in ramp-end [:artdmx :dimmer-byte]) "ArtDMX ramp reaches full output at beat 24")
    (checked! (and candidate? move?)
              (= :fired (get-in original-frame [:agent-event :status])) "Original beat-28 outcome")
    replay))

(let [[revision-case tolglow-sha afterglow-sha output] *command-line-args*]
  (try
    (when-not (and (#{"baseline" "candidate"} revision-case) tolglow-sha afterglow-sha output)
      (throw (ex-info "Provide baseline|candidate, Tolglow SHA, Afterglow SHA and JSON output path" {})))
    (let [results {:case revision-case :tolglow tolglow-sha :afterglow afterglow-sha
                   :clock {:bpm 120 :beats-per-bar 4}
                   :capture {:format "ArtDMX encoder to an in-memory sink"
                             :input "Scripted Push-sourced owner gestures"
                             :physical-devices 0}
                   :flows (mapv #(verify revision-case (replay %)) [:post :move])}]
      (spit output (with-out-str (json/pprint results))))
    (finally
      (shutdown-agents))))
