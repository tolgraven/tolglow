(require '[afterglow.control.model :as model]
         '[afterglow.output.artnet :as artnet]
         '[afterglow.sync :as sync]
         '[afterglow.sync.ableton-link :as link]
         '[clojure.data.json :as json]
         '[tolglow.connections :as connections]
         '[tolglow.show :as show])

(defn observe [runtime packets event-id stage time-ms]
  (let [model (:model @(:state runtime))
        schedule (show/schedule runtime)
        relevant? #(= event-id (:event-id %))
        instances (filter #(= event-id (get-in % [:source :scheduled-event-id])) (vals (:instances model)))]
    {:stage stage
     :time-ms time-ms
     :transport (select-keys (:transport model) [:beat :source :source-epoch :bpm :meter])
     :upcoming (mapv #(select-keys % [:event-id :due-beat]) (filter relevant? (:upcoming schedule)))
     :recent (mapv #(select-keys % [:event-id :status :due-beat :at-beat :time-ms :rebased-beats :reason])
                   (filter relevant? (:recent schedule)))
     :instances (mapv #(select-keys % [:cue-id :started-at-beat :started-at-ms]) instances)
     :artdmx-dimmer (when-let [packet (peek @packets)] (bit-and 255 (nth packet 18)))}))

(defn replay []
  (let [packets (atom [])
        wash {:id :wash :version 1 :category :light
              :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
              :outputs {:dimmer {:op :param :key :level}}}
        show-model (model/new-show
                    {:show-id :link-nudge-replay :transport {:playing? true :beat 0.0 :bpm 120.0}
                     :registry {:effects {:wash wash}
                                :cues {:wash {:id :wash :effect-id :wash :version 1}}}
                     :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
        runtime (show/create-runtime
                 {:model show-model :workspace-options nil
                  :sink {:send! (fn [universes _]
                                  (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}})
        manager (connections/sync (:connections runtime))
        event-id "next-bar"
        status! (fn [beat time-ms]
                  (link/receive! manager nil {:type :link/status :source-id :ableton-link
                                             :time-ms time-ms :beat beat :bpm 120.0 :playing? true}))
        step! (fn [[stage beat time-ms]]
                (status! beat time-ms)
                (show/tick! runtime time-ms)
                (observe runtime packets event-id stage time-ms))]
    (try
      (sync/select-source! manager :ableton-link)
      (status! 4.03 100)
      (show/tick! runtime 100)
      (let [reply (show/submit! runtime {:op :schedule/post :command-id "replay-post"
                                        :source {:adapter :repl :session-id "link-nudge-replay"}
                                        :events [{:id event-id :op :cue/launch :cue-id :wash
                                                  :grid {:bars 1}
                                                  :launch {:mode :persistent :params {:level 1.0}}}]})
            _ (show/tick! runtime 100)
            posted (select-keys (deref reply 1000 {}) [:status :event-ids :due-beats])
            rows (into [(observe runtime packets event-id :scheduled 100)]
                       (map step!)
                       [[:backward-nudge 3.78 130]
                        [:recross-beat-four 4.06 270]
                        [:rolling 5.0 740]
                        [:rolling 6.0 1240]
                        [:rolling 7.0 1740]
                        [:before-target 7.90 2190]
                        [:fired 8.02 2250]
                        [:second-nudge 7.96 2280]
                        [:recross-beat-eight 8.10 2350]])]
        (assert (= {:status :accepted :event-ids [event-id] :due-beats [8.0]} posted) posted)
        (assert (= [4.03 3.78 4.06 5.0 6.0 7.0 7.9 8.02 7.96 8.1] (mapv #(get-in % [:transport :beat]) rows)) rows)
        (assert (every? #(= :ableton-link (get-in % [:transport :source])) rows) rows)
        (assert (= #{0} (set (map #(get-in % [:transport :source-epoch]) rows))) rows)
        (assert (= [8.0 8.0 8.0 8.0 8.0 8.0 8.0 nil nil nil] (mapv #(get-in % [:upcoming 0 :due-beat]) rows)) rows)
        (assert (= [0 0 0 0 0 0 0 1 1 1] (mapv #(count (:instances %)) rows)) rows)
        (assert (= [0 0 0 0 0 0 0 255 255 255] (mapv :artdmx-dimmer rows)) rows)
        (assert (= {:event-id event-id :status :fired :due-beat 8.0 :at-beat 8.02 :time-ms 2250}
                   (get-in rows [7 :recent 0])) rows)
        (assert (= {:cue-id :wash :started-at-beat 8.02 :started-at-ms 2250}
                   (get-in rows [7 :instances 0])) rows)
        (doseq [row (drop 7 rows)]
          (assert (= [2250] (mapv :started-at-ms (:instances row))) row)
          (assert (= [[:fired 2250]] (mapv (juxt :status :time-ms) (:recent row))) row))
        {:tolglow (System/getenv "TOL_REPLAY_REVISION")
         :afterglow (System/getenv "AFTERGLOW_REPLAY_REVISION")
         :capture "Injected Ableton Link statuses through the Link adapter into the live show owner; ArtDmx captured in memory."
         :posted posted
         :rows rows})
      (finally (show/stop! runtime)))))

(spit (first *command-line-args*) (str (json/write-str (replay)) "\n"))
(shutdown-agents)
