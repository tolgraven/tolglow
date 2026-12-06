(ns tolglow.rehearsal.retarget
  "Replay a rehearsal take's agent decisions on a reference rig (#858). The
  recorded agent's suggestions for a passage are retargeted
  (tolglow.rig.retarget) onto the target, and the take plays through the
  real show owner with captured output on the target model, through the same
  agent path (tolglow.integrations.agent/run! and show/dispatch-tool!) as the
  source take.

    (require '[tolglow.rehearsal.retarget :as rr] '[tolglow.rehearsal.passage :as passage])
    (def p (passage/club 670))
    (println (tolglow.rig.retarget/summary (rr/record p :movers-pars)))
    (def take (rr/run-take p :movers-pars))
    (rr/output-digest take)"
  (:require [afterglow.runtime.replay :as replay]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.agent-script :as script]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.registry :as registry]
            [tolglow.rig.retarget :as retarget]))

(defn decisions
  "The recorded agent's suggestion for every section of passage, as it answers
  a section line it hears ahead of time."
  [passage]
  (mapv #(script/suggestion passage %) (range (count (:sections passage)))))

(defn source-model [passage] (passage/model (:bpm passage)))

(defn record
  "The retargeted record of passage's agent decisions onto target (a
  reference rig ID or a show model)."
  [passage target]
  (retarget/retarget (source-model passage) target (decisions passage)))

(defn run-take
  "Play passage on target with every agent suggestion retargeted, through the
  real show owner with captured output. Options as tolglow.rehearsal/run-take."
  ([passage target] (run-take passage target {}))
  ([passage target options]
   (let [source (source-model passage)
         ctx (retarget/prepare source target)
         model (assoc (retarget/target-model ctx) :transport {:playing? true :beat 0.0 :bpm (double (:bpm passage))})]
     (rehearsal/run-take passage (assoc options :model model
                                        :decide #(retarget/retarget-suggestion ctx source %))))))

(defn- destination-launch [ctx registry dark-ids {:keys [cue-id params]}]
  (if-let [target (retarget/destination-cue-id ctx cue-id)]
    (let [cue (get-in registry [:cues target])]
      {:cue-id target
       :params (if (dark-ids target)
                 (select-keys params (keys (:params (registry/cue-effect registry cue))))
                 params)})
    {:unavailable-cue-id cue-id}))

(defn- replay-turns [ctx model turns]
  (let [registry (:registry model)
        dark-ids (into #{} (map (comp :id :cue)) (vals (:dark ctx)))]
    (into {}
          (map (fn [{:keys [key launches]}] [key (mapv #(destination-launch ctx registry dark-ids %) launches)]))
          turns)))

(defn- identify-scheduled-events [{:keys [run-id] :as suggestion}]
  (update suggestion :calls
          (fn [calls]
            (mapv (fn [{:keys [id name] :as call}]
                    (cond-> call
                      (= "schedule_events" name)
                      (update-in [:arguments :events]
                                 (fn [events]
                                   (mapv (fn [index event]
                                           ;; Reserve the ordinary scheduler-generated ID before
                                           ;; retargeting can drop earlier events in the same post.
                                           (cond-> event
                                             (and (map? event) (not (:id event)))
                                             (assoc :id (str run-id "/" id "/" index))))
                                         (range) events)))))
                  calls))))

(defn- require-portable-start! [model side]
  (when (or (seq (get-in model [:auto :state :owned-instance-ids]))
            (some #(= :auto (get-in % [:source :adapter])) (vals (:instances model))))
    (throw (ex-info "Captured replay requires a startup auto session without existing auto instances"
                    {:side side :reason :active-auto-ownership}))))

(defn- startup-model [ctx source model]
  (if-let [{:keys [enabled? config state]} (:auto source)]
    (let [[{configuration :configuration} reports] (retarget/retarget-auto ctx {:kind :startup}
                                                                           {:configuration (assoc config :enabled? true)})
          _ (when (and enabled? (or (false? (:enabled? configuration)) (nil? state)
                                    (and (some? (:epoch state)) (not= (:epoch state) (:epoch source)))))
              (throw (ex-info "The source's startup auto session cannot be replayed" {:reason :startup-auto-unavailable
                                                                                       :report reports})))
          state (when enabled?
                  (cond-> (dissoc state :refusals :owned-launches)
                    (some? (:epoch state)) (assoc :epoch (:epoch model))))]
      (assoc model :auto {:enabled? (true? enabled?) :config (dissoc configuration :enabled?) :state state}))
    (dissoc model :auto)))

(defn run-captured-take
  "Capture the source owner's auto decisions, including dark turns, and replay
  their accepted choices through the target owner at the same logical times. Returns both
  captures. :model and :decide can override the default source and suggestion.
  The supplied :decide runs once for each source suggestion."
  ([passage target] (run-captured-take passage target {}))
  ([passage target {:keys [model decide] :or {decide identity} :as options}]
   (let [source (or model (source-model passage))
         _ (require-portable-start! source :source)
         ctx (assoc (retarget/prepare source target) :captured-auto? true)
         model (assoc (retarget/target-model ctx) :transport (:transport source))
         _ (require-portable-start! model :target)
         model (startup-model ctx source model)
         suggestions (volatile! {})
         options (dissoc options :model :decide :recorded-auto-launches :recorded-auto-turns)
         source-take (rehearsal/run-take passage
                                        (assoc options :model source
                                               :decide (fn [suggestion]
                                                         (let [chosen (identify-scheduled-events (decide suggestion))]
                                                           (vswap! suggestions assoc (:run-id suggestion) chosen)
                                                           chosen))))
         _ (when (seq (:status source-take))
             (throw (ex-info "Source rehearsal did not complete cleanly" {:status (:status source-take)})))
         turns (replay-turns ctx model (:auto-turns source-take))
         target-take (rehearsal/run-take passage
                                        (assoc options :model model :recorded-auto-turns turns
                                               :decide (fn [suggestion]
                                                         (if-let [chosen (get @suggestions (:run-id suggestion))]
                                                           (retarget/retarget-suggestion ctx source chosen)
                                                           (throw (ex-info "Target requested an uncaptured source suggestion"
                                                                           {:run-id (:run-id suggestion)}))))))]
     {:source source-take :target target-take})))

(defn output-digest
  "SHA-256 over the take's per-frame output hashes, in order."
  [take]
  (replay/digest (mapv :dmx-hash (:frames take))))
