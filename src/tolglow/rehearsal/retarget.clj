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

(defn- replay-launches [ctx model launches]
  (let [registry (:registry model)
        dark-ids (into #{} (map (comp :id :cue)) (vals (:dark ctx)))]
    (into {}
          (map (fn [[time turn]]
                 (when (> (count (set (map :session turn))) 1)
                   (throw (ex-info "Multiple captured auto sessions launched on the same frame" {:time-ms time})))
                 [(double time)
                  (mapv (fn [{:keys [cue-id params]}]
                          (let [cue (get-in registry [:cues cue-id])
                                effect (registry/cue-effect registry cue)]
                            {:cue-id cue-id
                             :params (if (contains? dark-ids cue-id)
                                       (select-keys params (keys (:params effect)))
                                       params)}))
                        turn)]))
          (group-by :time-ms launches))))

(defn run-captured-take
  "Capture the source owner's accepted auto choices and replay them in order
  through the target owner at the same logical frame times. Returns both
  captures. :model and :decide can override the default source and suggestion.
  The supplied :decide runs once for each source suggestion."
  ([passage target] (run-captured-take passage target {}))
  ([passage target {:keys [model decide] :or {decide identity} :as options}]
   (let [source (or model (source-model passage))
         suggestions (volatile! {})
         options (dissoc options :model :decide :recorded-auto-launches)
         source-take (rehearsal/run-take passage
                                        (assoc options :model source
                                               :decide (fn [suggestion]
                                                         (let [chosen (decide suggestion)]
                                                           (vswap! suggestions assoc (:run-id suggestion) chosen)
                                                           chosen))))
         _ (when (seq (:status source-take))
             (throw (ex-info "Source rehearsal did not complete cleanly" {:status (:status source-take)})))
         ctx (assoc (retarget/prepare source target) :captured-auto? true)
         model (assoc (retarget/target-model ctx) :transport (:transport source))
         launches (replay-launches ctx model (:auto-launches source-take))
         target-take (rehearsal/run-take passage
                                        (assoc options :model model :recorded-auto-launches launches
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
