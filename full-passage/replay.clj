(require '[clojure.set :as set]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.signal-tracks :as signal-tracks])

(defn concert-with-two-writes []
  (let [passage (passage/concert 670 :b)
        write (first (filter #(= :level (get-in % [:command :param])) (:gestures passage)))
        earlier (-> write (update :beat - 0.125) (assoc-in [:command :value] 0.7))]
    (update passage :gestures #(vec (sort-by :beat (conj % earlier))))))

(defn instance-diff [before after]
  (let [instance-ids (set/union (set (keys before)) (set (keys after)))]
    (into {} (keep (fn [id]
                     (let [recorded (get before id)
                           replayed (get after id)]
                       (when (not= recorded replayed)
                         [id {:recorded (select-keys recorded [:cue-id :adapter :params])
                              :replayed (select-keys replayed [:cue-id :adapter :params])}]))))
          instance-ids)))

(defn assess-replay [before after]
  (into []
        (keep-indexed (fn [index [recorded replayed]]
                        (when (not= (dissoc recorded :t) (dissoc replayed :t))
                          {:index index
                           :beat (:beat recorded)
                           :digests (mapv :dmx-hash [recorded replayed])
                           :brightness (mapv :brightness [recorded replayed])
                           :instances (instance-diff (:instances recorded) (:instances replayed))})))
        (map vector before after)))

(defn report [attempt]
  (let [script (concert-with-two-writes)
        recorded (rehearsal/run-take script {:record-signals? true})
        bundle (:signal-tracks recorded)
        replay (rehearsal/run-take script {:signal-tracks bundle})
        frame-counts (mapv #(count (:frames %)) [recorded replay])
        differences (assess-replay (:frames recorded) (:frames replay))
        beats (set (map :beat differences))
        bass-rows (:rows (signal-tracks/track bundle "stem/bass/level"))
        receipts (filter #(= "Signal track control/push-3/chorus-wash/level@push-3-rehearsal" (:label %))
                         (:gestures replay))]
    (prn {:attempt attempt
          :frame-counts frame-counts
          :differences (take 10 differences)
          :difference-count (count differences)
          :replay-receipts (mapv #(select-keys % [:beat :accepted-beat :status :value]) receipts)
          :recording (select-keys (:recording bundle) [:frames :frames-dropped :truncated?])
          :bass-rows-at-difference (filterv #(contains? beats (first %)) bass-rows)
          :replay-delivery-at-difference (filterv #(contains? beats (last %)) (get-in replay [:signal-replay :delivered]))})
    (or (not (apply = frame-counts)) (seq differences))))

(let [attempts (parse-long (or (first *command-line-args*) "1"))
      failed? (some report (range 1 (inc attempts)))]
  (shutdown-agents)
  (System/exit (if failed? 1 0)))
