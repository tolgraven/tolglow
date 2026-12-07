(ns tolglow.rig.passage-audition
  "A recorded passage replayed in a translation audition (#889). The passage
  is a beat range of the show's run record (tolglow.integrations.live-runs),
  translated for the target rig. `schedule` turns its takes into launch,
  parameter and end events at beats relative to the range start; `step`
  fires the events a private audition model has reached, looping the range.
  Both are pure: the show owner supplies the command function.

    (def s (schedule run-record 16 48))   ; takes launched in beats [16, 48)
    (step (start s 100.0) model 104.0 apply-command)"
  (:require [tolglow.integrations.live-runs :as live-runs]))

(def max-length-beats
  "The longest passage an audition replays."
  1024)

(def max-takes
  "The most takes one passage replays."
  256)

(def min-length-beats
  "The shortest passage an audition replays, so a pass is never shorter than a beat."
  1)

(defn valid-range?
  "A passage range: finite beats, min-length-beats to max-length-beats long."
  [from to]
  (and (number? from) (number? to) (Double/isFinite (double from)) (Double/isFinite (double to))
       (<= min-length-beats (- to from) max-length-beats)))

(defn takes-in
  "Takes of record launched in [from, to), in launch order."
  [record from to]
  (filterv #(and (number? (:start-beat %)) (<= from (:start-beat %)) (< (:start-beat %) to))
           (live-runs/takes record)))

(defn within
  "record with only the takes launched in [from, to)."
  [record from to]
  (let [ids (set (map :take-id (takes-in record from to)))]
    (cond-> (update record :takes select-keys ids)
      (map? (:take-order record)) (update :take-order #(into (empty %) (filter (comp ids val)) %)))))

(defn schedule
  "Events of the takes in [from, to) of record, as [relative-beat event]
  sorted by beat, then launch order. A take launches with its recorded launch
  (live-runs/replay-launch), plays its moves and ends after its held length,
  or at the range end. A take still running when it was recorded ends at the
  range end. On one beat, ends of other takes come before launches, as they
  did live. Takes past max-takes are listed under :skipped-take-ids.
  Returns {:length-beats :events :take-ids :skipped-take-ids}."
  [record from to]
  (let [length (- (double to) (double from))
        [takes skipped] (split-at max-takes (takes-in record from to))]
    {:length-beats length
     :take-ids (mapv :take-id takes)
     :skipped-take-ids (mapv :take-id skipped)
     :events (->> (for [[order {:keys [take-id cue-id start-beat moves] :as t}] (map-indexed vector takes)
                        :let [rel (- (double start-beat) (double from))
                              end (min length (+ rel (double (or (live-runs/held-beats t) length))))]]
                    (concat [[rel order 1 {:op :launch :take-id take-id :cue-id cue-id :launch (live-runs/replay-launch t)}]]
                            (for [{move-beat :beat :keys [param value at]} moves
                                  :let [m (+ rel (double (or at (- move-beat start-beat))))]
                                  :when (and (<= rel m) (< m end))]
                              [m order 2 {:op :param :take-id take-id :param param :value value}])
                            ;; A zero-length take still launches before it ends.
                            [[end order (if (= end rel) 3 0) {:op :end :take-id take-id}]]))
                  (apply concat)
                  (sort-by (fn [[beat order kind]] [beat kind order]))
                  (mapv (fn [[beat _ _ event]] [beat event])))}))

(defn start
  "Playback state of schedule s from origin, the show beat the range starts on."
  [s origin]
  (assoc s :origin (double origin) :run 0 :loop 0 :cursor 0 :instances {}))

(defn- command-of [{:keys [instances run loop]} index {:keys [op take-id cue-id launch param value]}]
  ;; Unique per restart, pass and event: the owner replays a repeated command ID.
  (let [id (str "translation-passage:" run ":" loop ":" index)]
    (case op
      :launch {:op :cue/launch :command-id id :cue-id cue-id :launch launch}
      :param (when-let [instance-id (get instances take-id)]
               {:op :param/set :command-id id :instance-id instance-id :param param :value value})
      :end (when-let [instance-id (get instances take-id)]
             {:op :instance/end :command-id id :instance-id instance-id}))))

(defn- fire
  "Apply one event; a refused command is skipped, so a lost launch leaves its
  moves and end with nothing to act on."
  [player model index [_ event] apply!]
  (if-let [c (command-of player index event)]
    (let [{m :model ack :ack} (apply! model c)
          accepted? (= :accepted (:status ack))]
      [(cond-> player
         (and accepted? (= :launch (:op event)) (:instance-id ack)) (assoc-in [:instances (:take-id event)] (:instance-id ack))
         (= :end (:op event)) (update :instances dissoc (:take-id event))
         (not accepted?) (update :refused (fnil inc 0)))
       (if accepted? m model)])
    [player model]))

(defn- end-all [player model apply!]
  (reduce (fn [[p m] [take-id _]] (fire p m (str "end-" take-id) [0 {:op :end :take-id take-id}] apply!))
          [player model] (sort-by (comp str key) (:instances player))))

(defn- jump
  "End what runs and continue from the start of pass n."
  [player model n apply! back?]
  (let [[p m] (end-all player model apply!)]
    [(cond-> (assoc p :loop n :cursor 0 :fired-beat nil) back? (update :run inc)) m]))

(defn step
  "Fire every event model has reached at show beat. apply! takes a model and
  a command and returns {:model :ack}. A beat before the origin restarts the
  passage from there. A seek back before an event already fired, or a jump
  forward past the next pass, ends what runs and continues from the start of
  the pass the beat falls in, so no missed pass is replayed. Returns
  [player model]."
  [player model beat apply!]
  (let [beat (double beat)
        {:keys [origin length-beats fired-beat]} player
        pass (long (Math/floor (/ (- beat origin) length-beats)))
        [player model] (cond
                         (< beat origin)
                         (let [[p m] (jump player model 0 apply! true)] [(assoc p :origin beat) m])

                         (and fired-beat (< beat fired-beat)) (jump player model pass apply! true)

                         (> pass (inc (:loop player))) (jump player model pass apply! false)

                         :else [player model])]
    (loop [p player m model]
      (let [{:keys [events cursor origin length-beats]} p
            base (+ origin (* (:loop p) length-beats))]
        (cond
          (< cursor (count events))
          (let [[rel :as e] (nth events cursor)]
            (if (<= (+ base rel) beat)
              (let [[p' m'] (fire p m cursor e apply!)]
                (recur (-> p' (update :cursor inc) (assoc :fired-beat (+ base rel))) m'))
              [p m]))

          (<= (+ base length-beats) beat)
          (let [[p' m'] (end-all p m apply!)]
            (recur (-> p' (update :loop inc) (assoc :cursor 0)) m'))

          :else [p m])))))
