(ns tolglow.rehearsal.pairs
  "Blind comparison of two agent takes of one passage (#840).

  A pair is two seeded replays of the club passage that share the passage
  seed (sections, drums and transport stop) and differ only in the agent's
  take seed, from which the agent script derives every configure_auto seed.
  Each take is named by the content hash of its command sequence: the
  agent's tool rounds and receipts and every accepted auto decision with its
  launches. Replaying the same seeds reproduces the same sequence.

  A session shows one rater the session's pairs in a seeded order, each with
  a seeded left/right side, followed by hidden repeats of some of them with
  the sides swapped. Each choice becomes one tolglow-preference/1 event
  (signal :blind-ab) in the same local ledger the show writes operator
  presses to (#838), by default preference/default-path. A rater's reliability weight is
  their agreement with themselves on hidden repeats, smoothed toward 1/2:
  (consistent + 1) / (repeats + 2).

  Everything here is pure except the ledger file functions (`append!`,
  `read-ledger`, `choose!`), which the caller runs off the lighting deadline.
  Clips are rendered after the session, never during a show: `clip-passage`
  replays one take with the show measuring lighting activity and keeps each
  committed frame in a bar window as {beat, snapshot, meters}, and
  `write-clip-passage!` writes it as the passage file
  dev/preview/room-clip.mjs renders (room-clip/3). This namespace never
  renders."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [tolglow.agent-log.writer :as writer]
            [tolglow.automation.random :as random]
            [tolglow.preference :as preference]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.show :as show]
            [tolglow.signal-tracks :as signal-tracks]))

(defn command-sequence
  "What a take's agent decided: its tool rounds and receipts (without wall
  time) and every accepted auto decision with its launches."
  [take]
  {:agent (mapv #(dissoc % :wall-ms) (:agent take))
   :turns (vec (:auto-turns take))})

(defn sequence-id
  "The content hash of a take's command sequence."
  [take]
  (signal-tracks/content-hash (command-sequence take)))

(defn take-passage
  "Take (:a or :b) of the club passage for passage-seed, played by the agent
  with agent-seed. The agent's take seed is derived from both, as concert
  takes derive theirs, so one agent seed draws differently on another
  passage. The take keeps the two runs' recording and run IDs apart."
  [passage-seed take agent-seed]
  (assoc (passage/club passage-seed) :take take :agent-seed agent-seed
         :take-seed (random/derive-seed passage-seed :take agent-seed)))

(defn- short-hash [x]
  (subs (signal-tracks/content-hash x) 7 19))

(defn pair-id
  "The pair's ID: passage seed, agent seeds and a short hash of both command
  sequences, so takes run with other options never share an ID."
  [passage-seed [seed-a seed-b] sequences]
  (str "club-" passage-seed "-" seed-a "-" seed-b "-" (short-hash sequences)))

(defn make-pair
  "Run the club passage for passage-seed with each agent seed and return the
  pair: its ID, passage, both takes' seeds and sequence IDs, and the takes
  themselves under :runs (for clip rendering; the ledger never stores them).
  options go to tolglow.rehearsal/run-take. Throws when the seeds are equal
  or the takes decided the same."
  ([passage-seed agent-seeds] (make-pair passage-seed agent-seeds {}))
  ([passage-seed [seed-a seed-b :as agent-seeds] options]
   (when (= seed-a seed-b)
     (throw (ex-info "A pair needs two different agent seeds" {:agent-seeds agent-seeds})))
   (let [runs (mapv #(rehearsal/run-take (take-passage passage-seed %1 %2) options) [:a :b] agent-seeds)
         ids (mapv sequence-id runs)]
     (when (apply = ids)
       (throw (ex-info "Both takes made the same decisions" {:agent-seeds agent-seeds :sequence (first ids)})))
     {:pair-id (pair-id passage-seed agent-seeds ids)
      :passage {:id :club :seed passage-seed :beats (passage/length-beats (:passage (first runs)))}
      :takes {:a {:agent-seed seed-a :sequence (ids 0)}
              :b {:agent-seed seed-b :sequence (ids 1)}}
      :runs {:a (runs 0) :b (runs 1)}})))

(defn replays?
  "True when replaying both takes of pair with the same seeds reproduces
  their command sequences."
  ([pair] (replays? pair {}))
  ([{:keys [passage takes]} options]
   (every? (fn [[take {:keys [agent-seed sequence]}]]
             (= sequence (sequence-id (rehearsal/run-take (take-passage (:seed passage) take agent-seed) options))))
           takes)))

(defn- unit [seed & parts]
  (second (random/next-random (apply random/derive-seed seed parts))))

(defn- seeded-shuffle [seed parts xs]
  (->> xs
       (map-indexed (fn [i x] [(apply unit seed (concat parts [i])) i x]))
       (sort-by (juxt first second))
       (mapv #(nth % 2))))

(defn new-session
  "A blind rating session for one rater. pairs are make-pair results (or
  their ledger form without :runs). Options: :seed (integer, required),
  :rater (string ID, required), :role (:operator, :dj or :audience),
  :viewpoint (the camera the clips use) and :repeats (hidden repeat pairs,
  default 1, at most the number of pairs). The session ID names the rater,
  the seed and a hash of the pairs and options, so another session never
  reuses its trial IDs in the ledger. Trials list the pairs in a seeded
  order with a seeded side for take :a; repeats follow every original with
  the sides swapped."
  [pairs {:keys [seed rater role viewpoint repeats] :or {repeats 1 role :operator}}]
  (when-not (integer? seed) (throw (ex-info "A session needs an integer :seed" {:seed seed})))
  (when-not (and (string? rater) (seq rater)) (throw (ex-info "A session needs a :rater ID" {:rater rater})))
  (when-not (#{:operator :dj :audience} role) (throw (ex-info "Unknown rater role" {:role role})))
  (let [pairs (mapv #(dissoc % :runs) pairs)
        ids (mapv :pair-id pairs)
        _ (when-not (and (seq ids) (every? string? ids) (apply distinct? ids))
            (throw (ex-info "A session needs pairs with distinct IDs" {:pair-ids ids})))
        repeats (max 0 (min (long (or repeats 1)) (count pairs)))
        order (seeded-shuffle seed [:order rater] ids)
        side (fn [id] (if (< (unit seed :side rater id) 0.5) [:a :b] [:b :a]))
        originals (mapv (fn [i id] {:trial-id (str "t" i) :pair-id id :order (side id)}) (range) order)
        repeated (take repeats (seeded-shuffle seed [:repeat rater] originals))
        trials (into originals
                     (map-indexed (fn [i {:keys [trial-id pair-id order]}]
                                    {:trial-id (str "t" (+ (count originals) i)) :pair-id pair-id
                                     :order (vec (reverse order)) :repeat-of trial-id}))
                     repeated)]
    {:session-id (str "pairs-" rater "-" seed "-" (short-hash [(sort ids) (map :takes pairs) role viewpoint repeats]))
     :seed seed :rater rater :role role :viewpoint viewpoint
     :pairs (zipmap ids pairs) :trials trials}))

(defn choice-event
  "The preference event for picking :left or :right in trial of session.
  recorded-at is the wall-clock time the boundary supplies."
  [{:keys [session-id rater role viewpoint pairs trials]} trial-id picked recorded-at]
  (let [{:keys [pair-id order repeat-of] :as trial} (some #(when (= trial-id (:trial-id %)) %) trials)
        _ (when-not trial (throw (ex-info "No such trial" {:trial-id trial-id})))
        _ (when-not (#{:left :right} picked) (throw (ex-info "Pick :left or :right" {:picked picked})))
        {:keys [passage takes]} (pairs pair-id)
        winner (if (= :left picked) (first order) (second order))
        loser (if (= winner :a) :b :a)]
    (cond-> {:schema preference/schema-id :type :preference/pair :event-id (str "pref/pair/" session-id "/" trial-id)
             :signal {:type :blind-ab :polarity 1 :comparison :preferred-over-other :derived? false}
             :decision {:pair-id pair-id :preferred (get-in takes [winner :sequence]) :over (get-in takes [loser :sequence])}
             :actor {:role role :surface :rehearsal-pairs}
             :attention {:attended? true :evidence :rating} :weight 1.0 :propensity nil :scope {:consent :local}
             :session-id session-id :trial-id trial-id :pair-id pair-id :passage passage
             :preferred (get-in takes [winner :sequence]) :over (get-in takes [loser :sequence])
             :winner winner :takes takes
             :rater rater :role role :viewpoint viewpoint
             :order order :picked picked :recorded-at recorded-at}
      repeat-of (assoc :repeat-of repeat-of))))

(defn reliability
  "A rater's agreement with themselves on hidden repeats in events:
  {:repeats n :consistent k :weight (k + 1) / (n + 2)}. A repeat counts once
  both it and its original were answered; a trial answered twice (two
  processes appending to one ledger) counts by its first answer."
  [events rater]
  (let [own (filter #(and (= :preference/pair (:type %)) (= rater (:rater %))) events)
        by-trial (reduce (fn [m e] (update m [(:session-id e) (:trial-id e)] #(or % e))) {} own)
        answered (keep (fn [{:keys [session-id repeat-of winner]}]
                         (when-let [original (and repeat-of (by-trial [session-id repeat-of]))]
                           (= winner (:winner original))))
                       (vals by-trial))
        n (count answered)
        k (count (filter true? answered))]
    {:repeats n :consistent k :weight (/ (+ k 1.0) (+ n 2.0))}))

(defn pending
  "The session's trials that events has no choice for yet, in order."
  [{:keys [session-id trials]} events]
  (let [done (set (keep #(when (= session-id (:session-id %)) (:trial-id %)) events))]
    (filterv #(not (done (:trial-id %))) trials)))

(def ^:private pair-keywords
  "Fields of a blind choice that are keywords in memory and names in the ledger."
  [:type :role :viewpoint :picked :winner])

(defn- pair-event
  "A ledger record read back with a blind choice's enum fields as keywords,
  as choice-event made them (its :takes and :passage stay JSON data); any
  other kind of event unchanged."
  [record]
  (if (= "preference/pair" (:type record))
    (-> (reduce (fn [r k] (cond-> r (string? (get r k)) (update k keyword))) record pair-keywords)
        (update :order #(mapv keyword %))
        (update :signal #(-> % (update :type keyword) (update :comparison keyword)))
        (update :actor #(-> % (update :role keyword) (update :surface keyword)))
        (update :attention #(cond-> % (string? (:evidence %)) (update :evidence keyword)))
        (update :scope #(cond-> % (string? (:consent %)) (update :consent keyword))))
    record))

(defn- read-line*
  "One ledger line: JSON, or an EDN line a ledger from before #838 holds."
  [line]
  (if (str/starts-with? (str/triml line) "{:")
    (edn/read-string line)
    (pair-event (json/read-str line :key-fn keyword))))

(defn read-ledger
  "Every event in the preference ledger file at path (default
  preference/default-path), oldest first; [] when it does not exist. Blind
  choices come back with their enum fields as keywords; lines an earlier
  EDN ledger holds still read. A line that does not read, as a write cut
  short leaves it, is left out and its line number listed in the result's
  metadata under :torn."
  ([] (read-ledger (preference/default-path)))
  ([path]
   (if-not (.exists (io/file path))
     []
     (with-open [reader (io/reader path)]
       (let [parsed (into [] (keep-indexed (fn [i line]
                                             (when-not (str/blank? line)
                                               (try [:event (read-line* line)]
                                                    (catch Exception _ [:torn (inc i)])))))
                          (line-seq reader))]
         (with-meta (into [] (keep (fn [[kind v]] (when (= :event kind) v))) parsed)
           {:torn (into [] (keep (fn [[kind v]] (when (= :torn kind) v))) parsed)}))))))

(def ^:private ledger-lock (Object.))

(defn append!
  "Append event to the ledger file at path as one JSON line, after a partial
  last line if a write was cut short; never rewrites. Returns event."
  [path event]
  (writer/append-line! path (str (json/write-str (preference/json-record event)) "\n"))
  event)

(defn choose!
  "Record picking :left or :right in a pending trial of session to the
  preference ledger at path (default preference/default-path), the REPL
  operation. Refuses a trial already answered in this process's view of the
  ledger (the check is per JVM)."
  ([session trial-id picked] (choose! session (preference/default-path) trial-id picked))
  ([session path trial-id picked]
   (locking ledger-lock
     (when (some #(and (= (:session-id session) (:session-id %)) (= trial-id (:trial-id %))) (read-ledger path))
       (throw (ex-info "Trial already answered" {:trial-id trial-id})))
     (append! path (choice-event session trial-id picked (str (java.time.Instant/now)))))))

(defn- clip-frame
  "One committed frame as room-clip/3 reads it: its beat, the snapshot fields
  the Room draws (rig and per-fixture output values) and the L0 flashing and
  strobe meters of the same frame, null when unmeasured."
  [runtime record]
  (let [view (show/snapshot runtime)
        meters (get (show/look runtime) "meters")]
    {:beat (:beat record)
     :snapshot (-> (select-keys view [:show-id :epoch :revision :frame-number :time-ms :rig :master :blackout? :cut?])
                   (assoc :output (select-keys (:output view) [:values])))
     :meters {:flashing (get meters "flashing") :strobe (get meters "strobe")}}))

(defn clip-passage
  "Replay take (:a or :b) of pair with the show measuring lighting activity,
  keeping the committed frames from bar from-bar for bars bars (default the
  whole passage) as room-clip/3 frames, starting with the last frame at or
  before the window's first beat, which the clip shows until the next one.
  The owner commits its first frame after beat 0, so a window from bar 0
  shows that first frame from beat 0, stamped :held-from-beat. The frames run
  through the first one at or after the window's last beat, which room-clip/3
  needs to show the window's final samples without freezing (it renders two
  to eight bars).

  The replay uses the passage's own model with lighting activity metered;
  supply :model (the one the pair's takes ran with) for a pair made with a
  custom model. Other options go to run-take, as they did for make-pair. Throws unless the replay made the
  take's decisions, so a clip always shows the sequence its ledger events
  name. Returns {:pair-id :take :sequence :window :frames}."
  ([pair take] (clip-passage pair take {}))
  ([{:keys [pair-id passage takes]} take {:keys [from-bar bars] :or {from-bar 0} :as options}]
   (let [{:keys [agent-seed sequence]} (get takes take)
         _ (when-not sequence (throw (ex-info "No such take" {:take take :pair-id pair-id})))
         p (take-passage (:seed passage) take agent-seed)
         start (* from-bar passage/beats-per-bar)
         end (if bars (* (+ from-bar bars) passage/beats-per-bar) Double/POSITIVE_INFINITY)
         model (assoc-in (or (:model options) (passage/model (:bpm p))) [:settings :lighting-activity :enabled?] true)
         run (rehearsal/run-take p (merge (dissoc options :from-bar :bars :model)
                                          {:model model
                                           :observe-frame (fn [runtime {:keys [beat] :as record}]
                                                            (when (<= (- start passage/beats-per-bar) beat (+ end passage/beats-per-bar))
                                                              (clip-frame runtime record)))}))
         replayed (sequence-id run)]
     (when-not (= sequence replayed)
       (throw (ex-info "The clip replay made other decisions than the take" {:take take :expected sequence :replayed replayed})))
     {:pair-id pair-id :take take :sequence sequence :window {:from-bar from-bar :bars bars}
      :frames (let [observed (into [] (keep :observed) (:frames run))
                    through (count (take-while #(< (:beat %) end) observed))
                    frames (subvec observed 0 (min (count observed) (inc through)))
                    before (count (take-while #(<= (:beat %) start) frames))]
                (cond
                  (pos? before) (subvec frames (dec before))
                  (seq frames) (into [(assoc (first frames) :beat (double start) :held-from-beat (:beat (first frames)))] frames)
                  :else frames))})))

(defn write-clip-passage!
  "Write a clip-passage result as the JSON passage file room-clip.mjs reads
  (--passage), with the pair, take and sequence beside the frames. Returns
  the path."
  [path clip]
  (let [file (io/file path)]
    (io/make-parents file)
    (with-open [writer (io/writer file)]
      (json/write (preference/json-record clip) writer))
    (str path)))
