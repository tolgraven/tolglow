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
  the sides swapped. Each choice becomes one preference event in an
  append-only local ledger of EDN lines. A rater's reliability weight is
  their agreement with themselves on hidden repeats, smoothed toward 1/2:
  (consistent + 1) / (repeats + 2).

  Everything here is pure except the ledger file functions (`append!`,
  `read-ledger`, `choose!`), which the caller runs off the lighting deadline.
  Clips for a pair are rendered from its takes' frames after the session
  (dev/preview/room-clip.mjs); this namespace never renders."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [tolglow.automation.random :as random]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.passage :as passage]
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
    (cond-> {:type :preference/pair :event-id (str session-id "/" trial-id)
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

(defn read-ledger
  "Every event in the ledger file at path, oldest first; [] when it does not
  exist. A last line that does not read, as a write cut short leaves it, is
  left out; any other unreadable line throws."
  [path]
  (let [file (io/file path)]
    (if-not (.exists file)
      []
      (let [lines (with-open [reader (io/reader file)]
                    (into [] (remove #(re-matches #"\s*" %)) (line-seq reader)))
            last-index (dec (count lines))]
        (into [] (keep-indexed (fn [i line]
                                 (try (edn/read-string line)
                                      (catch Exception error
                                        (when (< i last-index)
                                          (throw (ex-info "Unreadable preference ledger line"
                                                          {:path (str path) :line (inc i)} error)))))))
              lines)))))

(def ^:private ledger-lock (Object.))

(defn append!
  "Append event to the ledger file at path as one EDN line. Events are never
  rewritten; a partial last line, which only a write cut short leaves, is
  dropped first. Returns event."
  [path event]
  (let [file (io/file path)
        line (binding [*print-length* nil *print-level* nil *print-meta* false
                       *print-dup* false *print-readably* true *print-namespace-maps* false]
               (pr-str event))]
    (locking ledger-lock
      (io/make-parents file)
      ;; A write cut short leaves a partial line, never a whole event: drop it.
      (when (.exists file)
        (with-open [f (java.io.RandomAccessFile. file "rw")]
          (let [end (loop [i (.length f)]
                      (if (zero? i) 0
                          (do (.seek f (dec i))
                              (if (= 10 (.read f)) i (recur (dec i))))))]
            (when (< end (.length f)) (.setLength f end)))))
      (spit file (str line "\n") :append true))
    event))

(defn choose!
  "Record picking :left or :right in a pending trial of session to the
  ledger at path, the REPL operation. Refuses a trial already answered in
  this process's view of the ledger (the lock is per JVM: one writer per
  ledger file)."
  [session path trial-id picked]
  (locking ledger-lock
    (when (some #(and (= (:session-id session) (:session-id %)) (= trial-id (:trial-id %))) (read-ledger path))
      (throw (ex-info "Trial already answered" {:trial-id trial-id})))
    (append! path (choice-event session trial-id picked (str (java.time.Instant/now))))))
