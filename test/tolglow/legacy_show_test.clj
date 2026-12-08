(ns tolglow.legacy-show-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.movement :as movement]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.show :as show]))

(def ^:private model (delay (legacy/model)))

(def ^:private source {:adapter :repl :session-id "legacy-show-test"})

(defn- cells-of [page-id]
  (into {} (comp (filter #(= page-id (:page %))) (map (juxt :at identity))) legacy/cells))

(deftest every-legacy-pad-is-imported-or-skipped-with-a-reason
  (testing "the movement page: every set-cue! in tolglow.page/movement, plus the new cue on [7 0]"
    (is (= #{[0 0] [0 1] [0 2] [1 2] [3 1] [3 2] [3 3] [4 3] [3 4] [3 5] [4 0] [4 1] [5 1] [7 0]}
           (set (keys (cells-of :movement))))))
  (testing "each pointing page: seven head columns (rows 0-4 and the LFO on 7) and four flip cues"
    (doseq [kind (keys movement/pointing-kinds)
            :let [page (cells-of (keyword (str "pointing-" (name kind))))]]
      (is (= (into (set (for [x (range 7) y [0 1 2 3 4 7]] [x y])) (for [y (range 1 5)] [7 y]))
             (set (keys page))))
      (is (= 6 (count (filter #(= 2 (first (:at %))) (vals page))))
          "Column 2 is :moving-3, which the gig never patched")
      (is (every? :skip (filter #(#{2 7} (first (:at %))) (vals page))))))
  (testing "a cell either names a published cue or says why it was skipped"
    (doseq [{:keys [cue-id skip legacy] :as cell} legacy/cells]
      (is (string? legacy) (pr-str cell))
      (is (or (and cue-id (get-in @model [:registry :cues cue-id])) (string? skip)) (pr-str cell)))))

(deftest pages-put-each-cue-on-its-legacy-pad
  (let [pages (:pages @model)]
    (is (= #{:movement :pointing-aim :pointing-dir :pointing-pt :pointing-pt-raw} (set (keys pages))))
    (is (= :aim-fan (get-in pages [:movement :cells [3 6]])) "Legacy [3 1], counted from the top")
    (is (= :gather-orbit (get-in pages [:movement :cells [7 7]])))
    (is (= :aim-moving-mini-1-a-flip (get-in pages [:pointing-aim :cells [3 5]])))
    (doseq [[_ {:keys [cells]}] pages
            [_ cue-id] cells]
      (is (get-in @model [:registry :cues cue-id]) (str cue-id)))))

(defn- run
  "Launch `cue-ids` on a fresh runtime and return a snapshot every `step-ms`
  up to `until-ms`."
  [cue-ids until-ms step-ms]
  (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
    (try
      (let [receipts (mapv #(show/submit! runtime {:op :cue/launch :cue-id % :source source}) cue-ids)
            snapshots (vec (for [t (range 0 until-ms step-ms)] (do (show/tick! runtime t) (show/snapshot runtime))))]
        ;; The owner answers a launch on its next tick, so read receipts after ticking.
        (doseq [[id receipt] (map vector cue-ids receipts)]
          (is (= :accepted (:status (deref receipt 1000 :no-answer))) (str id)))
        snapshots)
      (finally (show/stop! runtime)))))

(defn- row [snapshot id] (get-in snapshot [:output :values id]))

(defn- close? [a b] (< (reduce + (map #(Math/abs (- (double %1) (double %2))) a b)) 1.0e-6))

(deftest every-movement-cue-moves-its-heads-without-faulting
  (doseq [{:keys [cue-id]} (vals (cells-of :movement)) :when cue-id
          :let [effect (get-in @model [:registry :effects (get-in @model [:registry :cues cue-id :effect-id])])
                snapshots (run [cue-id] 8000 250)
                views (map (fn [s] (into {} (for [id (:targets effect)]
                                              [id (select-keys (row s id) [:aim :direction :pan :tilt :intensity])])))
                           snapshots)]]
    (is (empty? (distinct (keep (comp :message :fault) (mapcat :instances snapshots)))) (str cue-id))
    (when-not (= :aim-fan cue-id) ; a static fan until its parameters move
      (is (< 4 (count (distinct views))) (str cue-id " changes over four bars")))))

(deftest one-head-of-each-pointing-kind-follows-its-cue
  (doseq [id [:aim-moving-2 :dir-moving-2 :pt-moving-2 :pt-raw-moving-2
              :aim-lfo-moving-2 :aim-moving-2-a :aim-moving-2-a-flip]
          :let [snapshots (run [id] 1000 250)]]
    (is (empty? (distinct (keep (comp :message :fault) (mapcat :instances snapshots)))) (str id))
    (is (some (fn [s] (some (row s :moving-2) [:aim :direction :pan])) snapshots) (str id))))

(deftest group-cues-share-the-groups-show-variable-and-the-flip-mirrors-it
  (let [s (peek (run [:aim-moving-mini-1-a :aim-moving-mini-3-a :aim-moving-mini-2-a-flip] 500 250))
        aims (map #(:aim (row s %)) [:moving-mini-1 :moving-mini-3 :moving-mini-2])]
    (is (= [0.0 1.0 (+ 2.0 rig/stage-shift)] (first aims)) "Group A starts at the legacy start point")
    (is (= (first aims) (second aims)) "Both heads in group A aim at one point")
    (is (= -1.0 (get-in @model [:variables :legacy-pointing :aim :a :mirror-x])))))

(deftest gather-orbit-spreads-joins-orbits-and-spreads-again
  ;; 124 BPM: a beat is 60000/124 ms; each part is two bars, eight beats.
  (let [beat (/ 60000.0 124)
        part (* 8 beat)
        at (fn [parts] (long (* parts part)))
        snapshots (run [:gather-orbit] (at 4.2) 25)
        sample (fn [parts] (nth snapshots (quot (at parts) 25)))
        aims (fn [s] (map #(:aim (row s %)) rig/moving-heads))
        spread (fn [s] (let [xs (map first (aims s))] (- (apply max xs) (apply min xs))))]
    (is (< 7.0 (spread (sample 0.5))) "Part one holds the spread line")
    (is (< (spread (sample 1.99)) 0.05) "Part two ends with every beam on one point")
    (let [mid (aims (sample 2.5))]
      (is (< 1.0 (spread (sample 2.5))) "Part three: they circle around each other")
      (is (= (count mid) (count (distinct mid)))))
    (is (< (spread (sample 2.99)) 0.25) "and meet again before spreading")
    (is (< 7.0 (spread (sample 4.1))) "A new cycle starts spread")))
