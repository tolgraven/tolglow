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
      (is (every? :skip (filter #(= 2 (first (:at %))) (vals page))))
      (is (= 4 (count (filter #(and (= 7 (first (:at %))) (:cue-id %)) (vals page))))
          "Column 7's flip cues set the group mirror while they run (#1523)")))
  (testing "a cell either names a published cue or says why it was skipped"
    (doseq [{:keys [cue-id skip legacy] :as cell} legacy/cells]
      (is (string? legacy) (pr-str cell))
      (is (or (and cue-id (get-in @model [:registry :cues cue-id])) (string? skip)) (pr-str cell)))))

(deftest pages-put-each-cue-on-its-legacy-pad
  (let [pages (:pages @model)]
    (is (= #{:main-dimmer :main-dimmer-units :movement :pointing-aim :pointing-dir :pointing-pt
             :pointing-pt-raw :effects :effects-2 :color :color-units :channels-color
             :channels-global :modulator}
           (set (keys pages))))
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

(defn- run-with
  "Like `run`, but launches each cue with its own params."
  [launches until-ms step-ms]
  (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
    (try
      (doseq [[id params] launches]
        (show/submit! runtime {:op :cue/launch :cue-id id :launch {:params params} :source source}))
      (vec (for [t (range 0 until-ms step-ms)] (do (show/tick! runtime t) (show/snapshot runtime))))
      (finally (show/stop! runtime)))))

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 1.0e-3))

(deftest pointing-cues-use-afterglows-angles-and-coordinates
  (testing "aim takes legacy coordinates, Z moved by the stage shift"
    (let [s (peek (run-with [[:aim-moving-2 {:x 1.0 :y 0.5 :z 3.0}]] 500 250))]
      (is (= [1.0 0.5 (+ 3.0 rig/stage-shift)] (:aim (row s :moving-2))))))
  (testing "positive tilt lowers the beam and positive pan turns it toward +X"
    (let [s (peek (run-with [[:pt-moving-2 {:pan 0.0 :tilt 30.0}]] 500 250))
          [x y z] (:direction (row s :moving-2))]
      (is (and (near? x 0.0) (near? y -0.5) (near? z (Math/cos (Math/toRadians 30))))))
    (let [s (peek (run-with [[:pt-moving-2 {:pan 30.0 :tilt 0.0}]] 500 250))
          [x y] (:direction (row s :moving-2))]
      (is (and (near? x 0.5) (near? y 0.0)))))
  (testing "raw pan/tilt goes through the head's [centre half-circle] calibration"
    (let [s (peek (run-with [[:pt-raw-moving-2 {:pan 90.0 :tilt 45.0}]] 500 250))
          {:keys [pan tilt]} (row s :moving-2)]
      (is (near? pan (/ (+ 127 (* 90 (/ 85 180.0))) 255.0)))
      (is (near? tilt (/ (* 45 (/ 256 180.0)) 255.0)))))
  (testing "a pointing LFO moves its head"
    (let [aims (map #(:aim (row % :moving-2)) (run [:aim-lfo-moving-2] 4000 250))]
      (is (< 8 (count (distinct aims)))))))

(deftest group-cues-share-the-groups-show-variable-and-the-flip-mirrors-it
  (let [runtime (show/create-runtime {:model (assoc-in @model [:variables :legacy-pointing :aim :a :x] 1.5)
                                      :workspace-options nil})]
    (try
      (doseq [id [:aim-moving-mini-1-a :aim-moving-mini-3-a :aim-moving-mini-2-a-flip]]
        (show/submit! runtime {:op :cue/launch :cue-id id :source source}))
      (show/tick! runtime 0)
      (show/tick! runtime 250)
      (let [aims (fn [] (map #(:aim (row (show/snapshot runtime) %)) [:moving-mini-1 :moving-mini-3 :moving-mini-2]))
            [a b unflipped] (aims)]
        (is (= [1.5 1.0 (+ 2.0 rig/stage-shift)] a) "Group A's point, from its show variables")
        (is (= a b) "Both heads in group A aim at one point")
        (is (= a unflipped) "No flip cue runs, so the flip cell is unmirrored")
        (testing "the flip X cue mirrors the flip cell's X while it runs (#1523)"
          (show/submit! runtime {:op :cue/launch :cue-id :pointing-flip-aim-a-x :source source})
          (show/tick! runtime 500)
          (show/tick! runtime 750)
          (is (= [-1.5 1.0 (+ 2.0 rig/stage-shift)] (last (aims))))
          (is (= a (first (aims))) "the unflipped cells are unchanged"))
        (testing "and the mirror comes back once it ends"
          (let [id (some (fn [i] (when (= :pointing-flip-aim-a-x (:cue-id i)) (:id i))) (:instances (show/snapshot runtime)))]
            (show/submit! runtime {:op :instance/end :instance-id id :force? true :source source}))
          (show/tick! runtime 1000)
          (show/tick! runtime 1250)
          (is (= a (last (aims))))))
      (finally (show/stop! runtime)))))

(deftest crossover-takes-the-heads-one-step-at-a-time
  ;; One step per `:beats` (4) beats at 124 BPM, no fade, starting at launch.
  (let [step-ms (* 4 (/ 60000.0 124))
        ids (vec (mapcat rig/resolve-name rig/legacy-moving-names))
        n (count ids)
        snapshots (run-with [[:crossover {:fade-fraction 0.0}]] (long (* (+ n 3) step-ms)) 50)
        at-step (fn [k] (nth snapshots (quot (long (* (+ k 0.5) step-ms)) 50)))
        lit (fn [s] (set (filter #(pos? (apply max (:emitted-color (row s %)))) ids)))]
    (doseq [k (range n)]
      (is (= (set (take (inc k) ids)) (lit (at-step k))) (str "step " k " has heads 0.." k " crossed")))
    (is (= (set ids) (lit (at-step n))) "End step: everyone in the end colour")
    (is (every? #(= [0.0 0.0 (+ 2.5 rig/stage-shift)] (:aim (row (at-step n) %))) ids))
    (is (empty? (lit (at-step (inc n)))) "Blank step")
    (is (= #{(first ids)} (lit (at-step (+ n 2)))) "and round again")))

(deftest crossover-and-circles-sit-above-the-other-movement-cues-as-in-legacy
  (let [prio #(get-in @model [:registry :cues % :priority])]
    (is (= [0 0 0 4 5] (map prio [:aim-fan :twirl :can-can :circle-chain :crossover])))
    (is (= [20 30] (map prio [:aim-moving-2 :aim-lfo-moving-2])))))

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
