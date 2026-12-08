(ns tolglow.legacy-show-effects-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.effects :as fx]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.registry :as registry]
            [tolglow.show :as show]))

(def ^:private model
  "The legacy show plus a pale-blue wash on every fixture at priority 0, for
  the cues that filter the lighting beneath them."
  (delay (-> (legacy/model)
             (update :registry registry/publish :effects
                     (fx/effect :test-base {:targets rig/all-fixtures} (fx/color [0.6 0.8 1.0]) (fx/intensity 1.0)))
             (update :registry registry/publish :cues
                     {:id :test-base :version 1 :effect-id :test-base :params {} :priority 0}))))

(def ^:private source {:adapter :repl :session-id "legacy-show-effects-test"})

(def ^:private cells (into {} (comp (filter #(= :effects (:page %))) (map (juxt :at identity))) legacy/cells))

(defn- cue [id] (get-in @model [:registry :cues id]))

(defn- run
  "Launch `cue-ids` (with `launch` options per ID) on a fresh runtime and
  return a snapshot at each of `times` ms."
  ([cue-ids times] (run cue-ids times {}))
  ([cue-ids times launch]
   (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
     (try
       (let [receipts (mapv #(show/submit! runtime {:op :cue/launch :cue-id % :source source
                                                     :launch (get launch % {})})
                            cue-ids)
             snapshots (vec (for [t times] (do (show/tick! runtime t) (show/snapshot runtime))))]
         ;; The owner answers a launch on its next tick, so read receipts after ticking.
         (doseq [[id receipt] (map vector cue-ids receipts)]
           (is (= :accepted (:status (deref receipt 1000 :no-answer))) (str id)))
         snapshots)
       (finally (show/stop! runtime))))))

(defn- color [snapshot id] (get-in snapshot [:output :values id :emitted-color]))

(defn- faults [snapshots] (distinct (keep (comp :message :fault) (mapcat :instances snapshots))))

(def ^:private beat-ms (/ 60000.0 124))

(def ^:private filters
  "Cues that grade or darken the colour beneath; they run over the test wash."
  #{:fx-bloom-black :fx-bloom-keyhole :fx-bloom-keyhole-held :fx-bloom-keyhole-mods :fx-bloom-reverse})

(def ^:private static
  "Cues whose band never moves: the held bloom sits at `:max`, the reverse
  bloom at the `:fraction` its pad's velocity set."
  #{:fx-bloom-held-halo :fx-bloom-reverse})

(deftest every-legacy-pad-is-imported-or-skipped-with-a-reason
  (testing "every set-cue!, cue/code and cue/put of tolglow.page/effects, with cue/put's real pads"
    (is (= #{[0 0] [0 1] [0 2] [0 3] [0 4] [0 5] [0 6] [0 7]
             [1 0] [1 1] [1 2] [1 4] [1 5] [2 0] [3 1] [3 2] [3 3]
             [4 1] [4 2] [4 3] [4 4] [4 5]
             [5 0] [5 1] [5 4] [5 5] [5 6] [5 7]
             [6 0] [6 1] [6 2] [6 4] [6 7]
             [7 2] [7 3] [7 4] [7 5] [7 6]}
           (set (keys cells)))))
  (testing "code pads and strip-only pads are skipped with the reason"
    (is (= #{[1 0] [1 1] [1 2] [1 4] [1 5] [2 0] [3 1] [3 2] [3 3] [0 5] [0 6] [5 1] [6 1] [6 4]}
           (set (keep (fn [[at c]] (when (:skip c) at)) cells))))
    (is (every? #(re-find #"^Code cue: " (:skip (cells %))) [[1 0] [1 1] [1 2] [1 4] [1 5] [2 0] [3 1] [3 2] [3 3]]))
    (is (re-find #":show/end-all" (:skip (cells [3 2]))))
    (is (every? #(re-find #"no LED strips" (:skip (cells %))) [[0 5] [0 6] [5 1] [6 1] [6 4]])))
  (testing "the third confetti covers :bloom-link on [5 6], and every cue is published"
    (is (= :fx-confetti-3 (:cue-id (cells [5 6]))))
    (is (= :fx-confetti-3 (get-in @model [:pages :effects :cells [5 1]])) "Legacy [5 6], counted from the top")
    (doseq [{:keys [cue-id]} (vals cells) :when cue-id]
      (is (cue cue-id) (str cue-id)))))

(deftest cues-keep-their-legacy-priority-colour-and-held-pads
  (is (= {:fx-bloom-keyhole-held 1000 :fx-bloom-reverse 1002 :fx-bloom-mod 2001 :fx-bloom-stripe-2 1012
          :fx-bloom-keyhole 2001 :fx-bloom-moving-mini 20 :fx-sparkle-red 20 :fx-confetti-4 10
          :fx-pinstripe-3 0 :fx-stripe-pan 0}
         (into {} (for [id [:fx-bloom-keyhole-held :fx-bloom-reverse :fx-bloom-mod :fx-bloom-stripe-2
                            :fx-bloom-keyhole :fx-bloom-moving-mini :fx-sparkle-red :fx-confetti-4
                            :fx-pinstripe-3 :fx-stripe-pan]]
                    [id (:priority (cue id))]))))
  (is (= #{:fx-bloom-keyhole-held :fx-bloom-reverse}
         (set (keep (fn [{:keys [cue-id]}] (when (= :held (:launch-mode (cue cue-id))) cue-id)) (vals cells)))))
  (is (= "#ff4500" (:swatch (cue :fx-confetti-4))))
  (is (= ["#ff0000" "#ff0000" "#ff0000"] (map (comp :swatch cue) [:fx-confetti :fx-confetti-2 :fx-confetti-3]))))

(deftest every-cue-launches-and-changes-over-four-bars
  (doseq [{:keys [cue-id]} (vals cells) :when cue-id
          :let [effect-id (:effect-id (cue cue-id))
                ;; The legacy default chance (1e-4 per frame) suited hundreds of
                ;; strip pixels; the gig's 16 heads need a higher one to show.
                launch (if (re-find #"sparkle" (name cue-id)) {cue-id {:params {:chance 0.05}}} {})
                ids (if (filters effect-id) [:test-base cue-id] [cue-id])
                snapshots (run ids (range 0 8000 250) launch)
                views (map (fn [s] (into {} (for [id rig/all-fixtures]
                                              [id (select-keys (get-in s [:output :values id])
                                                               [:emitted-color :direction])])))
                           snapshots)]]
    (is (empty? (faults snapshots)) (str cue-id))
    (if (static effect-id)
      (is (= 1 (count (distinct views))) (str cue-id " holds still"))
      (is (< 1 (count (distinct views))) (str cue-id " changes over four bars")))))

(deftest a-bloom-band-sweeps-out-from-the-centre-on-the-beat
  ;; Minis: distances 4.24 (1 and 3), 3.0 (2) and 0.2 (4) from the X/Y origin;
  ;; the sine starts at :min 0 on the transport's beat 0 and reaches :max 1 at beat 2.
  (let [[start peak] (run [:fx-bloom-moving-mini] [0 (Math/round (* 2 beat-ms))])
        green [0.0 1.0 0.0] dark [0.0 0.0 0.0]]
    (is (= [dark dark dark green] (map #(color start %) [:moving-mini-1 :moving-mini-2 :moving-mini-3 :moving-mini-4])))
    (is (= [green dark green dark] (map #(color peak %) [:moving-mini-1 :moving-mini-2 :moving-mini-3 :moving-mini-4])))
    (is (= (set (rig/resolve-name :moving-mini))
           (set (get-in @model [:registry :effects :fx-bloom-moving-mini :targets])))
        "The bloom only touches its own group")))

(deftest a-keyhole-bloom-dims-everything-outside-its-window
  (let [[start peak] (run [:test-base :fx-bloom-keyhole] [0 (Math/round (* 2 beat-ms))])
        base [0.6 0.8 1.0] dimmed (mapv #(* 0.2 %) base)
        close? (fn [a b] (< (reduce + (map #(Math/abs (- %1 %2)) a b)) 1.0e-9))]
    (is (close? base (color start :moving-2)) "Near the centre at beat 0")
    (is (close? dimmed (color start :wash-8)))
    (is (close? dimmed (color peak :moving-2)))
    (is (close? base (color peak :wash-8)) "The furthest head at beat 2")))

(deftest a-black-bloom-darkens-the-lighting-beneath
  (let [[start peak] (run [:test-base :fx-bloom-black] [0 (Math/round (* 2 beat-ms))])]
    (is (= [0.0 0.0 0.0] (color start :moving-2)))
    (is (= [0.6 0.8 1.0] (color start :wash-8)))
    (is (= [0.0 0.0 0.0] (color peak :wash-8)))))

(defn- lit [snapshots]
  (mapv (fn [s] (mapv #(color s %) rig/all-fixtures)) snapshots))

(deftest a-sparkle-replays-from-its-seed
  (let [times (range 0 8000 50)
        sparks (fn [seed] (lit (run [:fx-sparkle-red] times {:fx-sparkle-red {:params {:chance 0.05 :seed seed}}})))
        a (sparks 7.0)]
    (is (< 10 (count (filter #(some (fn [c] (some pos? c)) %) a))) "Sparks appear")
    (is (= a (sparks 7.0)) "The same seed replays the same frames")
    (is (not= a (sparks 8.0)) "Another seed sparks elsewhere")
    (testing "a spark starts at the colour and fades out"
      (let [red (fn [frame] (map first frame))
            peaks (filter pos? (mapcat red a))]
        (is (< 0.75 (apply max peaks)))
        (is (< (apply min peaks) 0.2))))))

(deftest pinstripe-columns-alternate-colours-and-move-each-step
  ;; wash-1 (X -4.2) and wash-2 (X -3.0) are neighbouring columns; a step is 4 beats.
  (let [[a b] (run [:fx-pinstripe-2] [100 (Math/round (+ 100 (* 4 beat-ms)))])
        blue [0.0 0.0 1.0] red [1.0 0.0 0.0]]
    (is (= #{blue red} (set [(color a :wash-1) (color a :wash-2)])))
    (is (= (color a :wash-1) (color a :wash-3)) "Every other column matches")
    (is (= [(color a :wash-2) (color a :wash-1)] [(color b :wash-1) (color b :wash-2)]) "The next step swaps them")))

(deftest stripes-point-alternate-columns-in-alternate-directions
  ;; :moving-mini-1 (X -3.0) and :moving-2 (X 0.2) fall in different stripes.
  (let [[s] (run [:fx-stripe-pan] [100])
        pan (fn [id] (get-in s [:output :values id :direction 0]))]
    (is (< 0.4 (pan :moving-mini-1)) "Stripe 1 starts on the second value, pan 30")
    (is (< (pan :moving-2) -0.4) "Stripe 0 on the first, pan -30")
    (is (= (pan :moving-2) (pan :moving-mini-3)))))

(defn- hue-degrees [[r g b]]
  (let [hi (max r g b) d (- hi (min r g b))
        h (cond (= hi r) (mod (/ (- g b) d) 6.0) (= hi g) (+ 2.0 (/ (- b r) d)) :else (+ 4.0 (/ (- r g) d)))]
    (* 60.0 h)))

(deftest confetti-flakes-take-hues-from-their-range
  (let [snapshots (run [:fx-confetti] (range 0 8000 250))
        flakes (filter #(some pos? %) (mapcat (fn [s] (map #(color s %) rig/all-fixtures)) snapshots))]
    (is (< 20 (count flakes)))
    (is (every? #(<= 209.9 (hue-degrees %) 260.1) flakes) "Between :min-hue 210 and :max-hue 260 degrees")))
