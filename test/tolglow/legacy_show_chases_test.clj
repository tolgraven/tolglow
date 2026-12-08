(ns tolglow.legacy-show-chases-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.effects :as fx]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.registry :as registry]
            [tolglow.show :as show]))

(def ^:private base-color [0.3 0.0 0.0])

(def ^:private model
  "The legacy show with a dim red, full-dimmer look under everything, so
  colour-only steps show and pass-through is visible."
  (delay
    (-> (legacy/model)
        (update :registry registry/publish :effects
                (fx/effect :test-base {:targets rig/all-fixtures :duration {:bars 4}}
                           (fx/color base-color) (fx/intensity 1.0)))
        (update :registry registry/publish :cues
                {:id :test-base :version 1 :effect-id :test-base :params {} :priority -1}))))

(def ^:private source {:adapter :repl :session-id "legacy-show-chases-test"})

(def ^:private beat (/ 60000.0 124))

(def ^:private frame-ms 20)

(defn- rounded [v] (mapv #(/ (Math/round (* 100.0 (double %))) 100.0) v))

(defn- trace
  "Launch `launches` ([cue-id launch-options]) on a fresh runtime, tick every
  20 ms (phase accumulators advance per frame) and keep each frame's
  instances and emitted colours."
  [launches until-ms]
  (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
    (try
      (let [receipts (mapv (fn [[id launch]]
                             (show/submit! runtime {:op :cue/launch :cue-id id :source source :launch launch}))
                           launches)
            frames (vec (for [t (range 0 until-ms frame-ms)]
                          (do (show/tick! runtime t)
                              (let [s (show/snapshot runtime)]
                                {:t t
                                 :cues (set (map :cue-id (:instances s)))
                                 :faults (keep (comp :message :fault) (:instances s))
                                 :colors (into {} (for [[id v] (get-in s [:output :values])]
                                                    [id (rounded (:emitted-color v))]))}))))]
        ;; The owner answers a launch on its next tick, so read receipts after ticking.
        (doseq [[[id] receipt] (map vector launches receipts)]
          (is (= :accepted (:status (deref receipt 1000 :no-answer))) (str id)))
        frames)
      (finally (show/stop! runtime)))))

(defn- seen
  "Colours `id` showed between `from` and `to` steps of `step-ms`."
  [frames id step-ms from to]
  (set (keep (fn [{:keys [t colors]}] (when (<= (* from step-ms) t (* to step-ms)) (colors id))) frames)))

(defn- during
  "Colours of `id` over the middle half of step `k`."
  [frames id step-ms k]
  (seen frames id step-ms (+ k 0.25) (+ k 0.75)))

(def ^:private dark [0.0 0.0 0.0])

(def ^:private base (rounded base-color))

(defn- rgb [name] (rounded (colors/rgb name)))

(defn- strobing
  "A strobe step: flashes of one colour between dark frames."
  [colors]
  (and (= 2 (count colors)) (contains? colors dark)))

(defn- strobe-color
  "The legacy strobes flashed white whatever lightness the page passed."
  [_lightness]
  [1.0 1.0 1.0])

(defn- cells [] (into {} (comp (filter #(= :effects-2 (:page %))) (map (juxt :at identity))) legacy/cells))

(deftest every-effects-2-pad-is-imported
  (is (= (into #{[0 0] [4 1] [4 2] [4 3] [4 4] [4 6] [5 1] [5 2] [5 3]} (for [y (range 6)] [6 y]))
         (set (keys (cells)))))
  (is (not-any? :skip (vals (cells))))
  (testing "legacy priorities, and the shoot pads launch as four-beat one-shots"
    (let [cue (fn [at] (get-in @model [:registry :cues (:cue-id ((cells) at))]))]
      (is (= {[0 0] 10000 [4 1] 1000 [4 2] 10000 [4 3] 20000 [4 4] 10000 [4 6] 30000
              [5 1] 0 [5 2] 0 [5 3] 0}
             (into {} (for [at [[0 0] [4 1] [4 2] [4 3] [4 4] [4 6] [5 1] [5 2] [5 3]]]
                        [at (:priority (cue at))]))))
      (doseq [y (range 6) :let [c (cue [6 y])]]
        (is (= [100000 :one-shot] [(:priority c) (:launch-mode c)]))
        (is (= {:beats 4} (get-in @model [:registry :effects (:effect-id c) :duration]))))))
  (is (= :chase-test-2 (get-in @model [:pages :effects-2 :cells [4 5]])) "Legacy [4 2], counted from the top"))

(deftest every-effects-2-cue-plays-without-faulting
  (doseq [{:keys [at cue-id]} (vals (cells))
          :let [one-shot? (= 6 (first at))
                frames (trace [[:test-base {}] [cue-id (if one-shot? {:mode :one-shot} {})]] 6000)
                views (set (map #(select-keys (:colors %) rig/all-fixtures) frames))]]
    (is (empty? (mapcat :faults frames)) (str cue-id))
    (is (< 1 (count views)) (str cue-id " changes the rig"))))

(deftest chase-test-1-steps-through-its-groups
  ;; 16 beats over 3 cycles: a step every 16/3 beats.
  (let [step (* 16/3 beat)
        frames (trace [[:test-base {}] [:chase-test-1 {}]] (long (* 9 step)))
        at (fn [id k] (during frames id step k))]
    (is (strobing (at :moving-mini-1 0)) "Step 1 strobes the minis")
    (is (contains? (at :moving-mini-1 0) (strobe-color 0.6)))
    (is (= #{base} (at :wash-1 0) (at :moving-1 0)) "and leaves every other target to the look beneath")
    (is (= #{dark} (at :moving-mini-1 1) (at :wash-1 1) (at :wash-2-1 1)) "Step 2 sets every fixture black")
    (is (strobing (at :wash-1 2)) "Step 3 strobes the washes")
    (is (= #{(rgb :royalblue)} (at :moving-mini-1 3)) "Step 4 colours the minis")
    (is (= #{base} (at :moving-mini-1 4) (at :wash-1 4) (at :moving-1 4)) "Step 5 was for the strips: the look beneath")
    (is (= #{(rgb :lightgoldenrodyellow)} (at :wash-1 5)))
    (is (strobing (at :moving-1 6)) "Step 7 strobes the moving heads, whitened")
    (is (contains? (at :moving-1 6) [1.0 1.0 1.0]))
    (is (= #{base} (at :moving-1 7) (at :moving-mini-1 7)) "Step 8 is blank: the look beneath")
    (is (= (at :moving-mini-1 0) (at :moving-mini-1 8)) "and it loops")))

(deftest chase-test-2-bounces-a-step-per-beat
  (let [frames (trace [[:test-base {}] [:chase-test-2 {}]] (long (* 15 beat)))
        strobes (fn [id] (set (filter #(strobing (during frames id beat %)) (range 15))))]
    (is (= #{4 10} (strobes :wash-1)) "Element 5 comes round again on the way back, not after a wrap")
    (is (= #{2 12} (strobes :moving-mini-1)))
    (is (= #{0 6 8 14} (strobes :moving-1)))
    (is (contains? (during frames :moving-1 beat 6) (strobe-color 0.99)) "Element 7")
    (is (= (during frames :moving-1 beat 6) (during frames :moving-1 beat 8)) "is played twice at the turn")
    (is (contains? (during frames :moving-1 beat 0) (strobe-color 0.7)))))

(deftest chase-test-3-picks-elements-by-a-seeded-position
  (let [pinned (fn [position id]
                 (seen (trace [[:test-base {}] [:chase-test-3 {:params {:min position :max position}}]] 1000)
                       id beat 0.5 2))]
    (is (= #{(rgb :seagreen)} (pinned 11.0 :wash-1)) "Position 11 is element 11, the seagreen washes")
    (is (strobing (pinned 1.0 :moving-1)) "Position 1 is the first element, the moving strobe")
    (is (= #{(rgb :orangered)} (pinned 9.0 :moving-mini-1))))
  (let [run (fn [seed] (mapv :colors (trace [[:test-base {}] [:chase-test-3 {:params {:seed seed}}]]
                                            (long (* 8 beat)))))
        a (run 0.0)]
    (is (= a (run 0.0)) "One seed replays the same frames")
    (is (not= a (run 7.0)))
    (is (< 3 (count (distinct (map #(select-keys % [:moving-1 :moving-mini-1 :wash-1]) a)))))))

(deftest chase-osc-follows-a-sine-through-its-elements
  (let [pinned (fn [cue position]
                 (seen (trace [[:test-base {}] [cue {:params {:min position :max position}}]] 1000)
                       :wash-1 beat 0.5 2))]
    (doseq [cue [:chase-osc :chase-random]]
      (is (= #{(rgb :lightgreen)} (pinned cue 2.0)) (str cue " element 2 is light green everywhere"))
      (is (= #{base} (pinned cue 3.0)) "Element 3 strobed the tube, which the gig never had: the look beneath shows")
      (is (= #{dark} (pinned cue 4.0)) "Element 4 is a blackout")))
  (testing "the sine starts at :min, the blank first element, and passes light green (2 of 1-8) on its way up and down"
    ;; Light green is at 1/7 of the swing, 0.123 of the 4-beat cycle.
    (let [frames (trace [[:test-base {}] [:chase-osc {}]] (long (* 4.2 beat)))
          green? (fn [{:keys [colors]}] (let [[r g] (colors :wash-1)] (and (< 0.8 g) (< r 0.6))))
          greens (map #(/ (:t %) beat) (filter green? frames))]
      (is (every? #(< (apply max (map (fn [a b] (Math/abs (double (- a b)))) % base)) 0.05) (seen frames :wash-1 beat 0 0.1)) "nearly blank at launch: the look beneath")
      (is (seq greens))
      (is (every? #(or (< 0.39 % 0.6) (< 3.4 % 3.61)) greens))
      (is (some #(< 3.4 % 3.61) greens))
      (is (not (green? (nth frames (quot (long (* 2 beat)) frame-ms)))) "At :max it shows the sparkles"))))

(deftest blanker-blacker-blacks-out-every-other-step-and-passes-the-rest
  (let [frames (trace [[:test-base {}] [:chase-blanker-blacker {}]] (long (* 36 beat)))
        step (* 4 beat)]
    (doseq [k [0 1 2 4 6 8]]
      (is (= #{base} (during frames :wash-1 step k)) (str "step " (inc k) " passes the look beneath")))
    (doseq [k [3 5 7]]
      (is (= #{dark} (during frames :wash-1 step k)) (str "step " (inc k) " is black")))))

(deftest color-chases-step-through-their-colours
  (let [step (* 4 beat)
        colours (fn [cue n]
                  (let [frames (trace [[:test-base {}] [cue {}]] (long (* n step)))]
                    (mapv #(during frames :wash-1 step %) (range n))))]
    (is (= (mapv (comp hash-set rgb) [:royalblue :orangered :purple :white :royalblue])
           (colours :chase-color 5)))
    (is (= [#{(rgb :royalblue)} #{base} #{(rgb :orangered)}] (colours :chase-color-gap 3)))
    (is (= [#{(rgb :royalblue)} #{base} #{base} #{dark} #{(rgb :orangered)}] (colours :chase-color-pad 5)) "blank pads, then black")))

(deftest shoot-cues-are-one-shots-that-end
  (doseq [[cue during-shot] [[:chase-shoot-orange (rgb :orange)] [:chase-shoot-blue (rgb :blue)]
                             [:chase-shoot-blue-htp (rounded (mapv max base (colors/rgb :blue)))] [:chase-shoot-black dark]]
          :let [frames (trace [[:test-base {}] [cue {:mode :one-shot}]] (long (* 6 beat)))]]
    (is (= #{during-shot} (seen frames :wash-1 beat 1.5 3.5)) (str cue " holds its colour"))
    (when-not (#{:chase-shoot-black :chase-shoot-blue-htp} cue)
      (is (every? #(< (Math/abs (double %)) 0.025)
                  (map - (map #(* 0.5 (+ %1 %2)) during-shot base)
                       (get-in (nth frames (quot (long (* 0.5 beat)) frame-ms)) [:colors :wash-1])))
          (str cue " is half way through its one-beat crossfade from the look beneath after half a beat")))
    (is (contains? (:cues (nth frames (quot (long (* 3 beat)) frame-ms))) cue))
    (is (not (contains? (:cues (peek frames)) cue)) (str cue " has ended after four beats"))
    (is (= base (get-in (peek frames) [:colors :wash-1])) "and the look beneath is back")))
