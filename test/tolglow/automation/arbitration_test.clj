(ns tolglow.automation.arbitration-test
  "Arbitration between proposal sources (#827): the same inputs give the same
  batch and reasons, a seed changes only ties, holds, lanes and human
  schedules are never overridden, agent incumbents need the margin and stay
  inside the lock horizon, and the merged batch posts through the real owner."
  (:require [afterglow.control.model :as control]
            [clojure.test :refer [deftest is testing]]
            [tolglow.automation.arbitration :as arbitration]
            [tolglow.human-holds :as holds]
            [tolglow.show :as show]))

(def ^:private effect
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- runtime []
  (show/create-runtime
   {:model (control/new-show
            {:show-id :arbitration-test :transport {:playing? true :beat 0.0 :bpm 120.0}
             :registry {:effects {:wash effect}
                        :cues {:wash {:id :wash :effect-id :wash :version 1 :categories [:colour]}
                               :wash-b {:id :wash-b :effect-id :wash :version 1 :categories [:movement]}
                               :wash-c {:id :wash-c :effect-id :wash :version 1}}}
             :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
    :sink {:send! (fn [_ _])} :workspace-options nil}))

(defn- model [rt] (:model @(:state rt)))

(defn- tick! [rt] (show/tick! rt (inc (get-in @(:state rt) [:model :time-ms]))))

(defn- settle! [rt reply]
  (loop [n 0]
    (when (and (not (realized? reply)) (< n 200)) (tick! rt) (Thread/sleep 2) (recur (inc n))))
  (deref reply 1000 ::timeout))

(defn- src [session] {:adapter :agent :session-id session})

(defn- ramp [id cue at-bar over-bars to]
  {:op "param/ramp" :id id :at {:bar at-bar} :select {:ids [cue] :pick "all"} :target "param" :param "level"
   :to to :over {:bars over-bars} :curve "linear"})

(defn- setp [id cue at-bar to]
  {:op "param/set" :id id :at {:bar at-bar} :select {:ids [cue] :pick "all"} :target "param" :param "level" :value to})

(defn- launch [id cue at-bar]
  {:op "cue/launch" :id id :at {:bar at-bar} :select {:ids [cue] :pick "first"}})

(defn- proposal [session id confidence events & [groups]]
  {:source (src session) :id id :confidence confidence :events events :groups (or groups [])})

(defn- codes [result] (into {} (map (juxt (juxt (comp :session-id :source) :proposal) :code)) (:decisions result)))

(def ^:private window {:to-beat 32.0})

(deftest three-sources-with-overlapping-claims-resolve-the-same-way-every-time
  (let [rt (runtime)
        m (model rt)
        proposals [(proposal "a" "a1" 0.8 [(ramp "a-swell" "wash" 1 2 0.9)])
                   (proposal "b" "b1" 0.6 [(setp "b-set" "wash" 2 0.3)])
                   (proposal "b" "b2" 0.4 [(launch "b-launch" "wash-c" 2)])
                   (proposal "c" "c1" 0.5 [(launch "c-launch" "wash-b" 1)])]
        input {:proposals proposals :model m :window window :seed 7}
        result (arbitration/arbitrate input)]
    (try
      (is (= {["a" "a1"] :accepted ["b" "b1"] :outranked ["b" "b2"] :accepted ["c" "c1"] :accepted} (codes result))
          "b's set loses the destination to a's ramp, so b's other alternative gets in")
      (is (= ["a-swell" "b-launch" "c-launch"] (sort (map :id (:events result)))))
      (is (= ["a1"] (:conflicts (some #(when (= "b1" (:proposal %)) %) (:decisions result)))))
      (is (= result (arbitration/arbitrate input)) "the same inputs give the same result")
      (is (= result (arbitration/arbitrate (assoc input :seed 99))) "with no ties a seed changes nothing")
      (is (= {"a-swell" 0.8 "b-launch" 0.4 "c-launch" 0.5} (:ledger result)) "accepted events enter the ledger with their score")
      (testing "the merged batch posts through the real owner and every event is accepted"
        (let [ack (settle! rt (show/submit! rt :command {:op :schedule/post :events (:events result)
                                                         :source {:adapter :agent :session-id "orchestrator"}}))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= (set (map :id (:events result))) (set (:event-ids ack))))))
      (finally (show/stop! rt)))))

(deftest ties-break-on-the-seed
  (let [m (model (runtime))
        input {:proposals [(proposal "a" "a1" 0.5 [(setp "a-set" "wash" 1 0.2)])
                           (proposal "b" "b1" 0.5 [(setp "b-set" "wash" 1 0.8)])]
               :model m :window window}
        winner (fn [seed] (->> (arbitration/arbitrate (assoc input :seed seed)) :events first :id))
        winners (set (map winner (range 32)))]
    (is (= #{"a-set" "b-set"} winners) "different seeds pick different winners of an exact tie")
    (is (every? #(= (winner %) (winner %)) (range 8)) "one seed always picks the same one")))

(deftest holds-lanes-and-human-schedules-are-never-overridden
  (let [rt (runtime)]
    (try
      (let [launched (settle! rt (show/submit! rt :command {:op :cue/launch :cue-id :wash :launch {:mode :persistent}
                                                            :source {:adapter :repl :session-id "human"}}))
            instance-id (:instance-id launched)
            m (model rt)]
        (testing "a destination under a performer's hold"
          (let [held (holds/touch m [{:target :param :instance-id instance-id :param :level}]
                                  {:adapter :push-3 :session-id "push"} "gesture-1")
                r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [(ramp "a-swell" "wash" 1 2 0.9)])]
                                          :model held :window window :seed 1})]
            (is (= {["a" "a1"] :human-held} (codes r)))
            (is (empty? (:events r)))))
        (testing "an optional event on a held destination is trimmed, not the whole proposal"
          (let [held (holds/touch m [{:target :param :instance-id instance-id :param :level}]
                                  {:adapter :push-3 :session-id "push"} "gesture-1")
                r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [(assoc (ramp "a-swell" "wash" 1 2 0.9) :label "opt")
                                                                             (launch "a-launch" "wash-b" 1)]
                                                                [{:group "opt" :optional? true}])]
                                          :model held :window window :seed 1})]
            (is (= {["a" "a1"] :accepted} (codes r)))
            (is (= ["a-launch"] (map :id (:events r))))
            (is (= ["a-swell"] (:trimmed (first (:decisions r)))))))
        (testing "a proposal whose every event is trimmed is held, and its source's other alternative still counts"
          (let [held (holds/touch m [{:target :param :instance-id instance-id :param :level}]
                                  {:adapter :push-3 :session-id "push"} "gesture-1")
                r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [(assoc (ramp "a-swell" "wash" 1 2 0.9) :label "opt")]
                                                                [{:group "opt" :optional? true}])
                                                      (proposal "a" "a2" 0.5 [(launch "a-launch" "wash-b" 1)])]
                                          :model held :window window :seed 1})]
            (is (= {["a" "a1"] :human-held ["a" "a2"] :accepted} (codes r)))))
        (testing "a category selection claims every cue in the category"
          (let [held (holds/touch m [{:target :param :instance-id instance-id :param :level}]
                                  {:adapter :push-3 :session-id "push"} "gesture-1")
                by-category (assoc (ramp "a-swell" "wash" 1 2 0.9) :select {:categories [:colour] :pick "all"})
                r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [by-category])]
                                          :model held :window window :seed 1})]
            (is (= {["a" "a1"] :human-held} (codes r)))
            (is (= {["a" "a1"] :human-held}
                   (codes (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [by-category])]
                                                  :model m :lanes [{:cue-id :wash :owner :me}] :window window :seed 1}))))))
        (testing "an op whose resources are unknown here is refused under any hold or closed lane"
          (let [held (holds/touch m [{:target :param :instance-id instance-id :param :level}]
                                  {:adapter :push-3 :session-id "push"} "gesture-1")
                macro {:op "macro/run" :id "a-macro" :at {:bar 1} :macro-id :drop}]
            (is (= {["a" "a1"] :human-held}
                   (codes (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [macro])] :model held :window window :seed 1}))))
            (is (= {["a" "a1"] :human-held}
                   (codes (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [macro])] :model m
                                                  :lanes [{:category :movement :owner :me}] :window window :seed 1}))))
            (is (= {["a" "a1"] :accepted}
                   (codes (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [macro])] :model m :window window :seed 1}))))))
        (testing "lanes: the most restrictive lane touching a cue wins"
          (doseq [[lanes code] [[[{:category :colour :owner :me}] :human-held]
                                [[{:category :colour :owner :agent} {:cue-id :wash :owner :nobody}] :human-held]
                                [[{:category :colour :owner :agent}] :accepted]
                                [[{:category :movement :owner :me}] :accepted]]]
            (is (= {["a" "a1"] code}
                   (codes (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [(ramp "a-swell" "wash" 1 2 0.9)])]
                                                  :model m :lanes lanes :window window :seed 1})))
                (pr-str lanes))))
        (testing "a human's scheduled event is never displaced"
          (settle! rt (show/submit! rt :command {:op :schedule/post :source {:adapter :repl :session-id "human"}
                                                 :events [(setp "human-set" "wash" 2 0.1)]}))
          (let [r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 1.0 [(ramp "a-swell" "wash" 1 4 0.9)])]
                                          :model (model rt) :window window :seed 1})]
            (is (= {["a" "a1"] :human-scheduled} (codes r)))
            (is (= ["human-set"] (:conflicts (first (:decisions r)))))
            (is (empty? (:cancel r))))))
      (finally (show/stop! rt)))))

(deftest random-proposals-never-claim-a-held-or-kept-destination
  ;; A seeded generator of proposals, holds and lanes: no accepted event ever
  ;; touches what a performer holds or a lane closes.
  (let [rt (runtime)]
    (try
      (let [instance-id (:instance-id (settle! rt (show/submit! rt :command {:op :cue/launch :cue-id :wash :launch {:mode :persistent}
                                                                             :source {:adapter :repl :session-id "human"}})))
            base (model rt)
            cues ["wash" "wash-b" "wash-c"]
            rng (java.util.Random. 827)
            pick #(nth % (.nextInt rng (count %)))]
        (dotimes [_ 200]
          (let [hold? (.nextBoolean rng)
                m (if hold? (holds/touch base [{:target :param :instance-id instance-id :param :level}]
                                         {:adapter :repl :session-id "h"} "g")
                      base)
                lanes (vec (repeatedly (.nextInt rng 3) #(hash-map :owner (pick [:me :agent :nobody])
                                                                    (pick [:category :cue-id]) (pick [:colour :movement :wash-c]))))
                proposals (vec (for [s ["a" "b" "c"] k (range (inc (.nextInt rng 2)))]
                                 (proposal s (str s k) (.nextDouble rng)
                                           (vec (for [j (range (inc (.nextInt rng 3)))]
                                                  (let [cue (pick cues) bar (inc (.nextInt rng 4)) id (str s k "-" j)]
                                                    (case (.nextInt rng 3)
                                                      0 (ramp id cue bar (inc (.nextInt rng 3)) 0.5)
                                                      1 (setp id cue bar 0.5)
                                                      2 (launch id cue bar))))))))
                r (arbitration/arbitrate {:proposals proposals :model m :lanes lanes :window window :seed (.nextInt rng 1000)})
                closed (fn [cue] (let [cats ({"wash" #{:colour} "wash-b" #{:movement} "wash-c" #{}} cue)
                                       owners (set (for [{:keys [owner category cue-id]} lanes
                                                         :when (or (cats category) (= (keyword cue) cue-id))]
                                                     owner))]
                                   (or (owners :me) (owners :nobody))))]
            (doseq [e (:events r) :let [cue (first (get-in e [:select :ids]))]]
              (is (not (closed cue)) (str "lane " (pr-str lanes) " closes " cue))
              (when (and hold? (= cue "wash") (#{"param/set" "param/ramp"} (:op e)))
                (is false (str "held wash level was claimed by " (:id e)))))
            (is (= (count (distinct (map (juxt (comp :session-id :source) :proposal)
                                         (filter #(= :accepted (:code %)) (:decisions r)))))
                   (count (distinct (map (comp :session-id :source) (filter #(= :accepted (:code %)) (:decisions r))))))
                "at most one alternative per source"))))
      (finally (show/stop! rt)))))

(deftest an-agent-incumbent-needs-the-margin-and-is-safe-inside-the-lock-horizon
  (let [rt (runtime)]
    (try
      (let [ack (settle! rt (show/submit! rt :command {:op :schedule/post :source (src "old")
                                                       :events [(ramp "old-swell" "wash" 4 2 0.5)
                                                                (assoc (setp "old-soon" "wash-b" 0 0.4) :at {:bar 0 :beat 3})]}))
            _ (is (= :accepted (:status ack)) (pr-str ack))
            m (model rt)
            ledger {"old-swell" 0.5 "old-soon" 0.5}
            run (fn [confidence events]
                  (arbitration/arbitrate {:proposals [(proposal "new" "n1" confidence events)]
                                          :model m :window window :ledger ledger :seed 3}))]
        (testing "a newcomer within the margin leaves the incumbent"
          (let [r (run 0.6 [(ramp "new-swell" "wash" 4 2 0.9)])]
            (is (= {["new" "n1"] :incumbent} (codes r)))
            (is (= :margin (:why (first (:decisions r)))))
            (is (empty? (:cancel r)))))
        (testing "one that beats it by the margin replaces it"
          (let [r (run 0.8 [(ramp "new-swell" "wash" 4 2 0.9)])]
            (is (= {["new" "n1"] :accepted} (codes r)))
            (is (= ["old-swell"] (:cancel r)))
            (is (not (contains? (:ledger r) "old-swell")))
            (is (= 0.8 (get (:ledger r) "new-swell")))))
        (testing "nothing inside the lock horizon is replaced, whatever the score"
          (let [r (run 1.0 [(assoc (setp "new-soon" "wash-b" 0 0.9) :at {:bar 0 :beat 3})])]
            (is (= {["new" "n1"] :incumbent} (codes r)))
            (is (= :lock-horizon (:why (first (:decisions r)))))))
        (testing "below the floor"
          (is (= {["new" "n1"] :below-floor} (codes (run 0.1 [(launch "x" "wash-c" 6)]))))))
      (finally (show/stop! rt)))))

(deftest authoritative-ops-and-muted-sources-are-not-allowed
  (let [m (model (runtime))
        r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [{:op "master/set" :id "m" :at {:bar 1} :value 0.1}])
                                              (proposal "b" "b1" 0.9 [(launch "b" "wash" 1)])]
                                  :model m :window window :muted #{(src "b")} :seed 1})]
    (is (= {["a" "a1"] :not-allowed ["b" "b1"] :not-allowed} (codes r)))
    (is (empty? (:events r)))))

(deftest touching-spans-do-not-clash-and-id-less-events-enter-the-ledger
  (let [rt (runtime)]
    (try
      (let [m (model rt)
            r (arbitration/arbitrate {:proposals [(proposal "a" "a1" 0.9 [(ramp "a-swell" "wash" 1 2 0.9)])
                                                  (proposal "b" "b1" 0.8 [(dissoc (ramp nil "wash" 3 1 0.2) :id)])]
                                      :model m :window window :seed 1})]
        (is (= {["a" "a1"] :accepted ["b" "b1"] :accepted} (codes r))
            "a ramp ending on bar 3 and one starting there share only the boundary")
        (is (= {"a-swell" 0.9 "b1-0" 0.8} (:ledger r)))
        (is (= ["a-swell" "b1-0"] (sort (map :id (:events r)))))
        (testing "repeated proposal IDs from one source are kept apart"
          (let [r (arbitration/arbitrate {:proposals [(proposal "a" "p" 0.9 [(launch "x" "wash" 1)])
                                                      (proposal "a" "p" 0.8 [(launch "y" "wash-b" 1)])]
                                          :model m :window window :seed 1})]
            (is (= [:accepted :outranked] (map :code (:decisions r))))
            (is (= :one-per-source (:why (second (:decisions r))))))))
      (finally (show/stop! rt)))))

;; Palette claims and the critic -----------------------------------------------------

(def ^:private tint-effect
  {:id :tint :version 1 :category :light
   :params {:level {:type :number :default 1.0 :bounds [0.0 1.0]}
            :tint {:type :color :default [1.0 0.2 0.1]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- colour-runtime []
  (show/create-runtime
   {:model (control/new-show
            {:show-id :palette-test :transport {:playing? true :beat 0.0 :bpm 120.0}
             :registry {:effects {:wash effect :tint tint-effect}
                        :cues {:red {:id :red :effect-id :tint :version 1 :params {:tint [1.0 0.1 0.05]}}
                               :green {:id :green :effect-id :tint :version 1 :params {:tint [0.0 1.0 0.1]}}
                               :warm {:id :warm :effect-id :tint :version 1}
                               :wash {:id :wash :effect-id :wash :version 1}}}
             :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
    :sink {:send! (fn [_ _])} :workspace-options nil}))

(def ^:private reds {:colors [{:color [1.0 0.2 0.15] :weight 1} {:color [0.96 0.96 0.92] :weight 1}]})

(defn- palette-change [id at-bar colour]
  {:op "auto/configure" :id id :at {:bar at-bar} :request {:enabled? true :randomize {:palette [{:color colour :weight 1}]}}})

(deftest colours-are-predicted-from-literal-values-only
  (let [rt (colour-runtime) m (model rt)]
    (try
      (is (= {:colors [[1.0 0.1 0.05]] :unknown 0} (arbitration/predicted-colors m (launch "l" "red" 1))) "the cue's own params")
      (is (= {:colors [[1.0 0.2 0.1]] :unknown 0} (arbitration/predicted-colors m (launch "l" "warm" 1))) "the effect default")
      (is (= {:colors [[0.0 0.0 1.0]] :unknown 0}
             (arbitration/predicted-colors m (assoc (launch "l" "red" 1) :launch {:params {"tint" [0 0 1]}})))
          "launch params win, with string keys as a wire event has them")
      (is (= {:colors [] :unknown 1}
             (arbitration/predicted-colors m (assoc (launch "l" "red" 1) :launch {:params {:tint {:op :param :key :x}}})))
          "an expression is unknown")
      (is (= {:colors [] :unknown 0} (arbitration/predicted-colors m (launch "l" "wash" 1))) "no colour parameter, no colour")
      (is (= {:colors [[0.0 1.0 0.0]] :unknown 0}
             (arbitration/predicted-colors m {:op "param/set" :select {:ids ["red"]} :target "param" :param "tint" :value [0 1 0]})))
      (is (= {:colors [] :unknown 0} (arbitration/predicted-colors m (setp "s" "red" 1 0.5))) "a level is not a colour")
      (finally (show/stop! rt)))))

(deftest a-locked-palette-refuses-outside-and-unknown-colours-and-palette-changes
  (let [rt (colour-runtime) m (model rt)
        proposals [(proposal "a" "green" 0.9 [(launch "g" "green" 1)])
                   (proposal "b" "red" 0.5 [(launch "r" "red" 1)])
                   (proposal "c" "expr" 0.7 [(assoc (launch "e" "warm" 2) :launch {:params {:tint {:op :param :key :x}}})])
                   (proposal "d" "palette" 0.8 [(palette-change "p" 2 [0 0 1])])
                   (proposal "e" "mixed" 0.6 [(launch "w" "wash" 3) (assoc (launch "g2" "green" 3) :label "extra")]
                             [{:group "extra" :optional? true}])]
        input {:proposals proposals :model m :window window :seed 3}]
    (try
      (testing "unlocked, colours only score"
        (is (= {["a" "green"] :accepted ["b" "red"] :accepted ["c" "expr"] :accepted ["d" "palette"] :accepted ["e" "mixed"] :accepted}
               (codes (arbitration/arbitrate (assoc input :palette reds))))))
      (testing "locked"
        (let [result (arbitration/arbitrate (assoc input :palette (assoc reds :locked? true)))
              by-id (into {} (map (juxt :proposal identity)) (:decisions result))]
          (is (= {["a" "green"] :palette-clash ["b" "red"] :accepted ["c" "expr"] :palette-clash
                  ["d" "palette"] :palette-clash ["e" "mixed"] :accepted}
                 (codes result)))
          (is (= :outside-palette (:why (by-id "green"))))
          (is (= :unknown-colour (:why (by-id "expr"))))
          (is (= :palette-change (:why (by-id "palette"))))
          (is (= ["g2"] (:trimmed (by-id "mixed"))) "an optional event outside the palette is trimmed")
          (is (= ["r" "w"] (sort (map :id (:events result)))))
          (is (= result (arbitration/arbitrate (assoc input :palette (assoc reds :locked? true)))))))
      (testing "a wider tolerance takes green"
        (is (= :accepted (get (codes (arbitration/arbitrate (assoc input :palette (assoc reds :locked? true :tolerance-deg 120.0))))
                              ["a" "green"]))))
      (finally (show/stop! rt)))))

(deftest two-palette-changes-in-one-window-conflict
  (let [rt (colour-runtime) m (model rt)
        result (arbitration/arbitrate {:proposals [(proposal "a" "blue" 0.8 [(palette-change "p1" 2 [0 0 1])])
                                                   (proposal "b" "green" 0.6 [(palette-change "p2" 5 [0 1 0])])]
                                       :model m :window window :seed 1})]
    (try
      (is (= {["a" "blue"] :accepted ["b" "green"] :outranked} (codes result)))
      (is (= ["blue"] (:conflicts (some #(when (= "green" (:proposal %)) %) (:decisions result)))))
      (testing "the accepted change posts through the real owner"
        (let [ack (settle! rt (show/submit! rt :command {:op :schedule/post :events (:events result)
                                                         :source {:adapter :agent :session-id "orchestrator"}}))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (testing "and, once scheduled, holds the palette against a later change"
            (let [late (arbitration/arbitrate {:proposals [(proposal "c" "red" 0.5 [(palette-change "p3" 6 [1 0 0])])]
                                               :model (model rt) :window window :seed 1})]
              (is (= {["c" "red"] :incumbent} (codes late)))))))
      (testing "auto requests that stop auto or name no palette set none"
        (is (not (arbitration/palette-event? (update (palette-change "x" 2 [0 0 1]) :request dissoc :enabled?))))
        (is (not (arbitration/palette-event? {:op "auto/configure" :request {:enabled? true}})))
        (is (arbitration/palette-event? {:op "auto/configure"
                                         :request {:enabled? true :sections [{:config {:randomize {:palette [{:color [0 0 1]}]}}}]}})))
      (finally (show/stop! rt)))))

(deftest the-critic-scores-confidence-palette-novelty-and-cost
  (let [rt (colour-runtime) m (model rt)
        score (arbitration/critic reds)
        [red-score red-reasons] (score m (proposal "a" "red" 0.5 [(launch "r" "red" 1)]))
        [green-score green-reasons] (score m (proposal "a" "green" 0.5 [(launch "g" "green" 1)]))
        [_ empty-reasons] (score m (proposal "a" "none" 0.5 []))]
    (try
      (is (= [[:confidence 0.5] [:palette 1.0] [:novelty 1.0] [:cost 0.9375]] red-reasons))
      (is (= [:confidence :palette :novelty :cost] (map first green-reasons)))
      (is (= 0.0 (second (second green-reasons))) "green is outside the reds")
      (is (< green-score red-score))
      (is (= [[:confidence 0.5] [:palette 1.0] [:novelty 0.5] [:cost 1.0]] empty-reasons))
      (is (= [red-score red-reasons] (score m (proposal "a" "red" 0.5 [(launch "r" "red" 1)]))) "deterministic")
      (testing "as the arbitration score, a proposal outside the palette can fall under the floor"
        (let [result (arbitration/arbitrate {:proposals [(proposal "a" "green" 0.0 [(launch "g" "green" 1)])]
                                             :model m :window window :seed 1 :options {:score score}})]
          ;; 0.4·0 + 0.3·0 + 0.2·1 + 0.1·0.9375 = 0.294 is over the 0.25 floor; raise it.
          (is (= :accepted (get (codes result) ["a" "green"])))
          (is (= :below-floor (get (codes (arbitration/arbitrate {:proposals [(proposal "a" "green" 0.0 [(launch "g" "green" 1)])]
                                                                  :model m :window window :seed 1
                                                                  :options {:score score :floor 0.3}}))
                                   ["a" "green"])))))
      (finally (show/stop! rt)))))
