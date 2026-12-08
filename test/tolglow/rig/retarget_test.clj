(ns tolglow.rig.retarget-test
  "Retargeting recorded agent decisions onto reference rigs (#858). The #670
  club rehearsal's agent decisions, made on the 2023 gig rig, are retargeted
  onto each reference rig and replayed through the real show owner with
  captured output. What cannot be carried stays dark, in the same turns the
  source gave it; every refused or held item is listed with its reason; the
  record carries no fixture ID, address or position."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.automation.policy :as policy]
            [tolglow.event-subscribers :as events]
            [tolglow.registry :as registry]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.agent-script :as script]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.rehearsal.retarget :as rr]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.retarget :as retarget]
            [tolglow.rig.roles :as roles]
            [tolglow.show :as show]
            [tolglow.showcase.rig :as showcase-rig]))

(def club (passage/club 670))

(def records (delay (into {} (map (fn [id] [id (rr/record club id)])) reference/classes)))

(def source-take (delay (rehearsal/run-take club)))

(defn- auto [decision & more]
  (merge {:kind :call :decision (str "rehearsal:club:" (name decision)) :call "auto" :tool "configure_auto"}
         (apply hash-map more)))

(def expected-report
  "Everything the club take cannot carry from the gig rig, with its reason.
  The movers' cues use five of the six heads, the accent and kick every
  other wash and the spot one named head: no role on the gig rig is exactly
  those fixtures, so they are held dark, not guessed. The breakdown's
  :max-lit 6 never lets the ten-wash look in on the source, so it is held
  dark there too, although the target's four pars would fit."
  (let [held (fn [id heads overlaps] {:kind :cue :id id :reason :no-matching-role :heads heads :overlaps overlaps :held :dark})
        movers [:floor.beam :front.beam :set.beam]]
    [(held :accent 4 [:front.wash]) (held :head-glow 5 movers) (held :kick-hit 4 [:front.wash])
     (held :snare-hit 5 movers) (held :spot 1 [:floor.beam]) (held :sweep 5 movers)
     (auto :groove :reason :slot-held-dark :cues [:sweep :head-glow :accent :spot])
     (auto :groove :section :drive :reason :slot-held-dark :cues [:sweep :head-glow :accent])
     (auto :groove :section :lift :reason :slot-held-dark :cues [:head-glow])
     (auto :breakdown :reason :slot-held-dark :cues [:sweep :head-glow])
     (auto :breakdown :reason :exceeds-max-lit-on-source :max-lit 6 :cues [:wash-color])
     (auto :breakdown :reason :all-slots-dark)
     (auto :return :reason :slot-held-dark :cues [:sweep :head-glow :accent :spot])
     (auto :return :section :drive :reason :slot-held-dark :cues [:sweep :head-glow :accent])
     (auto :quiet :reason :slot-held-dark :cues [:spot :sweep])
     (auto :quiet :reason :all-slots-dark)]))

(def dark-ids
  [:accent :chorus-wash-held-dark :head-glow :kick-hit :snare-hit :spot :strobe-hit-held-dark :sweep
   :verse-wash-held-dark :wash-color-held-dark])

(defn- scopes [record]
  (for [d (:decisions record) c (:calls d)
        s (cons (get-in c [:arguments :configuration :scope])
                (map #(get-in % [:config :scope]) (get-in c [:arguments :configuration :sections])))]
    [(:id d) (:cue-ids s)]))

(deftest the-club-take-retargets-onto-every-reference-rig-with-every-refusal-listed
  (doseq [[id record] @records]
    (testing (name id)
      (is (= "tolglow-retarget/1" (:schema record)))
      (is (= {:roles :proposed :class :movers-pars} (:source record))
          "the gig rig has no declared roles yet, so the record says it used a proposal")
      (is (= {:class id :reference id} (:target record)))
      (is (= {:used [:front.wash] :absent []} (:roles record)))
      (let [cues (get-in record [:definitions :cues])
            effects (into {} (map (juxt :id identity)) (get-in record [:definitions :effects]))]
        (is (= [:chorus-wash :strobe-hit :verse-wash :wash-color] (mapv :id (filter :selector cues))))
        (is (every? #(= {:group-id :front.wash} (:selector %)) (filter :selector cues)))
        (is (= dark-ids (get-in record [:definitions :dark])))
        (is (every? #(= [] (:targets (effects (:effect-id %)))) (remove :selector cues))
            "a dark slot writes to no head")
        (is (= [:movement] (:categories (effects (:effect-id (some #(when (= :sweep (:id %)) %) cues)))))
            "a dark slot keeps its categories, so category filters choose as on the source")
        (is (not-any? :targets (map effects [:chorus-wash :strobe-hit :verse-wash :wash-color]))))
      (is (= expected-report (:report record)))
      (testing "every turn the source gave a cue is kept; only the breakdown's wash look is held dark"
        (is (= [["rehearsal:club:groove" [:wash-color :sweep :head-glow :accent :spot :strobe-hit]]
                ["rehearsal:club:groove" [:wash-color :sweep :head-glow :accent]]
                ["rehearsal:club:groove" [:wash-color :head-glow]]
                ["rehearsal:club:breakdown" [:wash-color-held-dark :sweep :head-glow]]
                ["rehearsal:club:return" [:wash-color :sweep :head-glow :accent :spot :strobe-hit]]
                ["rehearsal:club:return" [:wash-color :sweep :head-glow :accent]]
                ["rehearsal:club:return" [:strobe-hit]]
                ["rehearsal:club:quiet" [:spot :sweep]]]
               (scopes record)))
        (is (= [1 1 1 1] (mapv (comp count :calls) (:decisions record))))))))

(defn- identifiers [rig]
  (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?) (map name)) (:fixtures rig)))

(defn- positions [rig] (into #{} (comp (keep :position) (map #(mapv double %))) (:fixtures rig)))

(defn- assert-private [record source]
  (let [read-back (edn/read-string (pr-str record))
        values (tree-seq coll? seq read-back)
        forbidden (into (identifiers (:rig source)) (mapcat (comp identifiers reference/rig)) reference/classes)
        places (positions (:rig source))]
    (is (= record read-back) "plain EDN")
    (is (empty? (filter #(and (or (keyword? %) (string? %)) (forbidden (name %))) values))
        "no fixture, head or pixel layout ID of either rig")
    (is (not-any? #{:address :universe :position :channels :rotation-deg :spatial-volume} values)
        "no patch or geometry keys")
    (is (not-any? #(and (vector? %) (= 3 (count %)) (every? number? %) (places (mapv double %))) values)
        "no source position")))

(deftest a-retargeted-record-holds-no-fixture-id-address-or-position
  (doseq [[id record] @records]
    (testing (name id) (assert-private record (rr/source-model club)))))

(def orb-position [2.5 1.7 -3.25])

(defn- with-volume-cue
  "The club show with a spatial volume cue spawned through the show owner."
  []
  (let [rt (show/create-runtime {:model (rr/source-model club) :workspace-options nil})]
    (try
      (show/tick! rt 0.0)
      (let [reply (show/submit! rt :spatial-cue
                                {:op :spawn :id :orb :page-id :main :cell [2 1]
                                 :volume {:shape :ball :position orb-position :velocity [0 0 0] :gravity [0 0 0]
                                          :radius 0.5 :restitution 0.75 :selection #{:position}
                                          :falloff {:inner-m 0.5 :outer-m 0.5 :curve :linear}}
                                 :paint {:red 1.0 :blue 0.0}})]
        (show/tick! rt 25.0)
        (is (= :accepted (:status (deref reply 5000 nil))))
        (:model @(:state rt)))
      (finally (show/stop! rt)))))

(deftest a-spatial-volume-cue-is-refused-and-its-position-never-leaves
  (let [source (with-volume-cue)
        decisions (conj (rr/decisions club)
                        {:id "orb" :calls [{:id "o" :name "launch_cue" :arguments {:cue-id :orb}}
                                           {:id "p" :name "schedule_events"
                                            :arguments {:events [{:id "e1" :op "param/set" :cue-id "wash-color"
                                                                  :param "where" :value orb-position :at {:bar 2}}]}}]})
        record (retarget/retarget source :pars decisions)
        text (pr-str record)]
    (is (= orb-position (get-in source [:registry :effects :orb :params :position :default])))
    (is (= {:kind :cue :id :orb :reason :world-space :detail "a spatial volume placed in source metres" :held :dark}
           (some #(when (= :orb (:id %)) %) (:report record))))
    (is (not (re-find #"3\.25" text)) "the volume's position is not in the record")
    (is (= [:world-space "p"] ((juxt :reason :call) (last (:report record))))
        "a call that names a source position is refused")
    (assert-private record source)))

(deftest a-cue-named-like-a-target-fixture-still-retargets
  (let [source (-> (rr/source-model club)
                   (update :registry registry/publish :effects {:id :strip :version 1 :categories [:strip]
                                                                :targets (:front.wash (:groups (roles/role-map (:rig (rr/source-model club)))))
                                                                :outputs {:dimmer 0.5}})
                   (update :registry registry/publish :cues {:id :strip :effect-id :strip}))
        record (retarget/retarget source :pars-strip (conj (rr/decisions club)
                                                           {:id "s" :calls [{:id "l" :name "launch_cue" :arguments {:cue-id :strip}}]}))]
    (is (some #(= :strip (:id %)) (get-in record [:definitions :cues])) "a cue may share a target fixture's name")
    (is (= [{:id "l" :name "launch_cue" :arguments {:cue-id :strip}}] (:calls (last (:decisions record)))))))

(deftest retargeting-the-same-take-twice-gives-identical-records
  (doseq [id reference/classes]
    (let [again (rr/record club id)]
      (is (= (get @records id) again))
      (is (= (:digest (get @records id)) (:digest again)))))
  (is (apply distinct? (map :digest (vals @records))) "each target is its own record"))

(defn- section-of [take beat]
  (:music (first (filter #(>= (:beat %) beat) (:frames take)))))

(defn- launches [take cue-id]
  (frequencies (keep #(when (= cue-id (:cue-id %)) (section-of take (:started-at-beat %))) (:auto-launches take))))

(deftest a-retargeted-take-replays-through-the-show-owner-with-identical-output
  (doseq [id reference/classes]
    (testing (name id)
      (let [a (rr/run-take club id)
            b (rr/run-take club id)
            front (set (roles/members (reference/rig id) :front.wash))
            source-front (set (:front.wash (:groups (roles/role-map (:rig (rr/source-model club))))))
            lit-in (fn [section] (filter #(and (= section (:music %)) (seq (:lit %))) (:frames a)))]
        (is (= {} (:status a)))
        (is (= [:accepted :accepted :accepted :accepted]
               (keep #(get-in % [:receipts "configure_auto" :status]) (:agent a)))
            "every change, the quiet one included, is accepted by the target show")
        (is (every? front (mapcat :lit (:frames a))) "only the front washes ever light")
        (testing "the carried wash look plays in exactly the turns the source gave it"
          (is (= (launches @source-take :wash-color) (launches a :wash-color)))
          (is (= {:groove 37 :return 35} (launches a :wash-color)))
          (is (nil? (get (launches a :wash-color) :breakdown)) "never in the breakdown, as on the source"))
        (testing "a dropped cue's turns stay dark instead of passing to the carried cues"
          (is (empty? (lit-in :breakdown)))
          (is (empty? (lit-in :quiet)) "the quiet section stays dark")
          (is (seq (lit-in :groove)))
          (is (some #(empty? (:lit %)) (filter #(= :groove (:music %)) (:frames a)))
              "the groove has dark frames where only the movers lit on the source"))
        (testing "the target lights only when the source lit its front washes on that frame"
          (is (= (count (:frames @source-take)) (count (:frames a))))
          (is (every? (fn [[s t]] (or (empty? (:lit t)) (some source-front (:lit s))))
                      (map vector (:frames @source-take) (:frames a)))))
        (is (= (rr/output-digest a) (rr/output-digest b)))
        (is (= (mapv #(dissoc % :t) (:frames a)) (mapv #(dissoc % :t) (:frames b))))))))

(deftest a-section-with-an-inherited-scope-respects-its-source-lit-limit
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 4}]})
        source (rr/source-model p)
        ctx (retarget/prepare source :pars)
        configuration {:enabled? true :seed 670 :scope {:cue-ids [:wash-color]} :max-lit 10
                       :interval {:beats 1} :launch {:mode :timed :duration {:beats 1}}
                       :sections [{:id :wide :length {:bars 1} :max-run 1 :transition :cut}
                                  {:id :tight :length {:bars 1} :max-run 1 :transition :cut
                                   :config {:max-lit 6}}]}
        configure #(assoc-in % [:calls 0 :arguments :configuration] configuration)
        {:keys [decision report]} (retarget/retarget-decision ctx source (configure (first (rr/decisions p))))
        settings (get-in decision [:calls 0 :arguments :configuration])
        source-take (rehearsal/run-take p {:decide configure})
        target-take (rehearsal/run-take p {:model (assoc (retarget/target-model ctx) :transport (:transport source))
                                           :decide #(retarget/retarget-suggestion ctx source (configure %))})
        target-front (set (roles/members (reference/rig :pars) :front.wash))]
    (is (= {:cue-ids [:wash-color]} (:scope settings)))
    (is (nil? (get-in settings [:sections 0 :config :scope])))
    (is (= {:max-lit 6 :scope {:cue-ids [:wash-color-held-dark]}}
           (get-in settings [:sections 1 :config])))
    (is (= [(auto :groove :section :tight :reason :exceeds-max-lit-on-source :max-lit 6 :cues [:wash-color])]
           report))
    (doseq [take [source-take target-take]]
      (is (= {} (:status take)))
      (is (= [:accepted] (mapv #(get-in % [:receipts "configure_auto" :status]) (:agent take))))
      (let [tight (filter #(= :tight (:auto-section %)) (:frames take))]
        (is (seq tight))
        (is (empty? (mapcat :lit tight)))))
    (is (some #(and (= :wide (:auto-section %)) (= 10 (count (:lit %)))) (:frames source-take)))
    (is (= 4 (count target-front)))
    (is (some #(and (= :wide (:auto-section %)) (= target-front (:lit %))) (:frames target-take)))
    (is (some #(= :wash-color-held-dark (:cue-id %)) (:auto-launches target-take)))))

(deftest a-section-can-widen-or-remove-the-inherited-scope-limit
  (let [source (rr/source-model club)
        ctx (retarget/prepare source :pars)
        configuration {:enabled? true :scope {:cue-ids [:wash-color]} :max-lit 6
                       :sections [{:id :same :length {:bars 1} :config {:max-lit 6}}
                                  {:id :wider :length {:bars 1} :config {:max-lit 10}}
                                  {:id :uncapped :length {:bars 1} :config {:max-lit nil}}]}
        suggestion (assoc-in (first (rr/decisions club)) [:calls 0 :arguments :configuration] configuration)
        {:keys [decision report]} (retarget/retarget-decision ctx source suggestion)
        settings (get-in decision [:calls 0 :arguments :configuration])]
    (is (= {:cue-ids [:wash-color-held-dark]} (:scope settings)))
    (is (= [{:max-lit 6}
            {:max-lit 10 :scope {:cue-ids [:wash-color]}}
            {:max-lit nil :scope {:cue-ids [:wash-color]}}]
           (mapv :config (:sections settings))))
    (is (= [(auto :groove :reason :exceeds-max-lit-on-source :max-lit 6 :cues [:wash-color])]
           report))))

(defn- with-global-wash [model selector]
  (-> model
      (update :registry registry/publish :effects {:id :global-wash :version 1
                                                  :params {:level {:type :number :default 1.0 :bounds [0 1]}}
                                                  :outputs {:dimmer {:op :param :key :level} :color [1.0 1.0 1.0]}})
      (update :registry registry/publish :cues (cond-> {:id :global-wash :effect-id :global-wash
                                                       :params {:level 0.0} :saved-params {:level 1.0}}
                                                selector (assoc :selector selector)))))

(defn- captured-replays [p source configuration]
  (let [ctx (retarget/prepare source :pars)
        model (assoc (retarget/target-model ctx) :transport (:transport source))
        configure #(assoc-in % [:calls 0 :arguments :configuration] configuration)
        source-replay #(rehearsal/run-take p {:model source :decide configure})
        target-replay #(rehearsal/run-take p {:model model :decide (comp (partial retarget/retarget-suggestion ctx source)
                                                                      configure)})
        record #(retarget/retarget source :pars (mapv configure (rr/decisions p)))]
    {:source (source-replay) :target (target-replay) :record (record)
     :repeat-target target-replay :repeat-record record}))

(defn- captured-max-lit [frames]
  (reduce max 0 (map (comp count :lit) frames)))

(defn- pars-with-motion-only-head [p]
  (-> (reference/model :pars)
      (assoc :transport (:transport (rr/source-model p)))
      (update-in [:rig :fixtures] conj {:id :motion-only :universe 1 :address 500
                                        :channels {:pan 1}})))

(deftest patch-wide-cues-inherit-the-source-lit-limit
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 2}]})
        settings {:enabled? true :seed 670 :scope {:cue-ids [:global-wash]}
                  :interval {:beats 1} :launch {:mode :timed :duration {:beats 1}}}
        sections [{:id :wide :length {:bars 1} :max-run 1 :transition :cut}
                  {:id :tight :length {:bars 1} :max-run 1 :transition :cut :config {:max-lit 6}}]]
    (doseq [[selector wide-limit] [[:all 32] [nil nil]]]
      (testing (if selector "explicit :all under a wider cap" "implicit patch-wide selection without a cap")
        (let [source (with-global-wash (rr/source-model p) selector)
              configuration (cond-> (assoc settings :sections sections) wide-limit (assoc :max-lit wide-limit))
              {:keys [record target repeat-target repeat-record] source-take :source}
              (captured-replays p source configuration)
              section-lit (fn [take id] (captured-max-lit (filter #(= id (:auto-section %)) (:frames take))))]
          (doseq [take [source-take target]]
            (is (= {} (:status take)))
            (is (= [:accepted] (mapv #(get-in % [:receipts "configure_auto" :status]) (:agent take))))
            (is (some #(= :tight (:auto-section %)) (:frames take)))
            (is (= 0 (section-lit take :tight))))
          (is (< 6 (section-lit source-take :wide)))
          (is (= 6 (section-lit target :wide)))
          (is (some #(= :global-wash-held-dark (:cue-id %)) (:auto-launches target)))
          (is (= [(auto :groove :section :tight :reason :exceeds-max-lit-on-source :max-lit 6 :cues [:global-wash])]
                 (filterv #(= :exceeds-max-lit-on-source (:reason %)) (:report record))))
          (is (= {:cue-ids [:global-wash-held-dark]}
                 (get-in record [:decisions 0 :calls 0 :arguments :configuration :sections 1 :config :scope])))
          (assert-private record source)
          (is (= record (repeat-record)))
          (is (= (rr/output-digest target) (rr/output-digest (repeat-target)))))))))

(deftest a-patch-wide-cap-counts-source-emitters
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 2}]})
        source (with-global-wash (pars-with-motion-only-head p) :all)
        configuration {:enabled? true :seed 670 :scope {:cue-ids [:global-wash]} :max-lit 6
                       :interval {:beats 1} :launch {:mode :timed :duration {:beats 1}}}
        {:keys [record target] source-take :source} (captured-replays p source configuration)]
    (is (= 7 (count (get-in source [:rig :fixtures]))))
    (doseq [take [source-take target]]
      (is (= {} (:status take)))
      (is (= 6 (captured-max-lit (:frames take)))))
    (is (empty? (:report record)))))

(deftest a-patch-wide-cap-uses-fixed-section-launch-parameters
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 2}]})
        source (with-global-wash (rr/source-model p) :all)
        configuration {:enabled? true :seed 670 :scope {:cue-ids [:global-wash]} :max-lit 6
                       :interval {:beats 1} :launch {:mode :timed :duration {:beats 1} :params {:level 0.0}}
                       :sections [{:id :black :length {:bars 1} :max-run 1 :transition :cut}
                                  {:id :bright :length {:bars 1} :max-run 1 :transition :cut
                                   :config {:launch {:params {:level 1.0}}}}]}
        {:keys [record target] source-take :source} (captured-replays p source configuration)]
    (doseq [take [source-take target]]
      (is (= {} (:status take)))
      (is (= 0 (captured-max-lit (:frames take)))))
    (is (= {:cue-ids [:global-wash]}
           (get-in record [:decisions 0 :calls 0 :arguments :configuration :scope])))
    (is (= {:cue-ids [:global-wash-held-dark]}
           (get-in record [:decisions 0 :calls 0 :arguments :configuration :sections 1 :config :scope])))
    (is (= [(auto :groove :section :bright :reason :exceeds-max-lit-on-source :max-lit 6 :cues [:global-wash])]
           (filterv #(= :exceeds-max-lit-on-source (:reason %)) (:report record))))))

(deftest a-refused-patch-wide-source-launch-stays-dark-under-a-cap
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 2}]})
        source (with-global-wash (pars-with-motion-only-head p) :all)
        effect (get-in source [:registry :effects :global-wash])
        ;; A source fixture is explicitly named for the color write, so the
        ;; source refuses the launch. The lifted cue loses the effect targets.
        source (update source :registry registry/publish :effects
                       (assoc effect :version 2 :targets [:motion-only]))
        configuration {:enabled? true :seed 670 :scope {:cue-ids [:global-wash]} :max-lit 6
                       :interval {:beats 1} :launch {:mode :timed :duration {:beats 1}}}
        {:keys [record target] source-take :source} (captured-replays p source configuration)]
    (doseq [take [source-take target]]
      (is (= {} (:status take)))
      (is (= [:accepted] (mapv #(get-in % [:receipts "configure_auto" :status]) (:agent take))))
      (is (= 0 (captured-max-lit (:frames take)))))
    (is (empty? (:auto-launches source-take)))
    (is (= #{:global-wash-held-dark} (set (map :cue-id (:auto-launches target)))))
    (is (= [(auto :groove :reason :source-lit-count-unavailable :max-lit 6 :cues [:global-wash])
            (auto :groove :reason :all-slots-dark)]
           (:report record)))
    (assert-private record source)))

(defn- captured-choices [take]
  (mapv #(select-keys % [:cue-id :params :started-at-beat]) (:auto-launches take)))

(defn- captured-source-model [p rig]
  (assoc (reference/model rig) :transport (:transport (rr/source-model p))))

(defn- eight-par-source [p]
  (-> (captured-source-model p :pars-strip)
      (update :rig dissoc :pixel-layouts)
      (update-in [:rig :fixtures] #(filterv (complement roles/pixel-head?) %))
      (update-in [:rig :roles :assignment] dissoc :back.pixel)
      (with-global-wash :all)))

(deftest captured-replay-distinguishes-auto-decisions-on-the-same-frame
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 1}]})
        ;; Two mood changes on one bar line: past the default agent limit (#831).
        limits #(assoc-in % [:settings :agent-event-limits :moods-per-bar] 2)
        source (limits (update (eight-par-source p) :registry registry/publish :effects
                               {:id :unpublished-look :version 1 :outputs {:dimmer 0.1}}))
        target (limits (assoc-in (captured-source-model p :pars) [:event-subscribers :next-run] 20))
        config {:enabled? true :scope {:cue-ids [:global-wash]} :interval {:beats 1}
                :launch {:mode :timed :duration {:beats 1} :params {:level 0.75}}}
        event (fn [cap] {:op "auto/configure" :at {:bar 0} :request (assoc config :max-lit cap)})
        ;; This effect has no portable cue. Its removal must not renumber the
        ;; two source events that used scheduler-generated IDs.
        uncarried {:op "effect/launch" :effect-id :unpublished-look :at {:bar 2}}
        decide #(assoc % :calls [{:id "configure" :name "schedule_events"
                                  :arguments {:events [uncarried (event 6) (event 8)]}}])
        take (rr/run-captured-take p target {:model source :decide decide})
        fired (fn [rig] (mapv :event-id (filter #(= :fired (:status %)) (get-in take [rig :schedule :recent]))))
        at-zero (fn [rig] (filterv #(zero? (:time-ms %)) (get-in take [rig :auto-launches])))]
    (is (= {} (get-in take [:source :status]) (get-in take [:target :status])))
    (is (= (fired :source) (fired :target)))
    (is (= ["1" "2"] (mapv #(str (last %)) (fired :source))))
    (doseq [rig [:source :target]]
      (is (= [:global-wash] (mapv :cue-id (at-zero rig)))))
    (is (not= (mapv :session (at-zero :source)) (mapv :session (at-zero :target))))
    (doseq [rig [:source :target]
            :let [turns (filterv #(zero? (peek (:key %))) (get-in take [rig :auto-turns]))]]
      (is (= [[] [{:cue-id :global-wash :params {:level 0.75}}]] (mapv :launches turns))))
    (is (= (captured-choices (:source take)) (captured-choices (:target take))))))

(deftest captured-replay-carries-startup-auto-before-agent-configuration
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 1}]})
        config {:scope {:cue-ids [:global-wash]} :interval {:beats 16}
                :launch {:mode :persistent :params {:level 0.75}}}
        source (-> (eight-par-source p)
                   (assoc :auto {:enabled? true :config config :state (policy/initial-state 7 0.0 "source-start")}))
        target (-> (captured-source-model p :pars) (with-global-wash :all)
                   (assoc :auto {:enabled? true :config (assoc config :max-lit 1)
                                 :state (policy/initial-state 8 0.0 "target-start")}))
        take (rr/run-captured-take p target {:model source :decide #(assoc % :calls [])})
        launches (fn [rig] (mapv (juxt (comp double :time-ms) :cue-id #(get-in % [:params :level]))
                                 (get-in take [rig :auto-launches])))]
    (is (= {} (get-in take [:source :status]) (get-in take [:target :status])))
    (is (= [[0.0 :global-wash 0.75]] (launches :source) (launches :target)))
    (is (= 8 (captured-max-lit (get-in take [:source :frames]))))
    (is (= 6 (captured-max-lit (get-in take [:target :frames]))))))

(deftest captured-immediate-auto-decisions-ignore-destination-model-revision
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 1}]})
        source (eight-par-source p)
        target (assoc (captured-source-model p :pars) :revision 85)
        config {:enabled? true :scope {:cue-ids [:global-wash]} :interval {:beats 16}
                :launch {:mode :persistent :params {:level 0.6}}}
        decide #(assoc % :calls [{:id "immediate" :name "configure_auto" :arguments {:configuration config}}])
        take (rr/run-captured-take p target {:model source :decide decide})]
    (is (= {} (get-in take [:source :status]) (get-in take [:target :status])))
    (is (= 1 (count (get-in take [:source :auto-launches])) (count (get-in take [:target :auto-launches]))))
    (is (not= (get-in take [:source :auto-launches 0 :session]) (get-in take [:target :auto-launches 0 :session])))
    (is (= (get-in take [:source :auto-turns]) (get-in take [:target :auto-turns])))))

(deftest captured-replay-launches-the-carried-cue-when-the-destination-name-is-taken
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 1}]})
        source (with-global-wash (captured-source-model p :pars) :all)
        destination (-> (captured-source-model p :pars)
                        (update :registry registry/publish :effects
                                {:id :venue-black :version 1 :outputs {:dimmer 0.0}})
                        (update :registry registry/publish :cues
                                {:id :global-wash :effect-id :venue-black}))
        config {:enabled? true :scope {:cue-ids [:global-wash]} :interval {:beats 1}
                :launch {:mode :timed :duration {:beats 1} :params {:level 0.75}}}
        take (rr/run-captured-take p destination
                                   {:model source :decide #(assoc-in % [:calls 0 :arguments :configuration] config)})
        launches #(get-in take [% :auto-launches])
        values #(mapv (fn [launch] (select-keys launch [:started-at-beat :params])) (launches %))]
    (is (= {} (get-in take [:source :status]) (get-in take [:target :status])))
    (is (seq (launches :source)))
    (is (= #{:global-wash-retarget} (set (map :cue-id (launches :target)))))
    (is (= (values :source) (values :target)))
    (is (= 6 (captured-max-lit (get-in take [:target :frames]))))))

(deftest captured-replay-preserves-combined-source-admission
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 2}]})
        show-model (fn [rig]
                     (reduce (fn [model [id role color]]
                               (-> model
                                   (update :registry registry/publish :effects
                                           {:id id :version 1 :outputs {:dimmer 1.0 :color color}})
                                   (update :registry registry/publish :cues
                                           {:id id :effect-id id :selector {:group-id role}})))
                             (captured-source-model p rig)
                             [[:front-look :front.wash [1.0 0.0 0.0]]
                              [:back-look :back.wash [0.0 1.0 0.0]]]))
        settings {:enabled? true :seed 670 :count 2 :scope {:cue-ids [:front-look :back-look]}
                  :interval {:beats 1} :launch {:mode :timed :duration {:beats 1}}}]
    (doseq [[source-rig target-rig cap source-lit target-lit launches]
            [[:pars-strip :pars 6 4 4 9] [:pars-strip :pars 8 8 6 18] [:pars :pars-strip 6 6 0 0]]]
      (testing (pr-str [source-rig target-rig cap])
        (let [decisions (volatile! 0)
              configure (fn [suggestion]
                          (vswap! decisions inc)
                          (assoc-in suggestion [:calls 0 :arguments :configuration] (assoc settings :max-lit cap)))
              {:keys [source target]} (rr/run-captured-take p target-rig
                                                          {:model (show-model source-rig) :decide configure})]
          (is (= 1 @decisions) "the source suggestion is reused on the target")
          (is (= {} (:status source) (:status target)))
          (is (= source-lit (captured-max-lit (:frames source))))
          (is (= target-lit (captured-max-lit (:frames target))))
          (is (= launches (count (:auto-launches target))))
          (if (pos? launches)
            (is (= (captured-choices source) (captured-choices target)))
            (is (= 18 (count (:auto-launches source))) "the target still enforces its own cap")))))))

(deftest captured-replay-reuses-seeded-launch-values-and-dark-turns
  (let [p (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 2}]})
        model (-> (captured-source-model p :pars-strip)
                  (update :registry registry/publish :effects
                          {:id :patch-look :version 1 :params {:color {:type :color :default [0.0 0.0 0.0]}}
                           :outputs {:dimmer 1.0 :color {:op :param :key :color}}})
                  (update :registry registry/publish :cues {:id :patch-look :effect-id :patch-look :selector :all}))
        settings {:enabled? true :seed 670 :scope {:cue-ids [:patch-look]} :max-lit 6
                  :interval {:beats 1} :launch {:mode :timed :duration {:beats 1}}}
        palette {:palette [{:color [0.0 0.0 0.0]} {:color [1.0 1.0 1.0]}]}]
    (doseq [[configuration expected-beats]
            [[(assoc settings :randomize palette) [0.0 3.0 5.0 7.0 8.0]] [settings (mapv double (range 9))]]]
      (let [configure #(assoc-in % [:calls 0 :arguments :configuration] configuration)
            replay #(rr/run-captured-take p :pars {:model model :decide configure})
            {:keys [source target]} (replay)
            repeated (replay)]
        (is (= {} (:status source) (:status target)))
        (is (= expected-beats (mapv :started-at-beat (:auto-launches source))))
        (is (= (captured-choices source) (captured-choices target) (captured-choices (:target repeated))))
        (is (= 0 (captured-max-lit (:frames source)) (captured-max-lit (:frames target))))
        (is (= (rr/output-digest target) (rr/output-digest (:target repeated))))))))

(deftest captured-replay-distinguishes-section-occurrences-with-the-same-name
  (is (= [] (script/anchor-events {:sections []})))
  (doseq [section-ids [[:groove :groove] [:first/groove :second/groove]]]
    (let [p (passage/club 670 {:bpm 120 :sections (mapv #(hash-map :id % :kind :groove :bars 1) section-ids)})
          model (with-global-wash (captured-source-model p :pars) :all)
          requested (volatile! [])
          configure (fn [suggestion]
                      (let [beat (:beat suggestion)]
                        (vswap! requested conj beat)
                        (assoc-in suggestion [:calls 0 :arguments :configuration]
                                  {:enabled? true :seed 670 :scope {:cue-ids [:global-wash]} :max-lit 6
                                   :interval {:beats 1}
                                   :launch {:mode :timed :duration {:beats 1}
                                            :params {:level (if (zero? beat) 0.25 0.75)}}})))
          replay #(rr/run-captured-take p :pars {:model model :decide configure})
          {:keys [source target]} (replay)
          second-take (replay)
          anchor-events (script/anchor-events (update p :sections #(mapv (fn [section]
                                                                          (assoc section :anchor :chorus-wash :kind :chorus))
                                                                        %)))]
      (is (= [0.0 4.0 0.0 4.0] @requested) "each source occurrence is configured once")
      (is (= 4 (count (set (map :id anchor-events)))) "anchor and ramp IDs also distinguish the occurrences")
      (doseq [take [source target]]
        (is (= {} (:status take)))
        (is (= section-ids (mapv :section (:agent take))))
        (is (= 2 (count (set (map :run-id (:agent take))))))
        (is (= [:accepted :accepted] (mapv #(get-in % [:receipts "configure_auto" :status]) (:agent take))))
        (is (= [0.25 0.25 0.25 0.25 0.75 0.75 0.75 0.75 0.75]
               (mapv #(get-in % [:params :level]) (:auto-launches take)))))
      (is (= (captured-choices source) (captured-choices target) (captured-choices (:target second-take))))
      (is (= (rr/output-digest target) (rr/output-digest (:target second-take)))))))

(deftest a-role-the-target-lacks-is-reported-and-left-dark
  (let [target (assoc (reference/model :movers-pars) :rig (roles/assign (showcase-rig/rig) {:side.wash [:wash-1 :wash-2]}))
        record (rr/record club target)]
    (is (= {:used [] :absent [:front.wash]} (:roles record)))
    (is (empty? (filter :selector (get-in record [:definitions :cues]))) "nothing lights")
    (is (= #{:chorus-wash :strobe-hit :verse-wash :wash-color}
           (set (keep #(when (= :role-absent (:reason %)) (:id %)) (:report record)))))
    (is (= 4 (count (filter #(= :all-slots-dark (:reason %)) (:report record))))
        "every change keeps its timing and holds dark")
    (is (not (contains? (:target record) :reference)) "a target that is not a reference rig is not named as one")))

(deftest declared-source-roles-are-used-and-named
  (let [source (update (rr/source-model club) :rig roles/assign {:front.wash.1 [:wash-1 :wash-3 :wash-5 :wash-7]
                                                                 :front.wash.2 [:wash-2 :wash-4 :wash-6 :wash-8 :wash-2-1 :wash-2-2]})
        record (retarget/retarget source :pars (rr/decisions club))]
    (is (= :declared (get-in record [:source :roles])))
    (testing "the full wash set is the base role and carries"
      (is (= {:group-id :front.wash}
             (some #(when (= :wash-color (:id %)) (:selector %)) (get-in record [:definitions :cues])))))
    (testing "every other wash is now a role, which the pars rig lacks, so the accent and kick are reported"
      (is (= {:accent :front.wash.1 :kick-hit :front.wash.1}
             (into {} (keep #(when (= :role-absent (:reason %)) [(:id %) (:role %)])) (:report record))))
      (is (= {:used [:front.wash] :absent [:front.wash.1]} (:roles record))))))

(deftest calls-naming-fixtures-or-instances-are-refused
  (let [ctx (retarget/prepare (rr/source-model club) :pars)
        source (rr/source-model club)
        {:keys [decision report]}
        (retarget/retarget-decision
         ctx source
         {:id "d1" :calls [{:id "a" :name "launch_cue" :arguments {:cue-id :wash-color :launch {:targets [:wash-1]}}}
                           {:id "b" :name "launch_cue" :arguments {:cue-id :wash-color :launch {:selector {:group-id :wash}}}}
                           {:id "c" :name "set_parameter" :arguments {:instance-id "i-1" :param :level :value 0.5}}
                           {:id "d" :name "publish_effect" :arguments {:definition {:id :x :version 1 :targets [:wash-1]}}}
                           {:id "e" :name "schedule_events"
                            :arguments {:events [{:id "s1" :op "cue/launch" :cue-id "wash-color" :at {:bar 1}}
                                                 {:id "s2" :op "cue/launch" :cue-id "spot" :at {:bar 1}}
                                                 {:id "s3" :op "cue/launch" :cue-id "nowhere" :at {:bar 1}}]}}
                           {:id "f" :name "inspect_show" :arguments {}}
                           {:id "g" :name "configure_auto"
                            :arguments {:configuration {:enabled? true :scope {:cue-ids [:nowhere]}} :at {:bar 4}}}]})]
    (is (= ["b" "e" "f" "g"] (mapv :id (:calls decision))))
    (is (= {:group-id :front.wash} (get-in decision [:calls 0 :arguments :launch :selector]))
        "a patch group that is exactly one role maps to the role")
    (is (= ["s1" "s2"] (mapv :id (get-in decision [:calls 1 :arguments :events])))
        "string cue IDs from a JSON log match; a dark slot keeps its turn; an unknown cue is dropped")
    (is (= {:configuration {:enabled? false} :at {:bar 4}} (get-in decision [:calls 3 :arguments]))
        "a change with nothing the target can hold disables auto on the same line")
    (is (= [[:named-fixtures "a"] [:instance-reference "c"] [:unsupported-tool "d"]
            [:slot-held-dark "e"] [:cue-not-carried "e"] [:cue-not-carried "g"] [:held-dark "g"]]
           (mapv (juxt :reason :call) report)))))

(deftest scheduled-instance-addresses-do-not-cross-shows
  (let [source (rr/source-model club)
        ctx (retarget/prepare source :pars)
        local-events [{:op "instance/end" :id "end" :instance-id "0:1"}
                      {:op "param/set" :id "set" :instance-id "0:1" :param :level :value 0.3}
                      {:op "param/ramp" :id "ramp" :instance-id "0:1" :cue-id :wash-color
                       :param :level :to 0.8 :over {:beats 1}}
                      {:op :instance/kill :id "selector" :select {:ids [:wash-color "0:1"] :pick :all}}]
        portable {:op "param/set" :id "portable" :cue-id :wash-color :param :level :value 0.3}
        portable-selector {:op :instance/end :id "portable-selector"
                           :select {:ids ["wash-color" (get-in source [:registry :cues :wash-color :effect-id])]
                                    :pick :all}}
        schedule (fn [id events]
                   {:id id :name "schedule_events"
                    :arguments {:events (mapv #(assoc % :at {:beat 4}) events)}})
        {:keys [decision report]}
        (retarget/retarget-decision ctx source
                                    {:id "decision" :calls [(schedule "mixed" (conj local-events portable portable-selector))
                                                            (schedule "all-local" local-events)]})]
    (is (= [(schedule "mixed" [portable portable-selector])] (:calls decision)))
    (is (= [["mixed" "end"] ["mixed" "set"] ["mixed" "ramp"] ["mixed" "selector"]
            ["all-local" "end"] ["all-local" "set"] ["all-local" "ramp"] ["all-local" "selector"]]
           (mapv (juxt :call :event) (filter #(= :instance-reference (:reason %)) report))))
    (is (= {:call "all-local" :reason :no-event-carried}
           (select-keys (last report) [:call :reason])))))

(deftest scheduled-macros-and-source-ramp-cancellations-are-not-portable
  (let [source (rr/source-model club)
        ctx (retarget/prepare source :pars)
        cue {:op :cue/launch :id "portable" :cue-id :wash-color :in {:beats 1}}
        macros [{:op "macro/run" :id "start" :macro-id :source-macro :in {:beats 2}}
                {:op :macro/stop :id "stop" :macro-id :source-macro :in {:beats 4}}]
        post (fn [id events] {:id id :name "schedule_events" :arguments {:events events}})
        cancel (fn [id args] {:id id :name "cancel_scheduled" :arguments args})
        portable [(cancel "by-event" {:event-ids ["portable"]})
                  (cancel "global" {:destination {:target :variable :variable :energy}})]
        {:keys [decision report]}
        (retarget/retarget-decision
         ctx source
         {:id "concert"
          :calls (into [(post "mixed" (into [cue] macros))
                        (post "macros" macros)
                        (cancel "instance" {:destination {:target :param :instance-id "0:1" :param :level}
                                            :label "verse"})]
                       portable)})]
    (is (= (into [(post "mixed" [cue])] portable) (:calls decision)))
    (is (= [["mixed" "start"] ["mixed" "stop"] ["macros" "start"] ["macros" "stop"]]
           (mapv (juxt :call :event) (filter #(= :macro-not-carried (:reason %)) report))))
    (is (= [["macros" :no-event-carried] ["instance" :instance-reference]]
           (mapv (juxt :call :reason) (remove :event report))))
    (is (= ["portable"]
           (:event-ids (events/post (retarget/target-model ctx)
                                    (get-in decision [:calls 0 :arguments])))))))

(deftest explicit-selectors-are-cleared-for-held-dark-launches
  (let [source (rr/source-model club)
        ctx (retarget/prepare source :pars)
        {:keys [decision report]}
        (retarget/retarget-decision
         ctx source
         {:id "dark-launches"
          :calls [{:id "group" :name "launch_cue"
                   :arguments {:cue-id :spot :launch {:mode :persistent :selector {:group-id :wash}}}}
                  {:id "all" :name "schedule_events"
                   :arguments {:events [{:op "cue/launch" :id "held-dark" :cue-id :spot :at {:beats 1}
                                         :launch {:mode :persistent :selector :all}}]}}]})
        [immediate scheduled] (:calls decision)
        event (get-in scheduled [:arguments :events 0])
        rt (show/create-runtime {:model (retarget/target-model ctx) :workspace-options nil})]
    (try
      (is (= [[:slot-held-dark "group"] [:slot-held-dark "all"]] (mapv (juxt :reason :call) report)))
      (is (= {:mode :persistent} (get-in immediate [:arguments :launch])))
      (is (= {:op "cue/launch" :id "held-dark" :cue-id :spot :at {:beats 1}
              :launch {:mode :persistent}}
             event))
      (show/tick! rt 0.0)
      (let [reply (show/submit! rt (assoc (:arguments immediate) :op :cue/launch))]
        (show/tick! rt 25.0)
        (let [ack (deref reply 5000 nil)
              instance (get-in @(:state rt) [:model :instances (:instance-id ack)])]
          (is (= :accepted (:status ack)))
          (is (nil? (:targets instance)) "the shared launch path receives no targeting override")
          (is (= [] (get-in instance [:definition :targets])) "the captured definition stays dark")))
      (finally (show/stop! rt)))))

(deftest a-populated-target-keeps-its-definitions-and-revisions
  (let [base (reference/model :pars)
        fixtures (get (roles/groups (:rig base)) :front.wash)
        source-effect {:id :shared :version 1 :targets (vec fixtures) :outputs {:dimmer 0.25}}
        source (-> base
                   (update :registry registry/publish :effects source-effect)
                   (update :registry registry/publish :effects (assoc source-effect :version 2 :outputs {:dimmer 0.5}))
                   (update :registry registry/publish :effects {:id :global :version 1 :outputs {:dimmer 0.2}})
                   (update :registry registry/publish :cues {:id :wash :version 1 :effect-id :shared :effect-version 1})
                   (update :registry registry/publish :cues {:id :global-cue :effect-id :global}))
        target-effect {:id :shared :version 3 :outputs {:dimmer 0.75}}
        target (-> base
                   (update :registry registry/publish :effects target-effect)
                   (update :registry registry/publish :effects (assoc target-effect :version 4 :outputs {:dimmer 0.9}))
                   (update :registry registry/publish :effects (assoc target-effect :id :shared-retarget))
                   (update :registry registry/publish :effects (assoc target-effect :id :global))
                   (update :registry registry/publish :cues {:id :wash :version 2 :effect-id :shared :effect-version 3})
                   (update :registry registry/publish :cues {:id :resident :effect-id :shared})
                   (update :registry registry/publish :cues {:id :wash-retarget :effect-id :shared})
                   (update-in [:registry :cues] dissoc :wash-retarget))
        logged {:id "collision"
                :calls [{:id "launch" :name "launch_cue" :arguments {:cue-id "wash"}}
                        {:id "auto" :name "configure_auto"
                         :arguments {:configuration {:enabled? true :scope {:cue-ids [:wash]}}}}
                        {:id "schedule" :name "schedule_events"
                         :arguments {:events [{:id "cue" :op "cue/launch" :at {:beat 1}
                                              :select {:ids ["wash"] :pick :first}}
                                              {:id "effect" :op "effect/launch" :at {:beat 2} :effect-id :global}
                                              {:id "old-pin" :op "effect/launch" :at {:beat 3} :effect-id :shared}
                                              {:id "end" :op "instance/end" :at {:beat 4}
                                               :select {:ids [:wash :shared] :pick :all}}]}}]}
        ctx (retarget/prepare source target)
        model (retarget/target-model ctx)
        r (:registry model)
        cue (get-in r [:cues :wash-retarget-2])
        effect (registry/cue-effect r cue)
        {:keys [decision report]} (retarget/retarget-decision ctx source logged)
        [launch auto schedule] (:calls decision)]
    (is (= (dissoc target :registry) (dissoc model :registry)))
    (doseq [kind [:effects :cues :versions]
            :let [existing (get-in target [:registry kind])]]
      (is (= existing (select-keys (get r kind) (keys existing)))))
    (is (= [3 4] (mapv #(->> (get-in r [:cues %]) (registry/cue-effect r) :version) [:wash :resident])))
    (is (= [:shared-retarget-2 1 {:group-id :front.wash}]
           ((juxt :effect-id :effect-version :selector) cue)))
    (is (= {:dimmer 0.25} (:outputs effect)) "the transferred cue keeps the old pinned effect's behaviour")
    (is (= "wash-retarget-2" (get-in launch [:arguments :cue-id])))
    (is (= [:wash-retarget-2] (get-in auto [:arguments :configuration :scope :cue-ids])))
    (is (= [["wash-retarget-2"] :global-retarget [:wash-retarget-2 :shared-retarget-2]]
           (mapv #(or (:effect-id %) (get-in % [:select :ids])) (get-in schedule [:arguments :events]))))
    (is (= [["old-pin" :effect-not-carried]] (mapv (juxt :event :reason) report))
        "a bare effect launch cannot use an old revision lifted for a cue")
    (is (= ["cue" "effect" "end"] (:event-ids (events/post model (:arguments schedule))))
        "the owner resolves the retargeted references in the normal schedule path")
    (is (= model (retarget/target-model (retarget/prepare source model)))
        "equivalent definitions already published at the destination are reused")
    (let [equivalent (-> base
                         (update :registry registry/publish :effects (-> source-effect (dissoc :targets) (assoc :version 7))))
          registry (:registry (retarget/target-model (retarget/prepare source equivalent)))
          cue (get-in registry [:cues :wash])]
      (is (= [:shared 7] ((juxt :effect-id :effect-version) cue)))
      (is (= {:dimmer 0.25} (:outputs (registry/cue-effect registry cue)))))
    (let [self (retarget/target-model (retarget/prepare source source))
          registry (:registry self)
          cue (get-in registry [:cues :wash-retarget])]
      (is (= (get-in source [:registry :fixtures]) (:fixtures registry)) "fixture types stay in place")
      (is (= 2 (get-in registry [:effects :shared :version])))
      (is (= source-effect (registry/cue-effect registry (get-in registry [:cues :wash]))))
      (is (= [:shared-retarget 1] ((juxt :effect-id :effect-version) cue)))
      (is (= {:dimmer 0.25} (:outputs (registry/cue-effect registry cue)))))))

(deftest a-destination-collision-cannot-broaden-an-instance-selector
  (let [base (reference/model :pars)
        effect {:id :shared :version 1 :outputs {:dimmer 0.5}}
        source (-> base (update :registry registry/publish :effects effect)
                   (update :registry registry/publish :cues {:id :shared :effect-id :shared}))
        target (-> base (update :registry registry/publish :effects effect)
                   (update :registry registry/publish :cues {:id :shared :effect-id :shared :priority 3}))
        ctx (retarget/prepare source target)
        {:keys [decision report]}
        (retarget/retarget-decision
         ctx source {:id "selector" :calls [{:id "schedule" :name "schedule_events"
                                             :arguments {:events [{:id "end" :op "instance/end"
                                                                   :select {:ids [:shared] :pick :all}}
                                                                  {:id "launch" :op "cue/launch" :cue-id :shared}]}}]})]
    (is (= [{:id "launch" :op "cue/launch" :cue-id :shared-retarget}]
           (get-in decision [:calls 0 :arguments :events])))
    (is (= [["end" :ambiguous-destination-selector]] (mapv (juxt :event :reason) report)))))

(defn- scheduled-selector-models []
  (let [base (reference/model :movers-pars)
        targeted {:id :a-wash :version 1 :categories [:intensity]
                  :targets (vec (get (roles/groups (:rig base)) :front.wash))
                  :outputs {:dimmer 0.6}}
        wide {:id :global :version 1 :categories [:intensity] :outputs {:dimmer 0.2}}
        source (-> base
                   (update :registry registry/publish :effects targeted)
                   (update :registry registry/publish :effects wide)
                   (update :registry registry/publish :cues {:id :wash :effect-id :a-wash})
                   (update :registry registry/publish :cues {:id :off-page :effect-id :global})
                   (assoc-in [:pages :main :cells] {[1 1] :wash}))
        target (-> base
                   (update :registry registry/publish :effects (assoc wide :outputs {:dimmer 0.8}))
                   (update :registry registry/publish :effects (assoc wide :id :resident))
                   (update :registry registry/publish :cues {:id :wash :effect-id :resident})
                   (assoc-in [:pages :main :cells] {[1 1] :wash}))]
    [source target]))

(defn- run-retargeted-schedule [source target entries end-time]
  (let [ctx (retarget/prepare source target)
        {:keys [decision report]} (retarget/retarget-decision
                                   ctx source {:id "selectors"
                                               :calls [{:id "post" :name "schedule_events"
                                                        :arguments {:events entries}}]})
        posted (get-in decision [:calls 0 :arguments :events])
        rt (show/create-runtime {:model (assoc (retarget/target-model ctx)
                                               :transport {:playing? true :bpm 120.0 :beat 0.0})
                                 :workspace-options nil :sink {:send! (fn [_ _])}})]
    (try
      (show/tick! rt 0.0)
      (let [reply (show/submit! rt :command {:op :schedule/post :events posted})]
        (show/tick! rt 25.0)
        (let [ack (deref reply 5000 nil)]
          (doseq [time (range 50.0 (+ end-time 25.0) 25.0)] (show/tick! rt time))
          {:ack ack :posted posted :report report :model (:model @(:state rt))
           :recent (:recent (show/schedule rt))}))
      (finally (show/stop! rt)))))

(deftest embedded-auto-uses-the-transferred-cue-and-source-footprint
  (let [[source target] (scheduled-selector-models)
        request {:enabled? true :seed 7 :interval {:beats 1} :count 1 :scope {:cue-ids [:wash]}}
        ordinary {:id "auto-start" :op :auto/configure :label "Transferred wash" :at {:beat 1} :request request}
        capped {:id "auto-cap" :op "auto/configure" :at {:beat 2}
                :request (assoc request :max-lit 1 :scope {:page-id "main"})}
        revealed (run-retargeted-schedule source target [ordinary] 700.0)
        capped-result (run-retargeted-schedule source target [ordinary capped] 1200.0)]
    (is (= {:status :accepted :event-ids ["auto-start"] :due-beats [1.0]}
           (select-keys (:ack revealed) [:status :event-ids :due-beats])))
    (is (= (dissoc ordinary :request) (dissoc (first (:posted revealed)) :request)))
    (is (= {:cue-ids [:wash-retarget]} (get-in revealed [:model :auto :config :scope])))
    (is (= [:wash-retarget] (mapv :cue-id (vals (get-in revealed [:model :instances])))))
    (is (= {:cue-ids [:wash-held-dark]} (get-in capped-result [:model :auto :config :scope])))
    (is (= #{"auto-start" "auto-cap"} (into #{} (keep #(when (= :fired (:status %)) (:event-id %))) (:recent capped-result))))
    (is (some #(= ["auto-cap" :exceeds-max-lit-on-source] ((juxt :event :reason) %)) (:report capped-result)))))

(deftest category-effect-launches-keep-only-portable-source-candidates
  (let [[source target] (scheduled-selector-models)
        event {:id "intensity" :op :effect/launch :at {:beat 1}
               :select {:categories [:intensity] :pick :all}}
        first-only (-> event (assoc :id "first") (assoc-in [:select :pick] :first))
        random (-> event (assoc :id "random") (assoc-in [:select :pick] :random))
        result (run-retargeted-schedule source target [event first-only random] 700.0)]
    (is (= :accepted (get-in result [:ack :status])))
    (is (= ["intensity"] (get-in result [:ack :event-ids])))
    (is (= {:ids [:global-retarget] :pick :all} (get-in result [:posted 0 :select])))
    (is (= [:global-retarget] (mapv :effect-id (vals (get-in result [:model :instances])))))
    (is (= [["intensity" :effect-not-carried] ["first" :effect-not-carried]
            ["random" :effect-not-carried] ["random" :selector-choice-not-portable]]
           (mapv (juxt :event :reason) (:report result))))))

(deftest scheduled-page-filters-use-the-source-page-and-intersect-ids
  (let [[source target] (scheduled-selector-models)
        event {:id "page" :op "cue/launch" :at {:beat 1} :select {:page-id :main :pick :all}}
        explicit (assoc event :select {:page-id "main" :ids ["wash" :off-page] :pick :all})
        end {:id "page-end" :op :instance/end :at {:beat 1} :select {:page-id :main :pick :all}}]
    (doseq [destination [target (update target :pages dissoc :main)]
            selection [event explicit]
            :let [{:keys [ack posted model report]} (run-retargeted-schedule source destination [selection end] 700.0)]]
      (is (= :accepted (:status ack)))
      (is (= ["page"] (:event-ids ack)))
      (is (= {:ids [:wash-retarget] :pick :all} (:select (first posted))))
      (is (= [:wash-retarget] (mapv :cue-id (vals (:instances model)))))
      (is (= [["page-end" :instance-scope-not-portable]] (mapv (juxt :event :reason) report))))))

(deftest scoped-launches-refuse-aliases-that-change-source-launch-order
  (let [[source target] (scheduled-selector-models)
        source (-> source
                   (update :registry registry/publish :effects {:id :global-a :version 1
                                                                 :categories [:intensity] :outputs {:dimmer 0.1}})
                   (update :registry registry/publish :cues {:id :other :effect-id :global-a}))
        effect {:id "reordered" :op :effect/launch :at {:beat 1} :select {:categories [:intensity] :pick :all}}
        page {:id "page" :op :cue/launch :at {:beat 1} :select {:page-id :main :pick :first}}
        invalid (assoc page :id "invalid-page" :select {:page-id nil})
        {:keys [ack model report]} (run-retargeted-schedule source target [effect invalid page] 700.0)]
    (is (= ["page"] (:event-ids ack)))
    (is (= [:wash-retarget] (mapv :cue-id (vals (:instances model)))))
    (is (= [["reordered" :effect-not-carried] ["reordered" :selector-order-not-portable]
            ["invalid-page" :invalid-source-selector]]
           (mapv (juxt :event :reason) report)))))

(deftest unfiltered-launches-retain-only-portable-source-definitions
  (let [[source target] (scheduled-selector-models)
        launch {:id "unfiltered" :op :effect/launch :at {:beat 1} :select {:pick :all}}
        end {:id "unfiltered-end" :op :instance/end :at {:beat 2} :select {:pick :all}}
        {:keys [ack posted model report]} (run-retargeted-schedule source target [launch end] 700.0)]
    (is (= ["unfiltered"] (:event-ids ack)))
    (is (= {:pick :all :ids [:global-retarget]} (:select (first posted))))
    (is (= [:global-retarget] (mapv :effect-id (vals (:instances model)))))
    (is (= [["unfiltered" :effect-not-carried] ["unfiltered-end" :instance-scope-not-portable]]
           (mapv (juxt :event :reason) report)))))

(deftest explicit-launch-ids-respect-source-selection-order
  (let [[source target] (scheduled-selector-models)
        source (update source :registry registry/publish :cues {:id :wash-a :effect-id :global})
        event {:id "source-first" :op :cue/launch :at {:beat 1} :select {:ids [:wash-a "wash"] :pick :first}}
        all (-> event (assoc :id "source-all") (assoc-in [:select :pick] :all))
        random (-> event (assoc :id "source-random") (assoc-in [:select :pick] :random))
        {:keys [ack posted model report]} (run-retargeted-schedule source target [event all random] 700.0)]
    (is (= ["source-first"] (:event-ids ack)))
    (is (= {:ids ["wash-retarget"] :pick :first} (:select (first posted))))
    (is (= [:wash-retarget] (mapv :cue-id (vals (:instances model)))))
    (is (= [["source-all" :selector-order-not-portable] ["source-random" :selector-order-not-portable]]
           (mapv (juxt :event :reason) report)))))

(deftest scheduled-global-destinations-retain-their-owner-timing
  (let [base (assoc (reference/model :pars) :rig {:fixtures [{:id :preview-dimmer :position [0 1 0]
                                                             :universe 1 :address 1 :channels {:dimmer 1}}]})
        source (-> base
                   (update :registry registry/publish :effects {:id :full :version 1 :outputs {:dimmer 1.0}})
                   (update :registry registry/publish :cues {:id :full :effect-id :full}))
        ctx (retarget/prepare source base)
        entries [{:id "light" :op :cue/launch :cue-id :full}
                 {:id "start" :op "param/set" :target "master" :value 0.8}
                 {:id "fade" :op :param/ramp :target :master :to 0.0 :over {:ms 1000}}
                 {:id "variable-start" :op :param/set :target :variable :variable :wash-note :value 2.0}
                 {:id "variable-ramp" :op "param/ramp" :target "variable" :variable :wash-note
                  :to 4.0 :over {:ms 1000}}]
        {:keys [decision report]} (retarget/retarget-decision
                                   ctx source {:id "global" :calls [{:id "global-post" :name "schedule_events"
                                                                      :arguments {:events entries}}]})
        posted (get-in decision [:calls 0 :arguments :events])
        capture (atom nil)
        dimmer #(some-> @capture (get 1) first (bit-and 255))
        rt (show/create-runtime {:model (assoc (retarget/target-model ctx)
                                               :transport {:playing? true :bpm 120.0 :beat 0.0})
                                 :workspace-options nil :sink {:send! (fn [universes _] (reset! capture universes))}})
        model #(:model @(:state rt))]
    (try
      (is (= entries posted))
      (is (empty? report))
      (show/tick! rt 0.0)
      (let [reply (show/submit! rt :command {:op :schedule/post :events posted
                                           :source {:adapter :repl :session-id "global-replay"}})]
        (show/tick! rt 100.0)
        (is (= {:status :accepted :event-ids (mapv :id entries)}
               (select-keys (deref reply 5000 nil) [:status :event-ids]))))
      (is (<= 203 (dimmer) 205))
      (show/tick! rt 600.0)
      (is (= 0.8 (:master (model))) "the owner still holds the committed starting level halfway through")
      (is (<= 101 (dimmer) 103) "the captured frame uses the midpoint master level")
      (is (= 3.0 (get-in (events/frame-overlays (model) 600.0) [:variables :wash-note])))
      (show/tick! rt 1100.0)
      (is (= 0.0 (:master (model))))
      (is (= 0 (dimmer)))
      (is (= 4.0 (get-in (model) [:variables :wash-note])))
      (finally (show/stop! rt)))))

(deftest registry-action-runs-retarget-without-throwing
  ;; #1326: a logged :action/run names no show IDs and addresses no instance.
  (let [source (rr/source-model club)
        ctx (retarget/prepare source :pars)
        call {:id "r" :name "schedule_events"
              :arguments {:events [{:id "dark" :op "action/run" :action "show/blackout-set" :args {:value true} :at {:beat 4}}]}}
        run {:id "r" :name "run_action" :arguments {:id "show/pause"}}
        {:keys [decision]} (retarget/retarget-decision ctx source {:id "d" :calls [call run]})]
    (is (= ["r" "r"] (mapv :id (:calls decision))))
    (is (= {:id "show/pause"} (get-in decision [:calls 1 :arguments])))))
