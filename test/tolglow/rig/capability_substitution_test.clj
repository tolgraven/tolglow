(ns tolglow.rig.capability-substitution-test
  (:require [afterglow.control.model :as control]
            [afterglow.runtime.replay :as replay]
            [clojure.test :refer [deftest is testing]]
            [tolglow.compiler :as compiler]
            [tolglow.demo :as demo]
            [tolglow.effects :as fx]
            [tolglow.lighting-budget :as budget]
            [tolglow.rig.capability-substitution :as substitution]
            [tolglow.show :as show]
            [tolglow.showcase.rig :as showcase]))

(def source-head (assoc (first (demo/fixtures)) :zoom-range-deg [10 50]))

(def target-mover
  (assoc (first (demo/fixtures)) :id :target :zoom-range-deg [52 20]
         :calibration {:pan {:min-deg -15 :max-deg 15} :tilt {:min-deg -25 :max-deg 25}}))

(def fixed-par (first (filter #(= :wash-1 (:id %)) (showcase/fixtures))))

(def cue {:id :zoom-cue :effect-id :zoom-effect :effect-version 1 :version 1})

(defn- effect [zoom & layers]
  (apply fx/effect :zoom-effect {} (fx/color [0.8 0.1 0.0]) (fx/zoom zoom) layers))

(defn- target-model [head]
  (assoc (control/new-show {:show-id :zoom-show}) :rig {:fixtures [head]}))

(defn- propose [model definition]
  (substitution/zoom-candidates model {:source-head source-head
                                      :target-id (get-in model [:rig :fixtures 0 :id])
                                      :effect definition :cue cue}))

(defn- accepted! [runtime tick type payload]
  (let [receipt (show/submit! runtime type payload)]
    (show/tick! runtime tick)
    (let [ack (deref receipt 1000 {:status :timeout})]
      (is (= :accepted (:status ack)) (pr-str ack)))))

(defn- capture [model definition cue]
  (let [packets (atom nil)
        rt (show/create-runtime {:model model :recovery false :worker-timeout-ms 10000
                                 :sink {:send! (fn [universes _] (reset! packets universes))}})]
    (try
      (accepted! rt 0 :definition {:kind :effects :definition definition})
      (accepted! rt 1 :command {:op :cue/put :cue cue})
      (accepted! rt 2 :command {:op :cue/launch :cue-id (:id cue)})
      (show/tick! rt 3)
      (let [{:keys [universe address channels]} (get-in model [:rig :fixtures 0])
            ^bytes packet (get @packets universe)]
        (into {} (keep (fn [[attribute offset]]
                         (when (integer? offset)
                           [attribute (bit-and 255 (aget packet (- (+ address offset) 2)))])))
              channels))
      (finally (show/stop! rt)))))

(defn- predicted-bytes [look attributes]
  (into {} (map (fn [attribute]
                  [attribute (Math/round (* 255.0 (double (get-in look [:channels attribute]))))]))
        attributes))

(deftest calibrated-zoom-translates-degrees-in-dmx-order
  (let [definition (effect 0.75)
        model (target-model target-mover)
        proposal (propose model definition)
        {:keys [effect cue report predicted-look]} (first (:candidates proposal))
        authored (capture model definition cue)
        translated (capture model effect cue)]
    (is (= "xrig-rules/1" (:schema proposal)))
    (is (= [:preserve-degrees] (mapv :id (:candidates proposal))))
    (is (= :preserve-degrees (:default proposal)))
    (is (= [{:output-index 1 :requested-deg 40.0 :target-deg 40.0 :saturated? false}] report))
    (is (= 191 (:zoom authored)))
    (is (= 96 (:zoom translated)))
    (is (= 40.0 (:beam-angle-deg predicted-look)))
    (is (= translated (predicted-bytes predicted-look (keys translated))))
    (is (= (dissoc authored :zoom) (dissoc translated :zoom)))))

(deftest saturation-leaves-authored-aim-for-the-renderer-to-report
  (let [aim (fx/aim [100 3.5 -1.5])
        definition (effect 1.0 aim)
        model (target-model (assoc target-mover :zoom-range-deg [35 15]))
        {:keys [effect cue report predicted-look]} (first (:candidates (propose model definition)))
        captured (capture model effect cue)]
    (is (= [{:output-index 1 :requested-deg 50.0 :target-deg 35.0 :saturated? true}] report))
    (is (= aim (last (:outputs effect))))
    (is (= [100.0 3.5 -1.5] (:aim predicted-look)))
    (is (false? (:aim-reachable? predicted-look)))
    (is (= 0 (:zoom captured)))
    (is (= 35.0 (:beam-angle-deg predicted-look)))))

(deftest missing-zoom-drops-that-write-and-reports-declared-fixed-angle
  (let [model (target-model fixed-par)
        proposal (propose model (effect 0.75))
        {:keys [effect cue report predicted-look]} (first (:candidates proposal))
        channels [:red :green :blue :white]]
    (is (= :fixed-beam (:default proposal)))
    (is (= [{:output-index 1 :requested-deg 40.0 :target-deg 44 :dropped? true}] report))
    (is (= [:color] (mapv :attribute (:outputs effect))))
    (is (= 44 (:beam-angle-deg predicted-look)))
    (is (= (predicted-bytes predicted-look channels)
           (select-keys (capture model effect cue) channels)))))

(deftest candidates-must-compile-and-be-admitted
  (let [model (target-model fixed-par)]
    (testing "A second effect attribute is still subject to normal capability admission"
      (let [result (propose model (effect 0.75 (fx/aim [1 2 3])))]
        (is (empty? (:candidates result)))
        (is (= :launch-rejected (get-in result [:rejected 0 :reason])))
        (is (= :incapable-target (get-in result [:rejected 0 :ack :code])))))
    (testing "Results without remaining outputs cannot be launched"
      (let [result (propose model (fx/effect :zoom-effect {} (fx/zoom 0.75)))]
        (is (empty? (:candidates result)))
        (is (= :invalid-candidate (get-in result [:rejected 0 :reason])))))
    (testing "This row does not invent an optical calibration or freeze a signal as a constant"
      (is (= :target-zoom-range-unavailable
             (:reason (propose (target-model (dissoc target-mover :zoom-range-deg)) (effect 0.75)))))
      (is (= :unsupported-zoom-write (:reason (propose model (effect (fx/sine {:period {:beats 1}})))))))))

(deftest output-bindings-require-a-block-aware-substitution
  (let [override (assoc (effect 0.25) :blocks {[:outputs :zoom] {:base 0.75 :stages []}})
        shifted (assoc (effect 0.75 (fx/intensity 0.2) (fx/output :white 0.7))
                       :blocks {[:outputs 2] {:base 0.3 :stages []}})]
    (doseq [[head definition] [[target-mover override] [fixed-par shifted]]]
      (is (empty? (compiler/definition-errors :effects definition)))
      (let [result (propose (target-model head) definition)]
        (is (= :output-block-bindings (:reason result)))
        (is (empty? (:candidates result)))))))

(deftest native-layers-that-use-zoom-require-a-layer-aware-substitution
  (let [write {:transforms [{:attribute :zoom :value 0.75}]}
        read-zoom {:transforms [{:attribute :dimmer :value {:op :field :attribute :zoom :default 0.0}}]}
        layer-only (assoc (fx/effect :zoom-effect {} (fx/color [0.8 0.1 0])) :layer write)]
    (doseq [[head definition] [[target-mover (assoc (effect 0.25) :layer write)]
                               [fixed-par (assoc (effect 0.75) :layer read-zoom)]
                               [fixed-par layer-only]]]
      (is (empty? (compiler/definition-errors :effects definition)))
      (let [result (propose (target-model head) definition)]
        (is (= :layer-uses-zoom (:reason result)))
        (is (empty? (:candidates result)))))))

(deftest reactive-zoom-cannot-be-auditioned-without-live-dependencies
  (let [definition (assoc (effect 0.75) :targets [:target]
                          :reactive {:inputs {:signal [:source :live-signal]}})
        result (propose (target-model target-mover) definition)]
    (is (empty? (compiler/definition-errors :effects definition)))
    (is (= :reactive-effect (:reason result)))
    (is (empty? (:candidates result)))))

(deftest audition-leaves-the-live-model-and-following-output-alone
  (let [head target-mover
        values (atom [])
        live (fx/effect :live {} (fx/color [1.0 0.0 0.0])
                        (fx/intensity (fx/sine {:period {:beats 1}})))
        live-cue {:id :live :effect-id :live :version 1}
        model (-> (target-model head)
                  (assoc-in [:registry :effects :live] live)
                  (assoc-in [:registry :cues :live] live-cue))
        run (fn [predict?]
              (let [rt (show/create-runtime {:model model :recovery false :worker-timeout-ms 10000
                                             :sink {:send! (fn [universes _]
                                                             (swap! values conj (vec (get universes 1))))}})]
                (try
                  (let [receipt (show/submit! rt :command {:op :cue/launch :cue-id :live})]
                    (show/tick! rt 0)
                    (is (= :accepted (:status (deref receipt 1000 {})))))
                  (show/tick! rt 125)
                  (when predict?
                    (let [before (:model (show/export-show rt))
                          a (propose before (effect 0.75))
                          b (propose before (effect 0.75))]
                      (is (= :preserve-degrees (:default a)))
                      (is (= a b))
                      (is (= (replay/digest before) (replay/digest (:model (show/export-show rt)))))))
                  (let [at-125 (peek @values)]
                    (show/tick! rt 250)
                    {:at-125 at-125 :at-250 (peek @values)})
                  (finally (show/stop! rt)))))
        baseline (run false)
        auditioned (run true)]
    (is (not= (:at-125 baseline) (:at-250 baseline)) "The live oscillator changes the captured frame")
    (is (= baseline auditioned))))

(deftest standalone-look-uses-the-existing-lighting-budget
  (let [model (assoc-in (target-model target-mover) [:settings :lighting-budget]
                        (budget/settings {:enabled? true :global {:limit 0.0}}))
        {:keys [effect cue predicted-look]} (first (:candidates (propose model (effect 0.75))))
        captured (capture model effect cue)]
    (is (= 0 (:dimmer captured)))
    (is (= 96 (:zoom captured)))
    (is (= [0.0 0.0 0.0] (:emitted-color predicted-look)))
    (is (= captured (predicted-bytes predicted-look (keys captured))))))
