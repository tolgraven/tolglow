(ns tolglow.rig.capability-substitution-test
  (:require [afterglow.control.model :as control]
            [afterglow.runtime.replay :as replay]
            [clojure.test :refer [deftest is testing]]
            [tolglow.compiler :as compiler]
            [tolglow.demo :as demo]
            [tolglow.effects :as fx]
            [tolglow.lighting-budget :as budget]
            [tolglow.persistence :as persistence]
            [tolglow.rig.capability-rules :as rules]
            [tolglow.rig.capability-substitution :as substitution]
            [tolglow.show :as show]
            [tolglow.showcase.rig :as showcase]
            [tolglow.studio.web :as web]
            [tolglow.transit :as transit])
  (:import [java.io ByteArrayInputStream]))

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

(def footprint-order [:preserve-footprint :preserve-degrees :fixed-beam])

(def typed-source (assoc source-head :fixture-type-id :profile-a))

(def typed-target (assoc target-mover :fixture-type-id :profile-b))

(def pair-edit {:fixture-pair [:profile-a :profile-b] :attribute :zoom :order footprint-order})

(defn- footprint-input [definition]
  {:source-head typed-source :target-id (:id typed-target) :effect definition :cue cue
   :normalized-throws [0.6 0.8]})

(defn- footprint-effect []
  (effect 0.75 (fx/aim (update (:position typed-target) 2 + 5.0))))

(defn- settings-message [edit]
  {:scope rules/settings-scope :values edit})

(deftest a-repl-fixture-pair-edit-changes-the-default-and-survives-a-show-save
  (let [model (target-model typed-target)
        rt (show/create-runtime {:model model :recovery false})
        request (footprint-input (footprint-effect))
        propose! #(substitution/zoom-candidates (:model (show/export-show rt)) request)
        other-pair (assoc pair-edit :fixture-pair [:profile-c :profile-b])]
    (try
      (let [before (propose!)]
        (is (= :preserve-degrees (:default before)))
        (is (= [:preserve-degrees :preserve-footprint] (mapv :id (:candidates before))))
        (let [{:keys [effect cue]} (first (:candidates before))]
          (is (= 96 (:zoom (capture model effect cue))))))
      (accepted! rt 1 :settings (settings-message other-pair))
      (accepted! rt 2 :settings (settings-message pair-edit))
      (let [saved (persistence/read-string (show/export-show-source rt))
            restored (persistence/thaw model saved)
            result (propose!)
            {:keys [effect cue report predicted-look]} (first (:candidates result))
            actual (capture restored effect cue)]
        (is (= "xrig-rules/1" (get-in restored [:settings rules/settings-scope :schema])))
        (is (= (:fixtures (:rig model)) (get-in restored [:rig :fixtures])))
        (is (= result (substitution/zoom-candidates restored request)))
        (is (= :preserve-footprint (:default result)))
        (is (= [:preserve-footprint :preserve-degrees] (mapv :id (:candidates result))))
        (is (= 40.0 (:source-deg (first report))))
        (is (< (abs (- 30.536943262765096 (:beam-angle-deg predicted-look))) 1.0e-9))
        (is (= 171 (:zoom actual)))
        (is (= (last (get-in request [:effect :outputs])) (last (:outputs effect))))
        (is (= actual (predicted-bytes predicted-look (keys actual))))
        (is (= :preserve-degrees
               (:default (substitution/zoom-candidates restored (assoc-in request [:source-head :fixture-type-id] :else)))))
        (is (= :preserve-degrees
               (:default (substitution/zoom-candidates restored (update request :source-head dissoc :fixture-type-id))))))
      (accepted! rt 3 :settings (settings-message (assoc pair-edit :order nil)))
      (is (= :preserve-degrees (:default (propose!))))
      (is (= :preserve-footprint
             (:default (substitution/zoom-candidates (:model (show/export-show rt))
                                                     (assoc-in request [:source-head :fixture-type-id] :profile-c)))))
      (finally (show/stop! rt)))))

(deftest an-ineligible-footprint-preference-falls-through-to-degrees
  (let [model (assoc-in (target-model typed-target) [:settings rules/settings-scope]
                        (rules/edit-settings nil pair-edit))
        request (footprint-input (footprint-effect))
        aim (update (:position typed-target) 2 + 5.0)
        layered (assoc (effect 0.75 (fx/aim aim) (fx/intensity (fx/sine {:period {:beats 1}})))
                       :layer {:transforms [{:attribute :aim
                                             :value {:op :add
                                                     :args [{:op :incoming :attribute :aim}
                                                            {:op :multiply
                                                             :args [{:op :incoming :attribute :dimmer} [1.0 0.0 1.0]]}]}}]})]
    (is (empty? (compiler/definition-errors :effects layered)))
    (doseq [[variant reason]
            [[(dissoc request :normalized-throws) nil]
             [(assoc request :normalized-throws [0.6 0.0]) :invalid-footprint-geometry]
             [(assoc request :effect (effect 0.75)) :footprint-needs-constant-aim]
             [(assoc request :effect layered) :footprint-layered-aim]
             [(assoc request :effect (effect 0.75 (fx/aim [100 3.5 -1.5]))) :footprint-aim-unreachable]]]
      (let [result (substitution/zoom-candidates model variant)]
        (is (= :preserve-degrees (:default result)))
        (is (= reason (get-in result [:rejected 0 :reason])))))
    ;; An explicit aim takes precedence over a direct pan write in the renderer.
    (let [with-pan-layer (assoc-in request [:effect :layer :transforms] [{:attribute :pan :value 0.25}])]
      (is (= :preserve-footprint (:default (substitution/zoom-candidates model with-pan-layer)))))))

(deftest a-footprint-request-saturates-to-the-target-optics
  (let [request (assoc (footprint-input (footprint-effect)) :normalized-throws [1.0 0.5])
        proposal (substitution/zoom-candidates (target-model typed-target) request)
        footprint (some #(when (= :preserve-footprint (:id %)) %) (:candidates proposal))
        {:keys [requested-deg target-deg saturated?]} (first (:report footprint))]
    (is (> requested-deg 52.0))
    (is (= 52.0 target-deg (get-in footprint [:predicted-look :beam-angle-deg])))
    (is (true? saturated?))))

(deftest table-edits-reject-invalid-and-agent-writes-before-changing-the-model
  (let [model (target-model typed-target)
        rt (show/create-runtime {:model model :recovery false})
        invalid (settings-message (assoc pair-edit :order [:preserve-footprint :preserve-degrees]))]
    (try
      (accepted! rt 1 :settings (settings-message pair-edit))
      (let [before (get-in (show/export-show rt) [:model :settings rules/settings-scope])
            invalid-order (show/submit! rt :settings invalid)
            agent (show/submit! rt :settings (assoc (settings-message (assoc pair-edit :order nil))
                                                   :source {:adapter :agent :id :actor}))]
        (show/tick! rt 2)
        (is (= :rejected (:status (deref invalid-order 1000 {}))))
        (is (= :rejected (:status (deref agent 1000 {}))))
        (is (= before (get-in (show/export-show rt) [:model :settings rules/settings-scope]))))
      (finally (show/stop! rt))))
  (let [saved (rules/edit-settings nil pair-edit)
        complete (reduce (fn [settings i]
                           (rules/edit-settings settings (assoc pair-edit :fixture-pair [(str i) :profile-b])))
                         nil (range rules/max-overrides))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"version 1"
                          (persistence/freeze (assoc-in (target-model typed-target)
                                                       [:settings rules/settings-scope] (assoc saved :schema "xrig-rules/2")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"up to"
                          (rules/edit-settings complete pair-edit)))
    (is (= rules/max-overrides (count (:overrides complete))))))

(deftest a-conditional-pair-edit-rejects-a-newer-order-on-the-show-owner
  (let [runtime (show/create-runtime {:model (target-model typed-target) :recovery false})
        pair (:fixture-pair pair-edit)
        other-pair [:profile-c :profile-b]
        studio-edit (assoc pair-edit :expected-order nil)
        committed #(get-in (show/snapshot runtime) [:settings rules/settings-scope :overrides])]
    (try
      (accepted! runtime 1 :settings (settings-message (assoc pair-edit :fixture-pair other-pair)))
      (accepted! runtime 2 :settings (settings-message studio-edit))
      (let [newer [:fixed-beam :preserve-degrees :preserve-footprint]
            repl (show/submit! runtime :settings (settings-message (assoc pair-edit :order newer)))
            stale (show/submit! runtime :settings (settings-message (assoc studio-edit :expected-order footprint-order :order nil)))]
        (show/tick! runtime 3)
        (is (= :accepted (:status (deref repl 1000 {}))))
        (let [ack (deref stale 1000 {})]
          (is (= :rejected (:status ack)))
          (is (= :stale-capability-rule (get-in ack [:details :code]))))
        (is (= {pair {:zoom newer} other-pair {:zoom footprint-order}} (committed)))
        (accepted! runtime 4 :settings (settings-message (assoc studio-edit :expected-order newer :order nil)))
        (is (= {other-pair {:zoom footprint-order}} (committed))))
      (finally (show/stop! runtime)))))

(deftest studio-settings-uses-the-same-fixture-pair-edit
  (let [rt (show/create-runtime {:model (target-model typed-target) :recovery false})
        app (web/app {:snapshot! (fn [_] (show/snapshot rt))
                      :heartbeat! (constantly nil)
                      :submit! (fn [type payload]
                                 (let [reply (show/submit! rt type payload)]
                                   (show/tick! rt 1)
                                   reply))})
        uri "/api/settings"
        headers {"host" "localhost" "accept" "application/transit+json"}
        payload (transit/encode (settings-message pair-edit))]
    (try
      (let [response (app {:request-method :post :uri uri
                           :headers (assoc headers "content-type" "application/transit+json")
                           :body (ByteArrayInputStream. (.getBytes ^String payload "UTF-8"))})
            snapshot (:model (show/export-show rt))]
        (is (= 200 (:status response)))
        (is (= :preserve-footprint
               (:default (substitution/zoom-candidates snapshot (footprint-input (footprint-effect))))))
        (accepted! rt 2 :settings (settings-message (assoc pair-edit :order nil)))
        (let [state (app {:request-method :get :uri uri :headers headers})]
          (is (= 200 (:status state)))
          (is (= {} (get-in (transit/decode (:body state)) [rules/settings-scope :overrides])))))
      (finally (show/stop! rt)))))
