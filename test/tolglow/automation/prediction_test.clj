(ns tolglow.automation.prediction-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as frame]
            [afterglow.runtime.replay :as replay]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [tolglow.agent-observation :as observation]
            [tolglow.automation.prediction :as prediction]
            [tolglow.automation.random :as random]
            [tolglow.composition.response :as response]
            [tolglow.effects :as fx]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.lighting-activity :as activity]
            [tolglow.modulation :as modulation]
            [tolglow.show :as show]
            [tolglow.signals :as signals]
            [tolglow.studio :as studio]))

(def ^:private fixtures
  [{:id :current :position [0 0 0] :universe 1 :address 1
    :channels {:dimmer 1 :red 2 :green 3 :blue 4}}
   {:id :prospective :position [1 0 0] :universe 1 :address 5
    :channels {:dimmer 1 :red 2 :green 3 :blue 4}}])

(def ^:private level {:type :number :default 0.2 :bounds [0.0 1.0]})

(defn- definition [id]
  (fx/effect id {:targets [id] :params {:draw level :wave (assoc level :default 0.4)}}
    (fx/intensity (fx/param :draw)) (fx/output :red (fx/param :wave))))

(defn- cue [id] {:id id :effect-id id :version 1})

(defn- virtual-show
  ([packets] (virtual-show packets nil))
  ([packets registry]
   (let [ids [:current :prospective]
         model (control/new-show {:show-id :prediction-test :rig {:fixtures fixtures}
                                  :registry (merge {:effects (zipmap ids (map definition ids))
                                                    :cues (zipmap ids (map cue ids))} registry)})]
     (show/create-runtime {:model model :recovery false :workspace-options nil :workers 1
                           :worker-timeout-ms 10000 :effect-log! (fn [_])
                           :sink {:send! (fn [universes _]
                                           (swap! packets conj (mapv #(bit-and 255 %) (get universes 1))))}}))))

(defn- submit-at! [runtime at type payload]
  (let [reply (show/submit! runtime type payload)]
    (show/tick! runtime at)
    (let [ack (deref reply 2000 {:status :timeout})]
      (is (= :accepted (:status ack)) (pr-str ack))
      ack)))

(defn- forecast-packet [rendered] (get-in (frame/portable-frame rendered) [:universes 1]))

(defn- captured-state [runtime id packets]
  (let [{:keys [model resolved-param-overrides parameter-samples modulation-view]} @(:state runtime)]
    {:digest (replay/digest (:model (show/export-show runtime)))
     :rng (select-keys (first (get-in model [:modulation :controllers])) [:seed :ticks :next-beat])
     :overrides (get resolved-param-overrides id)
     :lfo (get-in parameter-samples [:overrides id :wave])
     :random (get-in modulation-view [:overrides id :wave])
     :packet (peek @packets)}))

(defn- exercise [forecast?]
  (let [packets (atom [])
        waveform (assoc (some #(when (= :saw (:id %)) %) (signals/builtin-waveforms)) :id :test-saw)
        runtime (virtual-show packets)]
    (try
      (submit-at! runtime 0 :waveform {:source (pr-str waveform)})
      (let [id (:instance-id (submit-at! runtime 0 :command
                                        {:op :cue/launch :cue-id :current :command-id "forecast-test-launch"}))]
        (submit-at! runtime 0 :modulation-start {:id :random :seed 7 :every {:beats 1/4} :params [:draw :wave]})
        (submit-at! runtime 1 :modulation-bind
                    {:instance-id id :param :wave
                     :binding {:type :lfo :waveform :test-saw :period {:beats 1}
                               :phase-reference :transport :from 0.1 :to 0.9}})
        (show/tick! runtime 124)
        (let [before @(:state runtime)
              sent @packets
              committed (captured-state runtime id packets)]
          (when forecast?
            (let [request [{:id :prospective :effect-id :prospective
                            :params {:draw 0.5 :wave 0.5}
                            :prediction-launch {:params {:draw 0.8 :wave 0.6}}}]
                  no-live-sampling (fn [& _] (throw (ex-info "Forecast entered a live sampler" {})))]
              (is (not= (:random committed) (:lfo committed)))
              (is (= (:lfo committed) (get-in committed [:overrides :wave])))
              (with-redefs [modulation/advance no-live-sampling parameter-sources/sample no-live-sampling]
                (let [current (show/hypothetical-frame runtime [])
                      hypothetical (show/hypothetical-frame runtime request)
                      repeated (show/hypothetical-frame runtime request)
                      planner (prediction/frame (:model before) (frame/compile-patch fixtures) request 124)]
                  (is (= (:packet committed) (forecast-packet current)))
                  (is (= (forecast-packet hypothetical) (forecast-packet repeated)))
                  (is (= [61 76 0 0 204 153 0 0] (subvec (forecast-packet hypothetical) 0 8)))
                  (is (= [51 102 0 0 204 153 0 0] (subvec (forecast-packet planner) 0 8)))))
              (is (identical? before @(:state runtime)))
              (is (= sent @packets))))
          (show/tick! runtime 125)
          (let [next (captured-state runtime id packets)]
            (when forecast?
              (is (= (:packet next) (forecast-packet (show/hypothetical-frame runtime [])))))
            [committed next])))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-holds-committed-inputs-and-preserves-prospective-parameters
  (let [[committed next :as control] (exercise false)]
    (is (= control (exercise true)))
    (is (< (get-in committed [:rng :ticks]) (get-in next [:rng :ticks])))
    (is (not= (:lfo committed) (:lfo next)))
    (is (not= (:packet committed) (:packet next)))))

(def ^:private modulation-effect
  (update (definition :current) :outputs conj
          (fx/output :green {:op :fract :args [(fx/phase-accumulator :audit (fx/add 0.5 (fx/param :draw)))]})))

(def ^:private candidate-launch {:mode :persistent :params {:draw 0.8 :wave 0.6}})

(def ^:private candidate-effect
  (update (definition :prospective) :outputs conj
          (fx/output :green {:op :fract :args [(fx/phase-accumulator :audition 12.0)]})))

(def ^:private bar-offsets
  (conj (mapv (fn [i] {:beats (/ i 4)}) (range 1 16)) {:bars 1}))

(defn- one-bar-run [arm]
  (let [packets (atom [])
        runtime (virtual-show packets {:effects {:current modulation-effect
                                                  :prospective candidate-effect}})
        waveform (assoc (some #(when (= :saw (:id %)) %) (signals/builtin-waveforms)) :id :audit-saw)
        proposal [{:id :prospective :prediction-launch candidate-launch}]
        forecast (fn [offsets] (forecast-packet (show/hypothetical-frame runtime proposal {:offsets offsets})))]
    (try
      (submit-at! runtime 0 :waveform {:source (pr-str waveform)})
      (let [id (:instance-id (submit-at! runtime 0 :command
                                          {:op :cue/launch :cue-id :current :launch {:mode :persistent}
                                           :command-id "forecast-one-bar-current"}))
            sample (fn [] (assoc (captured-state runtime id packets)
                                 :phase (get-in @(:state runtime)
                                                [:model :instances id :state :tolglow.compiler.blocks/phases :audit :phase])))]
        (submit-at! runtime 0 :modulation-start {:id :audit-random :seed 7 :params [:draw] :every {:beats 1/4}
                                                 :select {:cue-ids [:current]}})
        (submit-at! runtime 1 :modulation-bind
                    {:instance-id id :param :wave
                     :binding {:type :lfo :waveform :audit-saw :period {:beats 1}
                               :phase-reference :transport :from 0.1 :to 0.9}})
        (show/tick! runtime 124)
        (let [next-packet (when (= :inspect arm)
                            (forecast-packet (show/hypothetical-frame runtime [] {:offsets [{:ms 1}]})))]
          (show/tick! runtime 125)
          (when next-packet
            (is (= (peek @packets) next-packet))))
        (let [snapshot @(:state runtime)
              before @packets
              owner-frame (frame/portable-frame (:output snapshot))
              {:keys [projections look-preview]}
              (when (= :inspect arm)
                (let [ordinary (prediction/frame (:model snapshot) (frame/compile-patch fixtures) [] 125)
                      expected (mapv forecast [[] (subvec bar-offsets 0 1) bar-offsets])
                      look (show/look runtime)
                      preview (show/hypothetical-look runtime proposal {:offsets bar-offsets})]
                  (is (= [51 102] (subvec (forecast-packet ordinary) 0 2)))
                  (is (= (peek before)
                         (forecast-packet (show/hypothetical-frame runtime [] {:offsets []}))))
                  (is (= (peek expected) (forecast bar-offsets)))
                  (is (= "ok" (get preview "status")))
                  (is (= look (get preview "baseline")))
                  (is (= {"look" (get preview "candidate")}
                         (observation/apply-delta {"look" look} preview)))
                  (is (some #(= ["look" "groups" "rows"] (vec (take 3 (second %))))
                            (get preview "changes")))
                  (is (identical? snapshot @(:state runtime)))
                  (is (= owner-frame (frame/portable-frame (:output @(:state runtime)))))
                  (is (= before @packets))
                  {:projections expected :look-preview preview}))]
          (if (= :launch arm)
            (submit-at! runtime 125 :command {:op :cue/launch :cue-id :prospective :launch candidate-launch
                                             :command-id "forecast-one-bar-candidate"})
            (show/tick! runtime 125))
          (let [samples (into [(sample)] (map (fn [time-ms] (show/tick! runtime time-ms) (sample)))
                              (range 250 2126 125))]
            {:predictions projections :samples samples :look-preview look-preview :committed-look (show/look runtime)})))
      (finally (show/stop! runtime)))))

(deftest timeline-matches-the-same-clock-and-one-bar-owner-packets
  (let [{:keys [samples predictions look-preview]} (one-bar-run :inspect)
        untouched (:samples (one-bar-run :untouched))
        {launched :samples committed :committed-look} (one-bar-run :launch)
        captured (mapv #(get-in launched [% :packet]) [0 1 16])]
    (is (= (dissoc committed "frame") (dissoc (get look-preview "candidate") "frame")))
    (is (= untouched samples))
    (is (= captured predictions))
    (is (= [233 77] (subvec (first captured) 0 2)))
    (is (= [204 153] (subvec (last captured) 4 6)))
    (is (= [0 5 85] (mapv #(nth % 6) captured)))
    (is (= (mapv :phase samples) (mapv :phase launched)))
    (is (apply < (map :phase samples)))
    (is (not= (:lfo (first samples)) (:lfo (second samples))))
    (is (= (mapv first (drop 2 (take 19 (iterate #(random/next-random (first %)) [7 nil]))))
           (mapv #(get-in % [:rng :seed]) samples)))))

(deftest timeline-samples-a-candidate-owned-controller-at-launch
  (doseq [[target dimmer-index] [[:prospective 4] [:current 0]]]
    (let [packets (atom [])
          external-target? (= target :current)
          effect (assoc (definition :prospective) :modulation
                        {:seed 31 :every {:beats 1} :params [:draw :wave]
                         :ranges {:draw [0.7 0.7] :wave [0.7 0.7]}
                         :select {:cue-ids [target]} :exclude-owner? external-target?})
          runtime (virtual-show packets {:effects {:current (definition :current) :prospective effect}})
          proposal [{:id :prospective}]
          forecast #(forecast-packet (show/hypothetical-frame runtime proposal {:offsets %}))]
      (try
        (when external-target?
          (let [id (:instance-id (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current}))]
            (submit-at! runtime 1 :modulation-bind
                        {:instance-id id :param :wave
                         :binding {:type :lfo :waveform :saw :period {:beats 1}
                                   :phase-reference :transport :from 0.4 :to 0.4}})))
        (show/tick! runtime 100)
        (let [snapshot @(:state runtime)
              sent @packets
              same-clock (forecast [])
              one-bar (forecast [{:bars 1}])]
          (is (= 179 (nth same-clock dimmer-index)))
          (when external-target?
            (is (= [51 102] (subvec (peek sent) 0 2)))
            (is (= [179 102] (subvec same-clock 0 2)) "The captured waveform still wins over random"))
          (is (identical? snapshot @(:state runtime)))
          (is (= sent @packets))
          (submit-at! runtime 100 :command {:op :cue/launch :cue-id :prospective})
          (is (= same-clock (peek @packets)))
          (show/tick! runtime 2100)
          (is (= one-bar (peek @packets))))
        (finally (show/stop! runtime))))))

(deftest timeline-reuses-resolved-variables-and-refuses-executable-inputs
  (let [packets (atom [])
        effect (update (definition :current) :outputs conj
                       (fx/output :blue {:op :variable :key :tone}))
        runtime (virtual-show packets {:effects {:current effect}})
        called (atom 0)
        callback #(swap! called inc)
        refusal (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo error (ex-data error))))]
    (try
      (submit-at! runtime 0 :command {:op :variable/set :variable :tone :value 0.25})
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current :launch {:mode :persistent}})
      (submit-at! runtime 0 :command
                  {:op :schedule/post :source {:adapter :repl :session-id "forecasts"}
                   :events [{:id "tone-ramp" :op :param/ramp :target :variable :variable :tone
                             :to 0.75 :over {:ms 1000}}]})
      (show/tick! runtime 500)
      (let [snapshot @(:state runtime)
            before @packets
            forecast #(forecast-packet (show/hypothetical-frame runtime [] {:offsets %}))]
        (is (= 0.25 (get-in snapshot [:model :variables :tone])))
        (is (= 128 (get (peek before) 3)))
        (is (= (peek before) (forecast [])))
        (is (= (peek before) (forecast [{:bars 1}])))
        (is (= {:code :forecast-input-unsupported :reason :nonportable-value :path [:frame-inputs]}
               (refusal #(prediction/committed-frame
                           (assoc-in snapshot [::prediction/owner-inputs :resolved-variables :tone] callback)
                           [] nil {:offsets [{:bars 1}]}))))
        (is (= :forecast-input-unsupported
               (:code (refusal #(show/hypothetical-frame runtime [{:id :current :params {:draw callback}}]
                                                         {:offsets []})))))
        (is (= "nonportable-value"
               (get (show/hypothetical-look runtime [{:id :current :params {:draw callback}}]) "reason")))
        (is (= :invalid-forecast-offsets (:code (refusal #(forecast [{:beats 1} {:beats 1}])))))
        (is (zero? @called))
        (is (identical? snapshot @(:state runtime)))
        (is (= before @packets)))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-keeps-the-revisions-and-inputs-from-a-rejected-reload
  (let [packets (atom [])
        runtime (virtual-show packets)
        rejected (assoc (definition :current) :version 2
                        :params {:divisor (assoc level :default 0.0)}
                        :outputs {:dimmer (fx/divide 0.5 (fx/param :divisor))})
        deferred (fx/effect :prospective {:targets [:prospective] :version 2 :params {:draw level}}
                   (fx/intensity (fx/param :draw)) (fx/output :red 0.9))]
    (try
      (let [[failed-id deferred-id]
            (mapv (fn [id]
                    (:instance-id (submit-at! runtime 0 :command
                                              {:op :cue/launch :cue-id id :command-id (str "reload-test-" (name id))
                                               :launch {:reload-policy :preserve-state}})))
                  [:current :prospective])]
        (submit-at! runtime 1 :modulation-bind
                    {:instance-id deferred-id :param :wave
                     :binding {:type :lfo :waveform :saw :period {:beats 1}
                               :phase-reference :transport :from 0.1 :to 0.9}})
        (show/tick! runtime 124)
        (let [receipts (mapv #(show/submit! runtime :definition {:kind :effects :definition %}) [rejected deferred])]
          (show/tick! runtime 125)
          (is (= [:accepted :accepted] (mapv #(:status (deref % 2000 nil)) receipts))))
        (let [{:keys [model resolved-param-overrides] :as snapshot} @(:state runtime)
              failed (get-in model [:instances failed-id])
              held (get-in model [:instances deferred-id])
              sent @packets
              cached @(:patch runtime)
              equal-fixtures (mapv identity (get-in model [:rig :fixtures]))
              ordinary (prediction/frame model (frame/compile-patch fixtures) [] 125)]
          (is (= [1 2] [(:effect-version failed) (get-in failed [:reload-fault :effect-version])]))
          (is (= [1 nil 2] [(:effect-version held) (:reload-fault held)
                            (get-in model [:registry :effects :prospective :version])]))
          (is (= 0.30000000000000004 (get-in resolved-param-overrides [deferred-id :wave])))
          (is (= [51 77 0 0] (subvec (peek sent) 4 8)))
          (is (= [51 230 0 0] (subvec (forecast-packet ordinary) 4 8)))
          (is (= (peek sent) (forecast-packet (show/hypothetical-frame runtime []))))
          (is (= [204 230 0 0]
                 (subvec (forecast-packet (show/hypothetical-frame runtime
                                            [{:id :prospective :effect-id :prospective
                                              :prediction-launch {:params {:draw 0.8}}}])) 4 8)))
          (is (identical? (:fixtures cached) (get-in model [:rig :fixtures])))
          (with-redefs [frame/compile-patch (fn [_] (throw (ex-info "Compiled the same fixture vector again" {})))]
            (is (= (peek sent) (forecast-packet (show/hypothetical-frame runtime [])))))
          (is (and (= (:fixtures cached) equal-fixtures) (not (identical? (:fixtures cached) equal-fixtures))))
          (is (= (peek sent) (forecast-packet (prediction/committed-frame snapshot []
                                                {:fixtures equal-fixtures :compiled ::wrong-patch}))))
          (is (identical? snapshot @(:state runtime)))
          (is (= sent @packets))))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-uses-the-group-level-and-master-sampled-by-the-owner
  (let [packets (atom [])
        runtime (virtual-show packets)
        launch {:params {:draw 1.0}}
        proposal [{:id :prospective :prediction-launch launch}]
        preview #(forecast-packet (show/hypothetical-frame runtime %))
        compare-level (fn [expected]
                        (let [before @(:state runtime)
                              sent @packets
                              hypothetical (preview proposal)]
                          (is (= (peek sent) (preview [])))
                          (is (= expected (mapv hypothetical [0 4]))
                              (pr-str (select-keys (:model before) [:time-ms :master])))
                          (is (identical? before @(:state runtime)))
                          (is (= sent @packets))
                          hypothetical))]
    (try
      (submit-at! runtime 0 :command
                  {:op :effect-groups/configure
                   :config {:manual [{:id :both :cue-ids [:current :prospective] :level 0.0}]}})
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current :launch launch})
      ;; With no contribution, these RGB fixtures default their dimmers to full
      ;; while all three emitter channels remain dark.
      (let [muted (compare-level [255 255])]
        (is (= [0 0 0 0 0 0] (mapv muted [1 2 3 5 6 7]))))
      (submit-at! runtime 0 :command {:op :effect-groups/level-set :channel-id [:manual :both] :value 0.5})
      (compare-level [128 128])
      (submit-at! runtime 0 :command {:op :effect-groups/level-set :channel-id [:manual :both] :value 1.0})
      (compare-level [255 255])
      (submit-at! runtime 100 :command
                  {:op :schedule/post :source {:adapter :repl :session-id "forecast-test"}
                   :events [{:id "fade" :op :param/ramp :target :master :to 0.0 :over {:ms 1000}}]})
      (show/tick! runtime 600)
      (is (= 1.0 (get-in @(:state runtime) [:model :master])))
      (compare-level [128 128])
      (submit-at! runtime 700 :command {:op :master/set :value 0.0})
      (compare-level [0 0])
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-samples-the-attack-of-the-admitted-pinned-effect
  (let [packets (atom [])
        pinned (fx/effect :prospective {:targets [:prospective] :envelope {:attack {:ms 250}}}
                 (fx/intensity 1.0) (fx/output :red 0.4))
        latest (assoc pinned :version 2 :envelope {:attack {:ms 5}})
        runtime (virtual-show packets {:effects {:prospective latest}
                                       :cues {:prospective (assoc (cue :prospective) :effect-version 1)}
                                       :versions {[:effects :prospective 1] pinned}})
        proposal [{:id :prospective :effect-id :prospective}]]
    (try
      (show/tick! runtime 100)
      (let [before @(:state runtime)
            forecast (forecast-packet (show/hypothetical-frame runtime proposal))
            planner (forecast-packet (prediction/frame (:model before) (frame/compile-patch fixtures) proposal 100))]
        (is (= 255 (nth forecast 4)))
        (is (= 5 (nth planner 4)))
        (is (identical? before @(:state runtime)))
        (let [id (:instance-id (submit-at! runtime 100 :command {:op :cue/launch :cue-id :prospective}))]
          (is (= 1 (get-in @(:state runtime) [:model :instances id :effect-version]))))
        (show/tick! runtime 350)
        (is (= (peek @packets) forecast)))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-holds-the-effect-clocks-while-stopped
  (let [packets (atom [])
        oscillator (fx/effect :current {:targets [:current]}
                     (fx/intensity 1.0)
                     (fx/output :red {:op :fract :args [(fx/phase-accumulator :phase 1.0
                                                         {:phase-reference :transport})]}))
        other (fx/effect :prospective {:targets [:prospective] :envelope {:attack {:ms 250}}}
                (fx/intensity 1.0) (fx/output :red 0.4))
        runtime (virtual-show packets {:effects {:current oscillator :prospective other}})]
    (try
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current})
      (show/tick! runtime 125)
      (submit-at! runtime 125 :command {:op :transport/set :transport {:playing? false}})
      (let [before @(:state runtime)
            sent @packets
            forecast (forecast-packet (show/hypothetical-frame runtime [{:id :prospective}]))]
        (is (= 64 (get-in (peek sent) [1])))
        (is (= (peek sent) (forecast-packet (show/hypothetical-frame runtime []))))
        (is (= [64 0] (mapv forecast [1 4])))
        (is (identical? before @(:state runtime)))
        (is (= sent @packets))
        (submit-at! runtime 125 :command {:op :cue/launch :cue-id :prospective})
        (show/tick! runtime 375)
        (is (= (peek @packets) forecast)))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-uses-the-ambient-look-until-transport-resumes
  (let [packets (atom [])
        runtime (virtual-show packets)
        launch {:params {:draw 0.8 :wave 0.6}}
        proposal [{:id :prospective :prediction-launch launch}]]
    (try
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current})
      (submit-at! runtime 0 :settings {:scope :output
                                      :values {:pause-look {:mode :ambient :level 0.1 :color [0.0 0.25 0.0]}}})
      (submit-at! runtime 0 :command {:op :transport/set :transport {:playing? false}})
      (let [committed @(:state runtime)
            sent @packets
            ambient (peek sent)]
        (is (= [26 0 64 0 26 0 64 0] (subvec ambient 0 8)))
        (is (= ambient (forecast-packet (show/hypothetical-frame runtime []))))
        (is (= ambient (forecast-packet (show/hypothetical-frame runtime proposal))))
        (is (identical? committed @(:state runtime)))
        (is (= sent @packets)))
      (submit-at! runtime 100 :command {:op :transport/set :transport {:playing? true}})
      (let [forecast (forecast-packet (show/hypothetical-frame runtime proposal))]
        (is (= [51 102 0 0 204 153 0 0] (subvec forecast 0 8)))
        (submit-at! runtime 100 :command {:op :cue/launch :cue-id :prospective :launch launch})
        (is (= (peek @packets) forecast)))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-applies-the-authored-response-to-running-and-proposed-cues
  (let [packets (atom [])
        runtime (virtual-show packets)
        preview (fn [proposals] (forecast-packet (show/hypothetical-frame runtime proposals)))
        proposal [{:id :prospective :params {:draw 0.8}}]
        mute {:id :mute :params [:draw] :operation :multiply :range [0.0 0.0]}]
    (try
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current})
      (submit-at! runtime 0 :response mute)
      (let [snapshot @(:state runtime)
            sent @packets]
        (is (zero? (get (peek sent) 0)))
        (is (= (peek sent) (preview [])))
        (is (= [0 0] (mapv (preview proposal) [0 4])))
        (is (identical? snapshot @(:state runtime)))
        (is (= sent @packets)))
      (submit-at! runtime 1 :response-delete {:id :mute})
      (is (nil? (::prediction/authored-response @(:state runtime))))
      (is (= (peek @packets) (preview [])))
      (is (= [51 204] (mapv (preview proposal) [0 4])))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-reuses-the-owner-response-with-held-and-paused-clocks
  (let [packets (atom [])
        runtime (virtual-show packets)
        check-preview (fn [proposals]
                        (let [snapshot @(:state runtime)
                              cached @(:response-cache runtime)
                              sent @packets
                              compile! (fn [_] (throw (ex-info "Forecast recompiled the owner response" {})))]
                          (is (identical? (:middleware cached) (::prediction/authored-response snapshot)))
                          (with-redefs [response/compile-middleware compile!]
                            (is (= (peek sent) (forecast-packet (show/hypothetical-frame runtime []))))
                            (let [a (forecast-packet (show/hypothetical-frame runtime proposals))]
                              (is (= a (forecast-packet (show/hypothetical-frame runtime proposals))))
                              (is (identical? snapshot @(:state runtime)))
                              (is (identical? cached @(:response-cache runtime)))
                              (is (= sent @packets))
                              a))))]
    (try
      (let [id (:instance-id (submit-at! runtime 0 :command
                                        {:op :cue/launch :cue-id :current :launch {:params {:draw 1.0}}}))]
        (submit-at! runtime 0 :response {:id :swell :params [:draw] :envelope {:attack {:ms 4000}}})
        (submit-at! runtime 1 :modulation-bind
                    {:instance-id id :param :draw
                     :binding {:type :lfo :waveform :saw :period {:beats 1}
                               :phase-reference :transport :from 0.8 :to 0.8}})
        (show/tick! runtime 1000)
        (is (= 0.8 (get-in @(:state runtime) [:resolved-param-overrides id :draw])))
        (is (= 1.0 (get-in @(:state runtime) [:model :instances id :params :draw])))
        (is (= [51 51] (mapv (check-preview [{:id :prospective :params {:draw 0.8}}]) [0 4])))
        (submit-at! runtime 1100 :command {:op :instance/pause :instance-id id})
        (let [held (get (peek @packets) 0)]
          (show/tick! runtime 1500)
          (is (= held (get (check-preview []) 0)))
          (submit-at! runtime 2000 :command {:op :transport/set :transport {:playing? false}})
          (show/tick! runtime 5000)
          (is (= held (get (check-preview []) 0)))
          (submit-at! runtime 5000 :command {:op :transport/set :transport {:playing? true}})
          (show/tick! runtime 6000)
          (is (= held (get (check-preview []) 0)))
          (submit-at! runtime 6000 :command {:op :instance/resume :instance-id id})
          (show/tick! runtime 6100)
          (is (< held (get (check-preview []) 0)))))
      (finally (show/stop! runtime)))))

(deftest hypothetical-frame-refuses-a-stale-or-missing-owner-render
  (let [packets (atom [])
        runtime (virtual-show packets)
        preview (fn [] (show/hypothetical-look runtime [{:id :prospective}]))
        unavailable (fn []
                      (try (show/hypothetical-frame runtime []) nil
                           (catch clojure.lang.ExceptionInfo error (ex-data error))))]
    (try
      (is (= {:code :forecast-snapshot-unavailable :reason :awaiting-committed-frame} (unavailable)))
      (is (= "awaiting-committed-frame" (get (preview) "reason")))
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current})
      (let [old-output (:output @(:state runtime))]
        (with-redefs-fn {#'show/render-frame (fn [& _] (throw (ex-info "Injected owner frame failure" {})))}
          #(submit-at! runtime 1 :command {:op :master/set :value 0.5}))
        (is (identical? old-output (:output @(:state runtime))))
        (is (= 0.5 (get-in @(:state runtime) [:model :master])))
        (is (= {:code :forecast-snapshot-unavailable :reason :frame-render-failed} (unavailable)))
        (let [result (preview)]
          (is (= "unavailable" (get result "status")))
          (is (= "frame-render-failed" (get result "reason")))
          (is (nil? (get result "candidate")))))
      (show/tick! runtime 2)
      (is (= (peek @packets) (forecast-packet (show/hypothetical-frame runtime []))))
      (finally (show/stop! runtime)))))

(deftest measured-preview-shares-one-capture-with-the-agent-and-studio
  (let [packets (atom [])
        runtime (virtual-show packets)
        controls {:cue-id "prospective" :params {:draw 0.8 :wave 0.6} :offsets [{:bars 1}]}
        inspect (fn [] (show/hypothetical-look runtime [{:id :prospective :params (:params controls)}]
                                               (select-keys controls [:offsets])))]
    (try
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current})
      (submit-at! runtime 1 :settings {:scope :lighting-activity :values {:enabled? true}})
      (show/tick! runtime 125)
      (let [state @(:state runtime)
            sent @packets
            expected (inspect)
            handler (studio/handler runtime)
            preview-post #(handler {:request-method :post :uri "/api/agent/observation/preview"
                                    :headers {"host" "localhost" "content-type" "application/json"}
                                    :body (java.io.StringReader. (json/write-str %))})
            response (preview-post controls)]
        (is (= "tolglow-look-preview/1" (get expected "schema")))
        (is (= "ok" (get expected "status")))
        (is (= (get-in state [:model :frame-number]) (get-in expected ["id" "frame"])))
        (is (= (get expected "v") (get-in expected ["candidate" "v"])))
        (is (number? (get-in (show/look runtime) ["meters" "activity"])))
        (is (not-any? #(contains? (get-in expected [% "meters"]) "activity") ["baseline" "candidate"]))
        (with-redefs [activity/advance-meter (fn [& _] (throw (ex-info "Preview sampled stage activity" {})))]
          (is (= expected (show/dispatch-tool! runtime "preview_look" controls {}))))
        (is (= 200 (:status response)))
        (is (= expected (json/read-str (:body response))))
        (with-redefs [prediction/committed-look-frame
                      (fn [snapshot cues patch options]
                        (prediction/committed-frame snapshot cues patch (merge {:offsets []} options)))]
          (is (= expected (inspect))))
        (let [invalid (assoc controls :cue-id "~0123456789ab")
              refused (show/dispatch-tool! runtime "preview_look" invalid {})]
          (is (= :unresolved-id (:code refused)))
          (is (= (json/read-str (json/write-str refused)) (json/read-str (:body (preview-post invalid))))))
        (is (= "unavailable" (get (json/read-str (:body (preview-post (assoc controls :cue-id "unknown-cue")))) "status")))
        (let [invalid (json/read-str (:body (preview-post (assoc controls :extra true))))]
          (is (= "invalid-look-preview" (get invalid "code"))))
        (is (= "ok" (get (show/dispatch-tool! runtime "preview_look" (assoc controls :offsets [{:ms 125}]) {}) "status")))
        (with-redefs-fn {#'observation/max-look-preview-bytes 128}
          #(let [result (inspect)]
             (is (= (get expected "id") (get result "id")))
             (is (= "look-preview-too-large" (get result "reason")))
             (is (nil? (get result "changes")))))
        (is (identical? state @(:state runtime)))
        (is (= sent @packets))
        (doseq [offset [{:beats 0} {:bars 1.0e308} {:bars Long/MAX_VALUE}]]
          (is (= "invalid-forecast-offsets"
                 (get (show/dispatch-tool! runtime "preview_look" (assoc controls :offsets [offset]) {}) "reason"))))
        (let [forecast prediction/committed-look-frame]
          (with-redefs [prediction/committed-look-frame
                        (fn [snapshot cues patch options]
                          (submit-at! runtime 250 :command {:op :master/set :value 0.1})
                          (forecast snapshot cues patch options))]
            (is (= expected (inspect)) "The baseline stays with the captured model while another tick commits")))
        (is (not= (get-in expected ["baseline" "meters" "level"]) (get-in (show/look runtime) ["meters" "level"]))))
      (finally (show/stop! runtime)))))
