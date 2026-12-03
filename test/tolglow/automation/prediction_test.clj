(ns tolglow.automation.prediction-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as frame]
            [afterglow.runtime.replay :as replay]
            [clojure.test :refer [deftest is]]
            [tolglow.automation.prediction :as prediction]
            [tolglow.effects :as fx]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.modulation :as modulation]
            [tolglow.show :as show]
            [tolglow.signals :as signals]))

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

(defn- virtual-show [packets]
  (let [ids [:current :prospective]
        model (control/new-show {:show-id :prediction-test :rig {:fixtures fixtures}
                                 :registry {:effects (zipmap ids (map definition ids))
                                            :cues (zipmap ids (map cue ids))}})]
    (show/create-runtime {:model model :recovery false :workspace-options nil :workers 1
                          :worker-timeout-ms 10000 :effect-log! (fn [_])
                          :sink {:send! (fn [universes _]
                                          (swap! packets conj (mapv #(bit-and 255 %) (get universes 1))))}})))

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
