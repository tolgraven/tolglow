(ns forecast-purity-repl-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as frame]
            [afterglow.runtime.replay :as replay]
            [clojure.test :as t :refer [deftest is]]
            [tolglow.automation.launch-params :as launch-params]
            [tolglow.automation.prediction :as prediction]
            [tolglow.automation.random :as random]
            [tolglow.compiler :as compiler]
            [tolglow.demo :as demo]
            [tolglow.effects :as fx]
            [tolglow.oscillator :as oscillator]
            [tolglow.rig.capability-substitution :as fallback]
            [tolglow.show :as show]
            [tolglow.signals :as signals]))

(def level {:type :number :default 0.2 :bounds [0.0 1.0] :random {:enabled? true}})
(def phase-level {:type :number :default 0.4 :bounds [0.0 1.0]})
(def head (assoc (first (demo/fixtures)) :id :head :zoom-range-deg [52 20]))
(def source-head (assoc head :id :source :zoom-range-deg [10 50]))
(def live-effect
  (fx/effect :live {:params {:draw level :wave phase-level}}
    (fx/intensity (fx/param :draw))
    (fx/output :red (fx/param :wave))
    (fx/output :green {:op :fract :args [(fx/phase-accumulator :audit (fx/add 0.5 (fx/param :draw)))]})))
(def live-cue {:id :live :effect-id :live :version 1})
(def preview-effect
  (fx/effect :preview {:params {:level level}}
    (fx/color [0.4 0.1 0.0])
    (fx/intensity (fx/multiply (fx/param :level)
                             (fx/sine {:period {:beats 1} :phase-reference :transport})))
    (fx/zoom 0.75)))
(def preview-cue {:id :preview :effect-id :preview :version 1})
(def preview-request {:attribute :zoom :source-head source-head :target-id :head
                      :effect preview-effect :cue preview-cue})
(def binding-spec {:type :lfo :waveform :audit-saw :period {:beats 1}
                   :phase-reference :transport :from 0.1 :to 0.9})
(def custom-waveform
  (assoc (some #(when (= :saw (:id %)) %) (signals/builtin-waveforms))
         :id :audit-saw :name "Audit saw"))
(def patch (frame/compile-patch [head]))

(defn apply-at! [rt at type payload]
  (let [receipt (show/submit! rt type payload)]
    (show/tick! rt at)
    (let [ack (deref receipt 2000 {:status :timeout})]
      (when-not (= :accepted (:status ack))
        (throw (ex-info "Virtual command did not commit" {:type type :ack ack})))
      ack)))

(defn channel-sample [frame]
  (select-keys (get-in (frame/portable-frame frame) [:values :head :channels]) [:dimmer :red :green]))

(defn sample [rt id captured]
  (let [{:keys [model parameter-samples modulation-view]} @(:state rt)
        controller (first (get-in model [:modulation :controllers]))
        clock (:transport model)]
    {:model-digest (replay/digest (:model (show/export-show rt)))
     :time-ms (:time-ms model)
     :beat (:beat clock)
     :seed (:seed controller)
     :tick (:ticks controller)
     :next-beat (:next-beat controller)
     :random-level (get-in modulation-view [:overrides id :draw])
     :lfo-level (get-in parameter-samples [:overrides id :wave])
     :lfo-phase (oscillator/phase binding-spec clock nil nil)
     :accumulated-phase (get-in model [:instances id :state :tolglow.compiler.blocks/phases :audit :phase])
     :dmx-digest (replay/digest (peek @captured))
     :dmx-prefix (subvec (peek @captured) 0 5)}))

(defn run-virtual [preview?]
  (let [captured (atom [])
        model (control/new-show {:show-id :forecast-audit :rig {:fixtures [head]}
                                 :registry {:effects {:live live-effect} :cues {:live live-cue}}})
        rt (show/create-runtime {:model model :recovery false :workspace-options nil :workers 1
                                 :worker-timeout-ms 10000
                                 :sink {:send! (fn [universes _]
                                                 (swap! captured conj (mapv #(bit-and 255 %) (get universes 1))))}})]
    (try
      (apply-at! rt 0 :waveform {:source (pr-str custom-waveform)})
      (let [id (:instance-id (apply-at! rt 0 :command {:op :cue/launch :cue-id :live :command-id "forecast-audit-launch"}))]
        (apply-at! rt 0 :modulation-start {:id :audit-random :seed 7 :every {:beats 1/4} :params [:draw]})
        (apply-at! rt 1 :modulation-bind {:instance-id id :param :wave :binding binding-spec})
        (show/tick! rt 124)
        (let [before @(:state rt)
              before-capture @captured
              anchor (sample rt id captured)
              previews (when preview?
                         (let [frozen (:model (show/export-show rt))
                               candidates (mapv (fn [_] (fallback/candidates frozen preview-request)) (range 4))
                               active-forecasts (mapv (fn [_] (prediction/frame (:model before) patch [] 124)) (range 4))
                               forecast-input (-> frozen
                                                  (assoc :instances {} :assignments [])
                                                  (assoc-in [:registry :effects :preview] preview-effect)
                                                  (assoc-in [:registry :cues :preview] preview-cue))
                               explicit-params (mapv (fn [level]
                                                       (prediction/frame forecast-input patch
                                                                         [{:id :preview :effect-id :preview
                                                                           :prediction-launch {:params {:level level}}}] 124))
                                                     [0.2 0.8])]
                           (is (apply = candidates))
                           (is (= :preserve-degrees (get-in candidates [0 :default])))
                           (is (every? #(= (channel-sample (first active-forecasts)) (channel-sample %)) active-forecasts))
                           (is (< (get-in explicit-params [0 :values :head :intensity])
                                  (get-in explicit-params [1 :values :head :intensity])))
                           (is (identical? before @(:state rt)))
                           (is (= before-capture @captured))
                           (is (= anchor (sample rt id captured)))
                           {:active (channel-sample (first active-forecasts))
                            :active-dmx (subvec (get-in (frame/portable-frame (first active-forecasts)) [:universes 1]) 0 5)
                            :candidate (get-in candidates [0 :candidates 0 :predicted-look :intensity])
                            :explicit (mapv #(get-in % [:values :head :intensity]) explicit-params)}))
              next (mapv (fn [at]
                           (show/tick! rt at)
                           (sample rt id captured)) [125 250 375 500])]
          {:anchor anchor :next next :previews previews}))
      (finally (show/stop! rt)))))

(deftest read-only-forecasts-preserve-the-next-draw-and-registered-waveform-phase
  (let [control (run-virtual false)
        forecast (run-virtual true)
        samples (into [(:anchor forecast)] (:next forecast))
        summarize (fn [run]
                    (mapv #(select-keys % [:time-ms :seed :tick :random-level :lfo-phase :lfo-level
                                           :accumulated-phase :dmx-prefix :dmx-digest :model-digest])
                          (into [(:anchor run)] (:next run))))
        draws (rest (take 6 (iterate #(random/next-random (first %)) [7 nil])))]
    (is (= (dissoc control :previews) (dissoc forecast :previews)))
    (is (= [1 2 3 4 5] (mapv :tick samples)))
    (is (= (vec draws) (mapv (juxt :seed :random-level) samples)))
    (is (every? true? (map (fn [{:keys [lfo-level lfo-phase]}]
                             (< (abs (- lfo-level (+ 0.1 (* 0.8 (mod lfo-phase 1.0))))) 1.0e-12)) samples)))
    (is (apply < (map :accumulated-phase samples)))
    (is (= 5 (count (distinct (map :dmx-digest samples)))))
    (is (= {:dimmer 0.2 :red 0.4} (select-keys (get-in forecast [:previews :active]) [:dimmer :red])))
    (is (= [51 102] (subvec (get-in forecast [:previews :active-dmx]) 0 2)))
    (is (= [233 77] (subvec (get-in forecast [:next 0 :dmx-prefix]) 0 2)))
    (prn {:control (summarize control)})
    (prn {:after-previews (summarize forecast)})
    (prn {:candidate-previews (:previews forecast)})))

(deftest planner-parameters-are-explicit-and-external-functions-are-not-forecast-inputs
  (let [cue {:id :preview :effect-id :preview :version 1}
        config {:params [:level]}
        choice (fn [tick] (launch-params/choose preview-effect cue config 42 tick {}))
        observed (atom 0)
        hostile-definition (assoc-in preview-effect [:outputs 0 :value] (fn [_] (swap! observed inc)))
        errors (compiler/definition-errors :effects hostile-definition {:publication? true})
        model (control/new-show {:show-id :forecast-audit :rig {:fixtures [head]}})
        result (fallback/candidates model (assoc preview-request :effect hostile-definition))]
    (is (= (choice 4) (choice 4)))
    (is (not= (choice 4) (choice 5)))
    (is (some #(re-find #"portable" (:message %)) errors))
    (is (= :invalid-effect (:reason result)))
    (is (empty? (:candidates result)))
    (is (zero? @observed))
    (prn {:explicit-planner-ticks (mapv choice [4 5]) :external-function-status (:reason result)})))

(let [{:keys [fail error]} (t/run-tests)]
  (shutdown-agents)
  (System/exit (if (zero? (+ fail error)) 0 1)))
