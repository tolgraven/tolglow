(ns tolglow.perf.effect-samples-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.composition :as composition]
            [tolglow.demo :as demo]
            [tolglow.perf.effect-samples :as samples]
            [tolglow.show :as show]))

(deftest reports-work-done-before-the-next-stride-takes-effect
  (let [row {:slot 142 :ready-at-ms 3500}
        entry {:version [:wash 1 1] :sampled-at 7 :evaluations 10 :stride 4}
        state {:model {:epoch 2}
               :cadence {:state {:epoch 2 :frame 7 :effects {"i" entry}}}}
        window {:unit :ms :span 50 :origin (double-array 12)}
        observed #(get-in (samples/capture row %) [:effect-sampling "i"])
        tween (-> state (assoc-in [:cadence :state :frame] 8)
                  (assoc-in [:keyframes "i"] window))]
    (is (= {:effect-id :wash :outcome :direct :evaluations 10 :next-stride 4} (observed state)))
    (is (= {:effect-id :wash :outcome :interpolated :evaluations 10 :next-stride 4
            :interval {:unit :ms :span 50}} (observed tween)))
    (is (= :endpoint (:outcome (observed (assoc-in state [:keyframes "i"] window)))))
    (is (= :forecast-fallback
           (:outcome (observed (assoc-in tween [:keyframes "i" :forecast-failed?] true)))))
    (is (= row (samples/capture row (assoc-in state [:model :epoch] 3))))
    (is (= {:slot 143} (samples/capture {:slot 143} state)))
    (is (= {:wash {:direct 1 :interpolated 1}}
           (samples/summarize [(samples/capture row state) {:slot 143} (samples/capture row tween)])))))

(deftest retained-literal-output-is-distinct-from-interpolation
  (let [output [{:kind :assignments :assignments [{:target-id "left" :attribute :color :value [0.2 0.5 0.8]}]}]
        window {:unit :ms :span 50 :origin output :target output :result output}
        state {:model {:epoch 1 :frame-number 8}
               :cadence {:state {:epoch 1 :frame 8 :effects {"i" {:version [:wash 1 1]
                                                                 :evaluations 4 :stride 2 :sampled-at 7}}}
                         :observed-samples {:frame-number 8 :samples {}}}
               :keyframes {"i" window}}
        render {:slot 42 :ready-at-ms 1050}
        observe (fn [s] (get-in (samples/capture render s) [:effect-sampling "i"]))
        retained (observe state)
        sampled (-> state
                    (assoc-in [:cadence :state :effects "i" :sampled-at] 8)
                    (assoc-in [:cadence :observed-samples :samples "i" :calls] 1))
        same-value (mapv identity output)]
    (is (not (identical? output same-value)))
    (is (= [:constant-reused 0] ((juxt :outcome :calls-this-render) retained)))
    (is (= [:endpoint 1] ((juxt :outcome :calls-this-render) (observe sampled))))
    (is (= :interpolated (:outcome (observe (assoc-in state [:keyframes "i" :result] same-value)))))
    (is (= {:wash {:constant-reused 1}}
           (samples/summarize [(samples/capture render state)])))))

(deftest real-output-changes-between-observed-endpoints
  (let [effect {:id :ramp :version 1 :keyframes {:interval {:beats 1}}
                :outputs {:color [1 1 1] :dimmer {:op :beat}}}
        model (-> (demo/model)
                  (assoc-in [:registry :effects :ramp] effect)
                  (assoc-in [:registry :cues :ramp] {:id :ramp :version 1 :effect-id :ramp}))
        host (assoc (show/create-runtime {:model model :workspace-options nil :batch? true
                                         :adaptive-keyframes {:enabled? true :max-stride 1}})
                    :capture-effect-samples? true)]
    (try
      (let [receipt (show/submit! host {:op :cue/launch :cue-id :ramp})
            observe (fn [at]
                      (show/tick! host at)
                      (let [state @(:state host)
                            id (:instance-id (deref receipt 1000 nil))
                            row (samples/capture {:ready-at-ms at} state)]
                        [(get-in row [:effect-sampling id])
                         (bit-and 255 (aget ^bytes (get-in state [:output :universes 1]) 0))]))
            [start dark] (observe 0)
            [tween brighter] (observe 125)]
        (is (= :endpoint (:outcome start)))
        (is (= :interpolated (:outcome tween)))
        (is (pos? (:evaluations start)))
        (is (= (:evaluations start) (:calls-this-render start)))
        (is (zero? (:calls-this-render tween)))
        (is (= (:evaluations start) (:evaluations tween)))
        (is (< dark brighter)))
      (finally (show/stop! host)))))

(deftest a-sequence-can-launch-and-retire-an-effect-in-one-render
  (doseq [another-effect? [false true]]
    (let [effect {:id :flash-sample :version 1 :outputs {:color [1 1 1] :dimmer 1}}
          model (-> (demo/model)
                    (assoc-in [:registry :effects :flash-sample] effect)
                    (assoc-in [:registry :cues :flash-sample] {:id :flash-sample :effect-id :flash-sample})
                    (composition/save {:id :capture :mode :sequence :timebase :ms
                                       :slots [{:cue-id :flash-sample :duration {:ms 100}}]})
                    (composition/start :capture 0))
          runtime (show/create-runtime {:model model :workers 2 :workspace-options nil
                                        :adaptive-keyframes {:enabled? true}})
          measured (-> runtime
                       (assoc :capture-effect-samples? true)
                       (update :compile
                               (fn [compile-step]
                                 (fn [definition]
                                   (let [step (compile-step definition)]
                                     (if (= :flash-sample (:id definition))
                                       (fn [context] (assoc (step context) :done? true))
                                       step))))))]
      (try
        (is (empty? (:instances model)))
        (when another-effect?
          (show/submit! measured {:op :cue/launch :cue-id :ember}))
        (show/tick! measured 0)
        (let [state @(:state measured)
              frame (samples/capture {:ready-at-ms 0} state)
              observed (vals (:effect-sampling frame))]
          (is (= [{:effect-id :flash-sample :outcome :retired-sampled :calls-this-render 1}]
                 (filterv #(= :retired-sampled (:outcome %)) observed)))
          (is (not-any? #(= :flash-sample (:effect-id %)) (vals (get-in state [:model :instances])))))
        (finally (show/stop! runtime))))))

(deftest final-worker-call-survives-in-the-frame-report
  (let [effect {:id :one-shot :version 1 :outputs {:color [1 1 1] :dimmer 1}}
        model (-> (demo/model)
                  (assoc-in [:registry :effects :one-shot] effect)
                  (assoc-in [:registry :cues :one-shot] {:id :one-shot :version 1 :effect-id :one-shot}))
        calls (atom 0)
        host (show/create-runtime {:model model :workers 2 :workspace-options nil
                                   :adaptive-keyframes {:enabled? true}})
        compile-step (:compile host)
        work (assoc host :capture-effect-samples? true
                    :compile (fn [definition]
                               (let [step (compile-step definition)]
                                 (fn [ctx]
                                   (swap! calls inc)
                                   (assoc (step ctx) :done? true)))))]
    (try
      (let [launch (show/submit! work {:op :cue/launch :cue-id :one-shot})]
        (show/tick! work 0)
        (let [id (:instance-id (deref launch 1000 nil))
              state @(:state work)
              row (samples/capture {:ready-at-ms 0} state)]
          (is (= 1 @calls))
          (is (nil? (get-in state [:model :instances id])))
          (is (= 255 (bit-and 255 (aget ^bytes (get-in state [:output :universes 1]) 0))))
          (is (= {:effect-id :one-shot :outcome :retired-sampled :calls-this-render 1}
                 (get-in row [:effect-sampling id])))
          (is (= {:one-shot {:retired-sampled 1}} (samples/summarize [row])))
          (is (empty? (:effect-sampling
                       (samples/capture {:ready-at-ms 0}
                                        (assoc-in state [:cadence :observed-samples :samples] {})))))
          (show/tick! work 25)
          (is (nil? (get-in (samples/capture {:ready-at-ms 25} @(:state work))
                            [:effect-sampling id])))))
      (finally (show/stop! host)))))
