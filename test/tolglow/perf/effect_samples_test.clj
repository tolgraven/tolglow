(ns tolglow.perf.effect-samples-test
  (:require [afterglow.control.model :as control]
            [afterglow.runtime.cadence :as cadence]
            [afterglow.runtime.engine :as engine]
            [afterglow.runtime.keyframes :as keyframes]
            [afterglow.runtime.keyframes.storage :as storage]
            [clojure.test :refer [deftest is]]
            [tolglow.compiler.batch :as batch]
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
  (let [fixtures [{:id :left :universe 1 :address 1 :position [0.0 0.0 0.0]
                   :channels {:red 1 :green 2 :blue 3}}]
        wash {:id :wash :version 1 :outputs {:color [0.2 0.5 0.8]}}
        empty-show (control/new-show {:rig {:fixtures fixtures}
                                      :registry {:effects {:wash wash}
                                                 :cues {:wash {:id :wash :version 1 :effect-id :wash}}}})
        {:keys [model ack]} (control/apply-command empty-show {:op :cue/launch :cue-id :wash
                                                               :show-id (:show-id empty-show)
                                                               :epoch (:epoch empty-show)
                                                               :time-ms 0 :command-id :launch :source :test})
        id (:instance-id ack)
        compile-wash (batch/compiler-for-rig fixtures)
        advance (fn [compile prior time]
                  (let [{:keys [samples measure-effect]} (cadence/observer)
                        result (engine/advance (:model prior model)
                                               {:time-ms time :beat (/ time 500.0) :fixtures fixtures
                                                :keyframes (:keyframes prior) :measure-effect measure-effect
                                                :keyframe-intervals {id {:ms 100}}}
                                               compile)
                        frame (get-in result [:model :frame-number])
                        policy (cadence/advance (get-in prior [:cadence :state])
                                                {:epoch (:epoch model) :versions {id [:wash 1 1]}
                                                 :period-ms 25 :elapsed-ms 0 :samples @samples}
                                                cadence/defaults)]
                    (assoc result :cadence {:state policy
                                            :observed-samples {:frame-number frame :samples @samples}})))
        first-frame (advance compile-wash nil 0)
        held (advance compile-wash first-frame 25)
        rolled (advance compile-wash held 125)
        ordinary-compile (comp keyframes/predictable compile-wash)
        ordinary (advance ordinary-compile (advance ordinary-compile nil 0) 25)
        window (get-in held [:keyframes id])
        restored (storage/restore (storage/freeze window) fixtures (:epoch model))
        resumed (advance compile-wash (assoc-in held [:keyframes id] restored) 50)
        capture #(samples/capture {:slot 42 :ready-at-ms 1050} %)
        outcome #((juxt :outcome :calls-this-render) (get-in (capture %) [:effect-sampling id]))]
    (is (= :accepted (:status ack)))
    (is (every? #(true? (::keyframes/constant-window (meta (get-in % [:keyframes id]))))
                [first-frame held rolled resumed]))
    (is (nil? (::keyframes/constant-window (meta restored))))
    (is (= [[:endpoint 1] [:constant-reused 0] [:constant-reused 0] [:endpoint 1]]
           (mapv outcome [first-frame held rolled resumed])))
    (is (= [:interpolated 0] (outcome ordinary)))
    ;; A detached window with the same native object in all three positions
    ;; still lacks the runtime's certificate.
    (let [origin (:origin restored)
          shared (assoc restored :target origin :result origin)]
      (is (= [:interpolated 0] (outcome (assoc-in held [:keyframes id] shared)))))
    (is (= {:wash {:constant-reused 1}} (samples/summarize [(capture held)])))))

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
