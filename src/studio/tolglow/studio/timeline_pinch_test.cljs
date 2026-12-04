(ns tolglow.studio.timeline-pinch-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.timeline-pinch :as pinch]))

(deftest magnification-accumulates-symmetric-steps-and-rejects-jitter
  (letfn [(steps [deltas]
            (second (reduce (fn [[residual emitted] delta]
                              (let [[next-residual n] (pinch/quantize residual delta)]
                                [next-residual (conj emitted n)]))
                            [0 []] deltas)))]
    (is (= [0 1 0 0 -1] (steps [0.5 0.26 -0.02 0.02 -0.76])))
    (is (= [0 -1 0 0 1] (steps [-0.5 -0.26 0.02 -0.02 0.76])))
    (is (= [2 -3 1] (steps [2 -3 1])))))

(deftest native-listeners-own-only-the-lane-gesture-and-detach-together
  (let [handlers (atom {})
        steps (atom [])
        node #js {:contains #(= % :inside)
                  :addEventListener #(swap! handlers assoc %1 %2)
                  :removeEventListener #(swap! handlers dissoc %1)}
        ref! (pinch/listener-ref #(swap! steps conj %))
        fire! (fn [kind fields]
                (let [prevented? (volatile! false)
                      event (js/Object.assign #js {:cancelable true :touches #js [] :preventDefault #(vreset! prevented? true)} fields)]
                  ((get @handlers kind) event)
                  @prevented?))
        fingers (fn [distance second-target]
                  #js {:touches #js [#js {:target :inside :clientX 0 :clientY 0}
                                     #js {:target second-target :clientX distance :clientY 0}]})]
    (ref! node)
    (is (false? (fire! "wheel" #js {:ctrlKey false :cancelable true :deltaY -70})))
    (is (false? (fire! "touchstart" (fingers 60 :outside))))
    (is (false? (fire! "gesturestart" #js {:scale 1})))
    (is (false? (fire! "gesturechange" #js {:scale 2})))
    (fire! "touchend" #js {})
    (is (true? (fire! "touchstart" (fingers 60 :inside))))
    (fire! "gesturestart" #js {:scale 1})
    (fire! "gesturechange" #js {:scale 2})
    (is (empty? @steps) "Safari can report the same physical pinch twice")
    (fire! "touchmove" (fingers 120 :inside))
    (fire! "touchcancel" #js {})
    (is (false? (fire! "touchmove" (fingers 240 :inside))))
    (fire! "gesturestart" #js {:scale 1})
    (fire! "gesturechange" #js {:scale 0.5})
    (fire! "gestureend" #js {})
    (fire! "wheel" #js {:ctrlKey true :cancelable true :deltaMode 0 :deltaY -70 :timeStamp 1234})
    (fire! "touchstart" (fingers 60 :inside))
    (fire! "touchmove" (js/Object.assign (fingers 120 :inside) #js {:cancelable false}))
    (fire! "touchend" #js {:touches #js [#js {:target :inside}]})
    (is (false? (fire! "touchstart" (fingers 120 :inside))))
    (fire! "touchend" #js {})
    (is (= [1 -1 1] @steps))
    (ref! nil)
    (is (empty? @handlers))))
