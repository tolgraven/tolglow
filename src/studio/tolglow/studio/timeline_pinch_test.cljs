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
