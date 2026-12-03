(ns weighted-lead-contract-test
  (:require [afterglow.output.scheduler :as scheduler]
            [afterglow.output.scheduler-test]
            [afterglow.output.timeline-test]
            [afterglow.render.frame :as frame]
            [clojure.test :refer [deftest is run-tests]]))

(deftest an-early-future-render-cannot-supply-the-gap-before-its-target
  (let [clock (atom 0)
        sends (atom [])
        owner (scheduler/create
               {:now-ms #(deref clock)
                :send! (fn [universes id]
                         (swap! sends conj [@clock id (bit-and 255 (aget ^bytes (get universes 1) 0))]))})
        patch (frame/compile-patch [{:id :pixel :universe 1 :address 1
                                    :channels {:red 1 :green 2 :blue 3}}])
        begin (fn [slot started target]
                (reset! clock started)
                (scheduler/begin-frame! owner 0 patch {} false
                                        {:slot slot :started-at-ms started :inputs-at-ms started
                                         :deadline-ms target}))
        finish (fn [token ready red]
                 (reset! clock ready)
                 (scheduler/complete! owner token
                                      {:universes {1 (byte-array (cons (unchecked-byte red) (repeat 511 0)))}}))
        present (fn [target]
                  (reset! clock target)
                  (scheduler/publish! owner target))]
    (try
      (let [first-token (begin 1 0 25)]
        (is (true? (finish first-token 20 20)))
        (is (= 25 (:time-ms (present 25))))
        (let [future-token (begin 3 30 75)]
          ;; This is an injected contract case, with slot 3's result ready even before slot 2.
          (is (= {:time-ms 75 :slot 3 :inputs-at-ms 30}
                 (select-keys future-token [:time-ms :slot :inputs-at-ms])))
          (is (true? (finish future-token 45 140)))
          (is (= 25 (:time-ms (present 50))))
          (is (= 75 (:time-ms (present 75))))
          (let [late-token (begin 4 80 100)]
            (is (= 75 (:time-ms (present 100))))
            (is (false? (finish late-token 101 215)))
            (is (= 75 (:time-ms (present 125)))))
          (is (= [[25 (:frame-id first-token) 20] [50 (:frame-id first-token) 20]
                  [75 (:frame-id future-token) 140] [100 (:frame-id future-token) 140]
                  [125 (:frame-id future-token) 140]] @sends))))
      (finally (scheduler/close! owner)))))

(try
  (let [{:keys [fail error]} (run-tests 'afterglow.output.timeline-test 'afterglow.output.scheduler-test
                                       'weighted-lead-contract-test)]
    (when (pos? (+ fail error)) (throw (ex-info "Scheduler contract tests failed" {:fail fail :error error}))))
  (finally (shutdown-agents)))
