(ns exact-retarget-boundary
  (:require [clojure.test :refer [deftest is run-tests testing]]
            [tolglow.agent-retarget-rate-test :as fixture]
            [tolglow.show :as show]))

(deftest the-new-allowance-begins-on-the-exact-owner-tick-after-a-tempo-edit
  (doseq [[meter line] [[3 2000.0] [7/2 2375.0]]]
    (testing (str meter " beats per bar")
      (let [{:keys [runtime frame]} (#'fixture/harness meter)
            before (Math/nextDown line)
            after (Math/nextUp line)
            bar #(#'fixture/bar-limits (:agent-rate-limits (show/snapshot runtime)))]
        (try
          (let [left (#'fixture/launch! runtime :left)
                write! (fn [now id value]
                         (#'fixture/set-at! runtime now "boundary-agent" id left :level value))]
            (is (= :accepted (:status (write! 25 "first" 0.2))))
            (is (= :accepted (:status (write! 125 "second" 0.8))))
            (is (= :accepted
                   (:status (#'fixture/settings-at! runtime 250 {:adapter :repl} 1))))
            (is (= [0 2 1] (bar)))
            (is (= :accepted
                   (:status (#'fixture/command-at! runtime 500 {:op :transport/set
                                                                :source {:adapter :repl}
                                                                :transport {:bpm 80.0}}))))
            (is (= :accepted
                   (:status (#'fixture/tool-at! runtime 550 "scheduled-agent" "bar-plan" "schedule_events"
                                               {:events [{:id "bar-set" :op :param/set :instance-id left
                                                          :param :level :value 0.4 :at {:beat meter}}]}))))
            (is (= [:rejected :rate-limited {:bar 0 :limit 2}]
                   (#'fixture/rate-receipt (write! before "before" 0.6))))
            (is (< (:beat (show/schedule runtime)) (double meter)))
            (is (nil? (#'fixture/outcome runtime "bar-set")))
            (is (= [0 2 1] (bar)))
            (is (= [204 0] @frame))

            (show/tick! runtime line)
            (is (= (double meter) (:beat (show/schedule runtime))))
            (is (= :fired (:status (#'fixture/outcome runtime "bar-set"))))
            (is (= [1 1 1] (bar)))
            (is (= [102 0] @frame))

            (is (= [:rejected :rate-limited {:bar 1 :limit 1}]
                   (#'fixture/rate-receipt (write! after "after" 0.6))))
            (is (< (double meter) (:beat (show/schedule runtime))))
            (is (= [102 0] @frame)))
          (finally (show/stop! runtime)))))))

(let [{:keys [fail error]} (run-tests 'exact-retarget-boundary)]
  (shutdown-agents)
  (System/exit (if (zero? (+ fail error)) 0 1)))
