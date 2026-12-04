(require '[clojure.test :as test]
         '[tolglow.qa.naut-hardware :as kit])

(def expected-second-note (Long/parseLong (first *command-line-args*)))

(test/deftest unknown-old-input-before-the-second-prompt-must-not-claim-the-pad
  (let [{:keys [transport emit!]} (kit/virtual-peer)
        trace (atom [])
        [first-pad second-pad] (kit/push-3-capture-plan)
        plan (reify
               clojure.lang.Counted
               (count [_] 2)
               clojure.lang.Seqable
               (seq [_]
                 (cons first-pad
                       (lazy-seq
                         ;; Demand for the next prompt follows settling, and precedes
                         ;; the operator callback, without an artificial timing delay.
                         (swap! trace conj :preprompt-gap)
                         (emit! [0x92 51 111])
                         (list second-pad)))))
        result (kit/capture-layout! {:transport transport
                                     :plan plan
                                     :operator {:prompt! (fn [_ index _]
                                                           (swap! trace conj [:prompt index])
                                                           (emit! (if (zero? index)
                                                                    [0x90 36 100]
                                                                    [0x91 37 100])))}
                                     :timeout-ms 600
                                     :settle-ms 10})]
    (prn {:trace @trace :result result})
    (test/is (= [[:prompt 0] :preprompt-gap [:prompt 1]] @trace))
    (test/is (= [] (:skipped result)))
    (test/is (= {:channel 0 :note 36} (get-in result [:layout :pads [0 0]])))
    (test/is (= expected-second-note (get-in result [:layout :pads [1 0] :note])))))

(let [result (test/run-tests 'user)]
  (shutdown-agents)
  (System/exit (+ (:error result) (:fail result))))
