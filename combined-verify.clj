(require '[clojure.test :as test]
         '[tolglow.agent-observation :as observation]
         '[tolglow.agent-observation-test]
         '[tolglow.automation.prediction-test]
         '[tolglow.show :as show]
         '[tolglow.show.look-test])

(def virtual-show (ns-resolve 'tolglow.automation.prediction-test 'virtual-show))
(def submit-at! (ns-resolve 'tolglow.automation.prediction-test 'submit-at!))

(test/deftest proposal-packet-and-committed-look-agree-in-combined-tree
  (let [packets (atom [])
        runtime (virtual-show packets)
        proposal [{:id :prospective :prediction-launch {:mode :persistent :params {:draw 0.8 :wave 0.6}}}]]
    (try
      (submit-at! runtime 0 :command {:op :cue/launch :cue-id :current :launch {:mode :persistent}
                                      :command-id "combined-current"})
      (show/tick! runtime 125)
      (let [before @(:state runtime)
            sent @packets
            current (show/look runtime)
            hypothetical (show/hypothetical-frame runtime proposal {:offsets [{:bars 1}]})]
        (test/is (identical? before @(:state runtime)))
        (test/is (= sent @packets))
        (submit-at! runtime 125 :command {:op :cue/launch :cue-id :prospective
                                          :launch (get-in proposal [0 :prediction-launch])
                                          :command-id "combined-candidate"})
        (show/tick! runtime 2125)
        (let [committed (show/look runtime)
              forecast-look (observation/look-section (:model @(:state runtime)) hypothetical :compact)]
          (test/is (= forecast-look committed))
          (test/is (not= (get current "groups") (get committed "groups")))
          (prn {:case :forecast-and-look-combined :same-look (= forecast-look committed)
                :look-version (get committed "v") :committed-frame (get committed "frame")})))
      (finally (show/stop! runtime)))))

(let [{:keys [fail error]} (test/run-tests 'user 'tolglow.show.look-test 'tolglow.automation.prediction-test
                                            'tolglow.agent-observation-test)]
  (shutdown-agents)
  (System/exit (if (zero? (+ fail error)) 0 1)))
