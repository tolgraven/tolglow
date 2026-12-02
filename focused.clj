(require '[clojure.test :as t] 'tolglow.cue-staging-test 'tolglow.cue-staging-revision-test 'tolglow.knob-typed-destinations-test 'tolglow.persistence-test)
(let [results (t/run-tests 'tolglow.cue-staging-test 'tolglow.cue-staging-revision-test 'tolglow.knob-typed-destinations-test 'tolglow.persistence-test)]
  (shutdown-agents)
  (System/exit (if (t/successful? results) 0 1)))
