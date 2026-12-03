(require 'clojure.test)
(def suites '[tolglow.audio.capture-test tolglow.audio.device-clock-test
              tolglow.audio.drift-test tolglow.audio.shape-test tolglow.audio.stems-test
              tolglow.audio-lfo-test tolglow.qa.audio-lfo-studio-test])
(apply require suites)
(let [result (apply clojure.test/run-tests suites)]
  (shutdown-agents)
  (System/exit (if (clojure.test/successful? result) 0 1)))
