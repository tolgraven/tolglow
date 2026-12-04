(ns capture-panel-current-review
  (:require [clojure.test :as t]
            [tolglow.integrations.phrase-capture-host-test :as fixture]
            [tolglow.integrations.phrase-clip :as clip]
            [tolglow.show :as show]
            [tolglow.studio.state-stream-test]
            [tolglow.surface.push-capture-test]))

(t/deftest an-admitted-midi-download-keeps-its-take-during-replacement
  (let [runtime (#'fixture/runtime {})
        entered (promise)
        release (promise)
        encode clip/clip->smf]
    (try
      (#'fixture/perform! runtime)
      (let [second-id (:instance-id (#'fixture/at! runtime 5 {:op :cue/launch :cue-id :second-wash
                                                            :launch {:mode :persistent}}))]
        (#'fixture/at! runtime 6 {:op :instance/end :instance-id second-id})
        (show/tick! runtime 4000))
      (let [first-take (show/capture-phrase! runtime {:bars 1 :end-beat 4})
            first-id (:download-id first-take)
            first-file (show/capture-action! runtime :smf {:download-id first-id})
            [download second-take]
            (with-redefs [clip/clip->smf (fn [selected channel options]
                                          (deliver entered true)
                                          (when-not (= true (deref release 5000 false))
                                            (throw (ex-info "Fixture could not release paused MIDI encoding" {})))
                                          (encode selected channel options))]
              (let [downloading (future (show/capture-action! runtime :smf {:download-id first-id}))]
                (try
                  (t/is (= true (deref entered 5000 false)) "SMF selection reached encoding")
                  (let [saving (future (show/capture-phrase! runtime {:bars 1 :end-beat 8}))
                        saved (deref saving 4000 ::timeout)]
                    (t/is (= [:captured 2 [:second-wash]]
                             [(:status saved) (:capture-id saved) (:cues saved)])
                          "take 2 commits while take 1's MIDI encoding is paused")
                    (deliver release true)
                    [(deref downloading 5000 ::timeout) saved])
                  (finally (deliver release true)))))]
        (t/is (= [:captured 1 [:wash]]
                 [(:status first-take) (:capture-id first-take) (:cues first-take)]))
        (t/is (= "tolglow-capture-1.mid" (:filename download)))
        (t/is (= (seq (:bytes first-file)) (seq (:bytes download))))
        (t/is (= 2 (get-in (show/capture-action! runtime :status {}) [:last :capture-id])))
        (t/is (= :capture-superseded
                 (try
                   (show/capture-action! runtime :smf {:download-id first-id})
                   (catch clojure.lang.ExceptionInfo error (:code (ex-data error))))))
        (t/is (= "tolglow-capture-2.mid"
                 (:filename (show/capture-action! runtime :smf {:download-id (:download-id second-take)})))))
      (finally (deliver release true) (show/stop! runtime)))))

(let [result (t/run-tests 'tolglow.integrations.phrase-capture-host-test
                          'tolglow.studio.state-stream-test
                          'tolglow.surface.push-capture-test
                          'capture-panel-current-review)]
  (shutdown-agents)
  (System/exit (if (t/successful? result) 0 1)))
