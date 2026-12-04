(require '[cheshire.core :as json]
         '[clojure.test :as test]
         '[tolglow.human-holds-test :as holds])

(let [[path tolglow-revision afterglow-revision test-scope] *command-line-args*
      capture #'holds/fractional-release-scenario]
  (try
    (spit path
          (json/generate-string
           {:tolglow tolglow-revision :afterglow afterglow-revision
            :meter {:beats-per-bar "5/7" :bars-per-phrase 4}
            :bpm "500/7" :grace-bars 1 :output {:type "captured ArtDmx" :universe 1 :channel 1}
            :cases (mapv (fn [[id release-ms target-bar]]
                           (assoc (capture release-ms target-bar)
                                  :id id :release-ms release-ms :target-bar target-bar))
                         [["one sample before" (Math/nextDown 600.0) 2]
                          ["on the bar line" 600.0 2]
                          ["one sample after" (Math/nextUp 600.0) 3]])}
           {:pretty true}))
    (let [summary (if (= "all" test-scope)
                    (test/run-tests 'tolglow.human-holds-test)
                    (binding [test/*report-counters* (ref test/*initial-report-counters*)]
                      (test/test-vars [#'holds/a-push-release-on-a-fractional-bar-line-holds-for-one-full-bar])
                      @test/*report-counters*))]
      (println summary)
      (System/exit (if (zero? (+ (:fail summary) (:error summary))) 0 1)))
    (finally (shutdown-agents))))
