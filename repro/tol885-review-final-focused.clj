(require '[clojure.test :as test])

(def focused
  '[tolglow.signal-run-session-lifecycle-test/stale-admission-settles-without-a-status-subscriber
    tolglow.signal-run-session-lifecycle-test/running-capture-ends-on-restart-without-a-status-subscriber
    tolglow.signal-run-session-lifecycle-test/stopping-the-show-releases-the-recorders-run-watch
    tolglow.signal-run-session-lifecycle-test/stopping-drains-completed-runs-before-clearing-watches
    tolglow.studio-test/studio-arms-saves-and-inspects-signals-for-one-ordinary-cue-launch
    tolglow.signal-tracks-test/a-selected-live-run-keeps-its-actual-take-identity-and-replays-its-signals
    tolglow.signal-tracks-test/replaying-a-take-with-its-tracks-as-the-only-signal-input-reproduces-its-output
    tolglow.signal-tracks-test/across-a-transport-stop-tracks-gain-no-beats-and-the-replay-holds-and-resumes
    tolglow.signal-tracks-test/a-scheduled-show-continues-publishing-while-signal-preparation-is-suspended
    tolglow.signal-tracks-test/a-run-recorder-keeps-its-end-fence-when-the-writer-refuses-the-ending-frame
    tolglow.studio.state-stream-test/status-watch-rebinds-to-the-restored-owners
    tolglow.studio.state-stream-test/last-query-release-does-not-wait-for-another-clients-projection
    tolglow.studio.state-stream-test/leased-query-readers-share-one-graph-and-recover-with-typed-keyframes
    tolglow.cue-timing-host-test/studio-transit-admission-and-json-release-share-the-same-owner])

(doseq [ns-id (distinct (map (comp symbol namespace) focused))] (require ns-id))
(println :tests focused)
(let [result (binding [test/*report-counters* (ref test/*initial-report-counters*)]
               (test/test-vars (mapv resolve focused))
               @test/*report-counters*)]
  (prn :results result)
  (shutdown-agents)
  (when (pos? (+ (:fail result) (:error result))) (System/exit 1)))
