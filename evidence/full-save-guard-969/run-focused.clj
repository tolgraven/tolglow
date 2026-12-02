(require '[clojure.test :as test]
         '[tolglow.signal-tracks-test]
         '[tolglow.studio-test]
         '[tolglow.persistence-test]
         '[tolglow.connections-test]
         '[tolglow.show.publication-test])

(let [names '[complete-save-admission-checks-utf8-size-and-competing-signal-writes
              editing-the-show-during-a-full-save-check-invalidates-the-proof
              an-independent-repl-edit-at-commit-invalidates-the-size-proof
              deferred-signal-writes-keep-put-and-remove-order
              a-scheduled-show-continues-publishing-while-signal-preparation-is-suspended
              a-full-backup-keeps-the-tracks-and-a-sharing-export-only-when-selected
              an-archived-version-one-digest-and-portable-metadata-survive-full-restore
              the-signal-budget-covers-wider-transit-cache-references
              pending-preparation-checks-the-live-store-budget-on-commit
              the-owner-cycle-cannot-enter-signal-track-preparation
              file-restores-pin-the-epoch-before-reading
              a-prepared-submission-does-not-cross-a-full-show-restore
              bundle-shape-is-checked-before-content-hashes
              version-one-digests-ignore-repl-print-settings]
      counters (ref test/*initial-report-counters*)
      selected (into [#'tolglow.studio-test/full-state-export-import-restores-output-and-rejects-stale-operations]
                     (map #(ns-resolve 'tolglow.signal-tracks-test %) names))]
  (binding [test/*report-counters* counters]
    (prn :selected-tests (mapv (comp :name meta) selected))
    (test/test-vars selected))
  (prn :selected-results @counters)
  (let [suite (test/run-tests 'tolglow.persistence-test 'tolglow.connections-test 'tolglow.show.publication-test)
        failures (+ (:fail @counters) (:error @counters) (:fail suite) (:error suite))]
    (shutdown-agents)
    (System/exit failures)))
