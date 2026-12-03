(require '[clojure.test :as t] '[clojure.data.json :as json] '[tolglow.test-runner :as runner])
(def added '[tolglow.authoring.card-layout-test tolglow.authoring.parameter-controls-test
             tolglow.authoring.slot-grid-test tolglow.integrations.live-devices-test
             tolglow.integrations.section-tempo-test tolglow.native.resources-test tolglow.studio.access-test
             tolglow.studio.origin-test tolglow.video-editing-test tolglow.visualization.control-geometry-test
             tolglow.visualization.parameter-frames-test])
(doseq [group ["pure" "parity"]]
  (assert (every? (set (get runner/suites group)) added)))
(def selected (into added '[tolglow.build-manifest-test tolglow.surface.push-timeline-zoom-test]))
(doseq [s selected] (require s))
(let [results (mapv (fn [s] (assoc (t/run-tests s) :namespace (str s))) selected)
      ok? (every? #(zero? (+ (:fail %) (:error %))) results)]
  (spit (System/getenv "TOLGLOW_TEST_LANE_RECEIPT")
        (json/write-str {:namespaces (into {} (map (fn [[k v]] [k (count v)])) runner/suites)
                         :results results}))
  (shutdown-agents)
  (System/exit (if ok? 0 1)))
