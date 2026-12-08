(ns tolglow.test-runner
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.test :as test])
  (:import (java.io PushbackReader)))

(def pure-tests
  '[tolglow.visualization.cue-pads-test tolglow.visualization.parameter-views-test tolglow.visualization.musical-grid-test
    tolglow.visualization.vector-space-test tolglow.visualization.control-geometry-test tolglow.visualization.parameter-frames-test
    tolglow.visualization.waveform-shapes-test
    tolglow.effects.sampling-quality-test tolglow.effects.selection-test tolglow.compute-test tolglow.fixtures.patch-test tolglow.application-test tolglow.desktop-test tolglow.native.resources-test tolglow.build-manifest-test tolglow.docs-links-test tolglow.utils.iters-test tolglow.registry-test tolglow.effects-test tolglow.generator-test tolglow.signals-test tolglow.modulation-test tolglow.parameter-sources-test
    tolglow.clock-test tolglow.transport-pause-test tolglow.observations-test tolglow.system-controls-test tolglow.aim-paths-test tolglow.studio.aim-paths-host-test tolglow.position-hold-test
    tolglow.studio.http-transit-test tolglow.transit-test tolglow.studio.state-stream-test tolglow.studio.debug-stream-test
    tolglow.studio.output-isolation-test tolglow.studio.access-test tolglow.studio.origin-test tolglow.studio.logging-test
    tolglow.compiler-test tolglow.block-bindings-test tolglow.material-library-test tolglow.material-inputs-test
    tolglow.legacy-frame-oracle-test tolglow.worker-publication-oracle-test
    tolglow.effects.material-design-test tolglow.effects.variable-edit-test tolglow.effects.group-channels-test
    tolglow.effects.group-channels-host-test tolglow.compiler.batch-test tolglow.shared-fields-host-test tolglow.compiler.capability-test
    tolglow.compiler.gradient-test
    tolglow.predictive-keyframes-test
    tolglow.perf.effect-samples-test
    tolglow.spatial.actions-test tolglow.spatial.sampling-test tolglow.spatial-cues-test tolglow.spatial-host-test tolglow.spatial-reload-test tolglow.authoring.output-patch-test
    tolglow.authoring.cue-variations-test tolglow.authoring.variation-control-test
    tolglow.authoring.card-layout-test tolglow.authoring.parameter-controls-test tolglow.authoring.slot-grid-test
    tolglow.composition.tween-test tolglow.composition.envelope-test
    tolglow.composition.sequence-test tolglow.composition.macro-test
    tolglow.composition.sequence-edit-test
    tolglow.composition.response-test tolglow.native-composition-test tolglow.typed-layers-host-test tolglow.effects.post-test
    tolglow.composition.handover-test tolglow.ramp-handover-test
    tolglow.composition.follower-test tolglow.knob-follower-test
    tolglow.automation.random-test tolglow.automation.policy-test tolglow.automation.launch-params-test
    tolglow.automation.prediction-test
    tolglow.automation.sections-test tolglow.automation.r1o-scenario-test tolglow.automation.configure-at-test
    tolglow.automation.suggestion-test tolglow.automation.auto-plan-test
    tolglow.rehearsal.pairs-test tolglow.rehearsal.review-test tolglow.rehearsal-test tolglow.rehearsal.session-test tolglow.signal-tracks-test
    tolglow.recorded-signal-grid-test
    tolglow.recorded-signal-warp-test tolglow.signal-tracks.stand-in-test tolglow.rig.translation-review-test
    tolglow.signal-run-session-lifecycle-test
    tolglow.rig.roles-test tolglow.rig.reference-test tolglow.rig.retarget-test tolglow.rig.cue-intent-test
    tolglow.rig.capability-substitution-test tolglow.rig.block-assignment-test tolglow.rig.translate-test
    tolglow.rig.passage-audition-test
    tolglow.rig.signal-plan-test
    tolglow.rig.signal-substitute-test
    tolglow.rig.xrig-test
    tolglow.integrations.fixtures-test tolglow.integrations.ableton-test
    tolglow.integrations.audio-test tolglow.studio.audio-return-test tolglow.integrations.providers-test
    tolglow.integrations.agent-test tolglow.integrations.agent-wire-test tolglow.integrations.agent-wire-host-test
    tolglow.integrations.proposer-test tolglow.automation.arbitration-test tolglow.automation.palette-fit-test tolglow.agent-event-limits-test tolglow.agent-decision-test
    tolglow.agent-log-test
    tolglow.lighting-capacity-test tolglow.lighting-scenes-test tolglow.atmosphere.control-test
    tolglow.lighting-budget-test tolglow.mixed-stage-test tolglow.lighting-activity-test tolglow.output-response-test
    tolglow.show.look-test
    tolglow.flash-guard-test
    tolglow.autopilot.signal-test tolglow.autopilot.statistics-test tolglow.autopilot.actions-test
    tolglow.autopilot.controller-test tolglow.autopilot.target-response-test tolglow.autopilot-host-test tolglow.performance-controls-test
    tolglow.integrations.analysis-test tolglow.integrations.sections-test tolglow.integrations.section-tempo-test
    tolglow.integrations.reference-position-test tolglow.integrations.track-profile-test tolglow.integrations.section-patterns-test
    tolglow.integrations.mpv-observations-test tolglow.integrations.mpv-player-test tolglow.studio.section-reference-host-test
    tolglow.integrations.gdtf-test
    tolglow.demo-test tolglow.venue-fog-test tolglow.fog-optics-test tolglow.fog-calibration-test tolglow.venue-performance-test tolglow.perf.beam-admission-test tolglow.perf.independent-effects-test tolglow.perf.weighted-live-test tolglow.perf.weighted-live-report-test tolglow.perf.mixed-rig-test tolglow.stride-break-even-test
    tolglow.calibration-test tolglow.studio-test tolglow.effects.faults-test tolglow.effects.state-migration-test tolglow.effects.modulation-reload-test tolglow.effects.reload-compile-test tolglow.show.publication-test tolglow.show.rig-edit-test tolglow.launch-burst-test tolglow.launch-admission-test tolglow.launch-prep-test tolglow.studio.web-test tolglow.studio.agent-route-test tolglow.studio.pretty-test tolglow.guest-admission-test tolglow.composition-test tolglow.agents-test tolglow.agents.forms-test
    tolglow.agent-observation-test
    tolglow.studio.observation-stream-test
    tolglow.persistence-test tolglow.show.recovery-test tolglow.expressive-test tolglow.audio.capture-test tolglow.audio.core-audio-test tolglow.audio.device-clock-test tolglow.audio.drift-test tolglow.audio.shape-test tolglow.audio.stems-test tolglow.audio-lfo-test tolglow.audio-lfo-knobs-test tolglow.qa.audio-lfo-studio-test tolglow.agents.credentials-test
    tolglow.qa.naut-hardware-test tolglow.qa.naut-display-features-test
    tolglow.fixtures.definitions-test tolglow.fixtures.library-test
    tolglow.connections-test tolglow.connection-tools-test tolglow.studio.connections-host-test
    tolglow.studio.output-options-test tolglow.output-routes-test
    tolglow.studio.fixture-host-test tolglow.rig-placement-test tolglow.rig-test tolglow.pixel-layout-test tolglow.pixel-layout-host-test tolglow.rig-surfaces-test
    tolglow.reflected-surfaces-test tolglow.fixture-photometry-test
    tolglow.rig.rdm-test tolglow.studio.rdm-host-test
    tolglow.integrations.live-sync-test tolglow.integrations.phrase-capture-test tolglow.integrations.phrase-clip-test
    tolglow.integrations.live-connection-test tolglow.integrations.live-capture-roundtrip-test
    tolglow.integrations.live-companion-contract-test tolglow.integrations.phrase-capture-host-test
    tolglow.integrations.live-runs-test tolglow.integrations.live-devices-test
    tolglow.integrations.live-launcher-test tolglow.integrations.live-capture-test
    tolglow.studio.link-pause-test tolglow.studio.sync-host-test tolglow.studio.modulation-host-test
    tolglow.studio.display-test tolglow.integrations.patch-test tolglow.studio.routing-host-test tolglow.studio.stem-routing-host-test
    tolglow.repl-test tolglow.repl.sessions-test tolglow.studio.repl-host-test
    tolglow.development.workspace-test tolglow.development-test tolglow.studio.restart-host-test tolglow.cue-timing-host-test tolglow.cue-timing-ahead-test tolglow.cue-timing-ahead-host-test
    tolglow.cue-staging-test tolglow.cue-staging-revision-test
    tolglow.development.terminal-test tolglow.development.shell-test tolglow.development.nvim-config-test tolglow.sensors-test tolglow.sensors.osc-test tolglow.sensors.audience-test
    tolglow.studio.sensor-host-test tolglow.output.scheduler-test tolglow.perf.output-deadlines-test
    tolglow.waveforms-test tolglow.warmup-test tolglow.parameter-sample-test tolglow.development.agents-test tolglow.studio.application-agent-host-test
    tolglow.render.workers-test tolglow.request-archive-test
    tolglow.knobs-test tolglow.knob-sweep-test tolglow.controllers.push-knobs-test tolglow.knob-presets-test tolglow.agent-goals-test
    tolglow.knob-candidates.generate-test tolglow.knob-candidates.golden-test tolglow.knob-candidates-test tolglow.knob-typed-destinations-test
    tolglow.event-subscribers-test tolglow.beat-scheduler-test tolglow.studio.projection-test tolglow.studio.active-preview-test tolglow.show.preview-selection-test tolglow.show.projection-memo-test tolglow.push-scene-test
    tolglow.show.scene-draft-test tolglow.lighting-budget-bound-test tolglow.preference-test
    tolglow.human-holds-test tolglow.agent-retarget-rate-test
    tolglow.controllers.content-browser-test tolglow.controllers.content-browser-host-test
    tolglow.controllers.content-browser-display-test tolglow.controllers.content-browser-registration-test
    tolglow.surface.link-host-test tolglow.surface.descriptor-test
    tolglow.surface.x-touch-host-test tolglow.surface.push-3-cue-grid-test tolglow.surface.push-2-cue-grid-test
    tolglow.surface.push-2-display-test tolglow.surface.push-capture-test tolglow.surface.push-period-test tolglow.surface.action-bindings-test tolglow.surface.velocity-target-test tolglow.surface.push-steps-test
    tolglow.surface.push-macro-draft-test
    tolglow.surface.push-studio-test
    tolglow.surface.push-3-roles-test
    tolglow.surface.push-3-live-pads-test
    tolglow.surface.push-auto-page-test
    tolglow.surface.preference-confirm-test
    tolglow.surface.push-spread-test
    tolglow.surface.css-animation-test
    tolglow.surface.push-3-animations-test
    tolglow.surface.vector-encoders-test tolglow.surface.push-vector-encoders-test tolglow.surface.push-staging-test tolglow.param-nudge-test
    tolglow.timeline-test tolglow.surface.push-timeline-zoom-test
    tolglow.preview.airplay-test
    tolglow.personalities-test tolglow.personalities.icon-test tolglow.personalities-host-test
    tolglow.showcase-test tolglow.showcase-cues-test tolglow.venues.gig-2023-test tolglow.legacy-show-test
    tolglow.legacy-show-dimmer-test
    tolglow.legacy-show-effects-test
    tolglow.output-opacity-test
    tolglow.cue-variables-test
    tolglow.legacy-show-chases-test
    tolglow.legacy-show-colors-test
    tolglow.video-editing-test tolglow.video-strips-test tolglow.studio.video-strips-host-test
    tolglow.video-surfaces-test tolglow.studio.video-surfaces-host-test tolglow.video-shader-test])

(def suites
  {"pure" pure-tests
   "parity" (into pure-tests '[tolglow.fixtures.patch-parity-test tolglow.fixtures-test tolglow.parity-test
                             tolglow.showcase-parity-test tolglow.venues.gig-2023-parity-test])})

(def docker-tests
  "Namespaces the `:default` selector in project.clj leaves to `lein test :docker`."
  '#{tolglow.studio.terminal-docker-test})

(defn- file-namespace [file]
  (with-open [reader (PushbackReader. (io/reader file))]
    (let [form (read {:eof nil :read-cond :allow} reader)]
      (when (and (seq? form) (= 'ns (first form)))
        (second form)))))

(defn discovered-tests
  "Every namespace under test/ that plain `lein test` runs."
  []
  (->> (file-seq (io/file "test"))
       (filter #(re-find #"\.cljc?$" (.getName ^java.io.File %)))
       (keep file-namespace)
       (remove docker-tests)
       distinct
       sort
       vec))

(defn- recorded-seconds []
  (let [file (io/file "dev/tolglow/test_timings.edn")]
    (if (.exists file) (edn/read-string (slurp file)) {})))

(defn shard
  "Split namespaces into `total` shards by recorded duration, longest first onto
  the least loaded shard. Unknown namespaces count as two seconds. The split is
  deterministic, and every namespace lands in exactly one shard."
  [namespaces index total]
  (let [seconds (recorded-seconds)
        weight #(get seconds % 2.0)
        ordered (sort-by (juxt (comp - weight) str) namespaces)
        shards (reduce (fn [shards namespace]
                         (let [lightest (apply min-key (comp :seconds shards) (range total))]
                           (-> shards
                               (update-in [lightest :seconds] + (weight namespace))
                               (update-in [lightest :namespaces] conj namespace))))
                       (vec (repeat total {:seconds 0.0 :namespaces []}))
                       ordered)]
    (get shards (dec index))))

(defn- selection [suite]
  (if-let [[_ index total] (and suite (re-matches #"(\d+)/(\d+)" suite))]
    (let [index (parse-long index) total (parse-long total)]
      (when (<= 1 index total)
        (let [{:keys [seconds namespaces]} (shard (discovered-tests) index total)]
          (println (format "Shard %d/%d: %d namespaces, about %.0f s recorded"
                           index total (count namespaces) seconds))
          (sort namespaces))))
    (if (= suite "all") (discovered-tests) (get suites (or suite "pure")))))

(defn- run-timed
  "Run each namespace like `test/run-tests`, record its wall time, and print the
  slowest. TOLGLOW_TEST_TIMINGS names an EDN file to write all timings to."
  [namespaces]
  (let [timings (atom {})
        var-timings (atom {})
        started-vars (atom {})
        report test/report
        counts (binding [test/report
                         (fn [{:keys [type var] :as event}]
                           (case type
                             :begin-test-var (swap! started-vars assoc var (System/nanoTime))
                             :end-test-var (when-let [started (get @started-vars var)]
                                             (swap! var-timings assoc (symbol var)
                                                    (/ (- (System/nanoTime) started) 1e9)))
                             nil)
                           (report event))]
                 (doall
                  (for [namespace namespaces]
                    (let [started (System/nanoTime)
                          result (test/test-ns namespace)]
                      (swap! timings assoc namespace
                             (/ (Math/round (/ (- (System/nanoTime) started) 1e8)) 10.0))
                      result))))
        summary (assoc (apply merge-with + test/*initial-report-counters* counts) :type :summary)]
    (test/do-report summary)
    (println "\nSlowest namespaces (s):")
    (doseq [[namespace seconds] (take 15 (sort-by (comp - val) @timings))]
      (println (format "%7.1f  %s" seconds namespace)))
    (println "\nSlowest tests (s):")
    (doseq [[test-var seconds] (take 25 (sort-by (comp - val) @var-timings))]
      (println (format "%7.1f  %s" seconds test-var)))
    (when-let [path (System/getenv "TOLGLOW_TEST_TIMINGS")]
      (spit path (with-out-str (prn (into (sorted-map) @timings)))))
    summary))

(defn -main [& [suite & extra]]
  ;; Every reused Studio projection section is checked against a fresh build.
  (System/setProperty "tolglow.verify-projection-memo" "true")
  (let [namespaces (selection suite)]
    (when (or (seq extra) (nil? namespaces))
      (binding [*out* *err*] (println "Usage: bin/test [pure|parity|all|N/TOTAL]"))
      (System/exit 2))
    (let [status (try
                   (doseq [namespace namespaces] (require namespace))
                   (let [{:keys [fail error]} (run-timed namespaces)]
                     (if (zero? (+ fail error)) 0 1))
                   (catch Throwable error
                     (.printStackTrace error)
                     1)
                   (finally (shutdown-agents)))]
      (System/exit status))))
