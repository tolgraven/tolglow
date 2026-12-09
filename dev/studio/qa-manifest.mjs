// How each Studio browser QA script runs (#1290). Read by dev/studio/qa-runner.mjs.
//
// Every dev/studio/*.mjs and test/studio/*.cjs file needs one entry, as
// `script` or in `covers`. Fields:
//   name     unique; select it with `bin/studio-qa <name>`
//   status   'nightly' (runner runs it), 'manual' (needs `reason`) or 'helper'
//            (imported by another script, or a node:test file)
//   driver   a -main namespace that starts its own host, runs the script and
//            exits nonzero on failure; `args` are its arguments
//   host     {ns, args, startup}: a -main namespace that serves until stopped;
//            the runner then runs `node script ...scriptArgs` (or each of
//            `steps`) against it
//   profiles extra Leiningen profiles for the JVM classpath, e.g. ['native-gpu']
//   timeout  seconds for the driver or each script step
// Placeholders in args: {port} {origin} {out} {work} {root}.

const studio = name => `dev/studio/${name}`;

// tolglow.application with no show folder: the preview-only demo show that
// `lein run -- --port N` serves.
const demoHost = {ns: 'tolglow.application', args: ['--port', '{port}']};

const selfDriven = (name, driver, args, extra = {}) =>
  ({name, status: 'nightly', script: studio(extra.file || `${name}-qa.mjs`), driver, args, ...extra});

const studioBrowser = (scenario, file) =>
  ({name: scenario, status: 'nightly', script: studio(file), driver: 'tolglow.qa.studio-browser', args: [scenario, '{out}']});

const performanceLayout = (name, scenario, file) =>
  ({name, status: 'nightly', script: studio(file), driver: 'tolglow.qa.performance-layout',
    args: scenario ? ['{out}', scenario] : ['{out}']});

const onHost = (name, file, host, extra = {}) =>
  ({name, status: 'nightly', script: studio(file), host, ...extra});

const manual = (name, script, reason, extra = {}) => ({name, status: 'manual', script, reason, ...extra});

export const entries = [
  // tolglow.qa.performance-layout scenarios.
  performanceLayout('performance-layout', null, 'performance-layout-qa.mjs'),
  performanceLayout('mix-churn', 'mix-churn', 'mix-churn-qa.mjs'),
  performanceLayout('cue-gesture', 'gestures', 'cue-gesture-qa.mjs'),
  performanceLayout('cue-action', 'cue-actions', 'cue-action-qa.mjs'),
  performanceLayout('compose-rig-layout', 'authoring', 'compose-rig-layout-qa.mjs'),
  performanceLayout('shell-alignment', 'shell-alignment', 'shell-alignment-qa.mjs'),

  // tolglow.qa.studio-browser scenarios.
  studioBrowser('agent-observation', 'agent-observation-browser-qa.mjs'),
  studioBrowser('assistant-layout', 'assistant-layout-qa.mjs'),
  studioBrowser('audience-zones', 'audience-zones-qa.mjs'),
  studioBrowser('dmx-channel-map', 'dmx-channel-map-qa.mjs'),
  studioBrowser('event-feed-layout', 'event-feed-layout-qa.mjs'),
  studioBrowser('keyframe-ceilings', 'keyframe-browser-qa.mjs'),
  studioBrowser('reactive-effect-authoring', 'reactive-effect-authoring-qa.mjs'),
  studioBrowser('registry-editor-layout', 'registry-editor-layout-qa.mjs'),
  {...studioBrowser('room-light-budget', 'room-light-budget-qa.mjs'), status: 'manual',
   reason: 'needs a hardware GPU: on software SwiftShader Room picks low quality and caps full lights at 4'},
  {...studioBrowser('room-readouts', 'room-readout-qa.mjs'), status: 'manual',
   reason: 'needs a hardware GPU: SwiftShader accepts no Room bitmaps to compare the cadence against'},

  // Drivers that start their own show and run their script.
  selfDriven('agent-goals', 'tolglow.qa.agent-goals-browser', ['{out}', '{port}'], {file: 'agent-goals-browser-qa.mjs'}),
  selfDriven('auto-show', 'tolglow.qa.auto-show-browser', ['{out}', '{port}'], {file: 'auto-show-browser-qa.mjs'}),
  selfDriven('autopilot', 'tolglow.qa.autopilot-browser', [], {file: 'autopilot-browser-qa.mjs'}),
  selfDriven('block-builder-gradient', 'tolglow.qa.block-builder-gradient', ['{out}']),
  selfDriven('capability-zoom', 'tolglow.qa.capability-zoom', ['{out}']),
  selfDriven('compound-widgets', 'tolglow.qa.compound-widgets', ['{out}']),
  selfDriven('cue-staging-admission', 'tolglow.qa.cue-staging-admission-browser', ['{out}'], {file: 'cue-staging-admission-browser-qa.mjs'}),
  selfDriven('cue-staging', 'tolglow.qa.cue-staging-browser', ['{out}', '{port}'], {file: 'cue-staging-browser-qa.mjs'}),
  selfDriven('effect-selection', 'tolglow.qa.effect-selection-browser', ['{port}', '{out}'], {file: 'effect-selection-browser-qa.mjs'}),
  selfDriven('gradient-rows', 'tolglow.qa.gradient-rows', ['{out}']),
  selfDriven('knob-candidates', 'tolglow.qa.knob-candidates-browser', ['{out}', '{port}'], {file: 'knob-candidates-browser-qa.mjs'}),
  selfDriven('knob-looks', 'tolglow.qa.knob-looks-browser', ['{out}', '{port}'], {file: 'knob-looks-browser-qa.mjs'}),
  selfDriven('knob-typed', 'tolglow.qa.knob-typed-browser', ['{out}', '{port}'], {file: 'knob-typed-browser-qa.mjs'}),
  selfDriven('knobs', 'tolglow.qa.knobs-browser', ['{out}', '{port}'], {file: 'knobs-browser-qa.mjs'}),
  selfDriven('signal-picker', 'tolglow.qa.material-signal-browser', [], {file: 'signal-picker-browser-qa.mjs', env: {CAPTURE_DIR: '{out}'}}),
  selfDriven('parameter-widgets', 'tolglow.qa.parameter-widgets', ['{out}']),
  selfDriven('personality-picker', 'tolglow.qa.personality-browser', ['{port}', '{out}']),
  selfDriven('personality-contact-sheet', 'tolglow.qa.personality-icons', ['{out}'], {file: 'personality-contact-sheet.mjs'}),
  selfDriven('post-effects', 'tolglow.qa.post-effects', ['{out}', '{port}']),
  selfDriven('push-cue-grid', 'tolglow.qa.push-cue-grid-browser', ['{out}', '{port}']),
  selfDriven('rehearsal', 'tolglow.qa.rehearsal-browser', ['{out}', '{port}'], {file: 'rehearsal-browser-qa.mjs'}),
  selfDriven('scene-audition', 'tolglow.qa.scene-audition', ['{out}', '{port}']),
  selfDriven('show-folder', 'tolglow.qa.show-folder', ['{out}']),
  selfDriven('surface-link', 'tolglow.qa.surface-link-browser', ['{out}', '{port}']),
  selfDriven('waveform-move', 'tolglow.qa.waveform-move-studio', ['{out}', '{port}']),
  selfDriven('waveform-period-picker', 'tolglow.qa.waveform-period-studio', ['{out}']),
  selfDriven('workspace-layout', 'tolglow.qa.workspace-layout', ['{out}']),
  selfDriven('workspace-status', 'tolglow.qa.workspace-status', ['{out}']),

  // Hosts that serve until stopped; the runner runs the script against them.
  onHost('audio-lfo', 'audio-lfo-browser-qa.mjs', {ns: 'tolglow.qa.audio-lfo-studio', args: ['{port}', '{work}'], ready: 'audio-lfo-qa ready'},
         {scriptArgs: ['{origin}', '{out}', '{work}']}),
  onHost('device-retirement', 'device-retirement-qa.mjs', {ns: 'tolglow.qa.device-retirement-studio', args: ['{port}', '{work}'],
                                                         ready: 'device-retirement-qa blocked'},
         {scriptArgs: ['{origin}', '{work}']}),
  onHost('push-light', 'push-light-qa.mjs', {ns: 'tolglow.qa.push-light-studio', args: ['{port}', '{work}'], ready: 'push-light-qa ready'},
         {scriptArgs: ['{origin}', '{work}']}),
  onHost('live-capture', 'live-capture-browser-qa.mjs', {ns: 'tolglow.qa.live-capture-studio', args: ['{port}', '{work}'], ready: 'live-capture-qa ready'},
         {scriptArgs: ['{origin}', '{work}']}),
  onHost('live-launcher', 'live-launcher-browser-qa.mjs', {ns: 'tolglow.qa.live-launcher-studio', args: ['{port}', '{work}'], ready: 'live-launcher-qa ready'},
         {scriptArgs: ['{origin}', '{work}/out']}),
  onHost('live-parameter-devices', 'live-parameter-devices-browser-qa.mjs',
         {ns: 'tolglow.qa.live-parameter-devices-studio', args: ['{port}', '{work}'], ready: 'parameter-devices-qa ready'},
         {scriptArgs: ['{origin}', '{work}/out']}),
  onHost('live-runs', 'live-runs-browser-qa.mjs', {ns: 'tolglow.qa.live-runs-studio', args: ['{port}', '{work}'], ready: 'live-runs-qa ready'},
         {scriptArgs: ['{origin}', '{work}/out']}),
  onHost('stems', 'stems-browser-qa.mjs', {ns: 'tolglow.qa.stems-studio', args: ['{port}', '{work}'], ready: 'stems-qa ready'},
         {scriptArgs: ['{origin}', '{work}/out']}),
  onHost('timeline', 'timeline-browser-qa.mjs', {ns: 'tolglow.qa.timeline', args: ['{port}', '{work}'], ready: 'timeline-qa ready'},
         {scriptArgs: ['{origin}', '{out}', '{work}'], timeout: 600,
          covers: [studio('timeline-desktop-diagnostics.mjs'), studio('timeline-frame-cost.mjs'),
                   studio('timeline-zoom-gestures.mjs')]}),
  onHost('timeline-visibility', 'timeline-visibility-qa.mjs', {ns: 'tolglow.qa.timeline', args: ['{port}', '{work}'], ready: 'timeline-qa ready'},
         {scriptArgs: ['{origin}', '{out}', '{work}']}),
  onHost('timeline-drop', 'timeline-drop-qa.mjs', {ns: 'tolglow.qa.timeline', args: ['{port}', '{work}'], ready: 'timeline-qa ready'},
         {scriptArgs: ['{origin}', '{out}']}),
  onHost('translation-review', 'translation-review-qa.mjs',
         {ns: 'tolglow.qa.translation-review-studio', args: ['{port}', '{work}'], ready: 'translation-review-qa ready'},
         {scriptArgs: ['{origin}', '{work}']}),
  onHost('cue-pad-preview', 'cue-pad-preview-qa.mjs',
         {ns: 'tolglow.qa.cue-pad-preview', args: ['{work}/port', '{work}/stop', '{port}']}),

  // Scripts written against the plain demo show (`lein run -- --port N`).
  onHost('panel-layout', 'panel-layout-qa.mjs', demoHost, {timeout: 600}),
  onHost('room-pop-out', 'room-pop-out-qa.mjs', demoHost),
  onHost('active-inspector', 'active-inspector-qa.mjs', demoHost),
  onHost('command-palette', 'command-palette-qa.mjs', demoHost),
  onHost('rows', 'rows-qa.mjs', demoHost),
  onHost('dropdown', 'dropdown-qa.mjs', demoHost),
  onHost('compose-rows', 'compose-rows-qa.mjs', demoHost),
  onHost('definition-rows', 'definition-rows-qa.mjs', demoHost),
  onHost('block-builder', 'block-builder-browser-qa.mjs', demoHost),
  onHost('definition-controls', 'definition-controls-qa.mjs', demoHost),
  onHost('group-lighting', 'group-lighting-browser-qa.mjs', demoHost),

  // Not yet runnable unattended. Each reason is the next step.
  manual('developer-output', studio('developer-output-qa.mjs'), 'needs Docker and the local development image'),
  manual('code-cue-recovery', studio('code-cue-recovery-qa.mjs'), 'needs a capture-only host with a running code cue; no driver yet'),
  manual('block-trace', studio('block-trace-browser-qa.mjs'), 'no driver records its scene yet'),
  manual('browser-observations', studio('browser-observations-qa.mjs'), 'tolglow.qa.browser-observations runs it; needs the scenic show and lein on PATH'),
  manual('material-designer', studio('material-designer-browser-qa.mjs'), 'no driver records its scene yet'),
  manual('room-frame-lane', studio('room-frame-lane-qa.mjs'), 'measurement on a capture-only host with a running cue; GPU timing'),
  manual('spatial', studio('spatial-browser-qa.mjs'), 'needs a show with patched fixture groups; no driver yet'),
  manual('variable-blocks', studio('variable-blocks-browser-qa.mjs'), 'needs a show with numeric [:variables :weather :density]; no driver yet'),
  manual('subscription', studio('subscription-browser-qa.mjs'), 'needs a show with an enabled spatial volume; no driver yet'),
  manual('view-tabs', studio('view-tabs-qa.mjs'), 'needs two or three show origins; no driver yet'),
  manual('shader-cues', studio('shader-cues-browser-qa.mjs'), 'host tolglow.qa-shader-studio is a REPL namespace in a +native-gpu JVM'),
  manual('video-editing', studio('video-editing-browser-qa.mjs'), 'host tolglow.qa-video-editing is a REPL namespace without -main'),
  manual('video-strips', studio('video-strips-browser-qa.mjs'), 'host tolglow.qa-video-studio is a REPL namespace without -main'),
  manual('video-surfaces', studio('video-surfaces-browser-qa.mjs'), 'host tolglow.qa-video-surfaces is a REPL namespace without -main'),
  manual('room-frame-cost', studio('room-frame-cost.mjs'), 'profiling tool; results go to benchmark issues'),
  manual('panel-render-count', studio('panel-render-count.mjs'), 'profiling tool; results go to benchmark issues'),
  manual('terminal-bench', studio('terminal-bench.mjs'), 'emulator benchmark (#1334); results go to benchmark issues'),
  manual('bruvbox', 'test/studio/bruvbox_browser.cjs', 'manual Neovim gate (docs/testing.md); needs STUDIO_URL'),
  manual('test-studio-browsers', 'test/studio/connections_stream_browser.cjs',
         'STUDIO_URL scripts without a driver yet',
         {covers: ['debug_browser.cjs', 'debug_subscribers_browser.cjs', 'link_pause_browser.cjs', 'native_layers_browser.cjs',
                   'navigation_browser.cjs', 'pixel_layout_browser.cjs', 'volume_sculpt_browser.cjs'].map(f => `test/studio/${f}`)}),

  // Imported by other scripts, or node:test files.
  {name: 'card-grid-checks', status: 'helper', script: studio('card-grid-checks.mjs')},
  {name: 'live-card-alignment', status: 'helper', script: studio('live-card-alignment.mjs')},
  {name: 'timeline-tests', status: 'helper', script: studio('timeline-desktop-diagnostics.test.mjs'),
   covers: [studio('timeline-frame-cost.test.mjs')]},
  // Style-guide migration tools (docs/style-guide.md): run by hand.
  {name: 'px-to-rem', status: 'helper', script: studio('px-to-rem.mjs')},
  {name: 'font-snap', status: 'helper', script: studio('font-snap.mjs')},
  {name: 'radius-snap', status: 'helper', script: studio('radius-snap.mjs')},
  {name: 'icons-css', status: 'helper', script: studio('icons-css.mjs')},
  {name: 'dev-watch', status: 'helper', script: studio('dev-watch.mjs')},
  {name: 'layout-snapshot', status: 'helper', script: studio('layout-snapshot.mjs')},
  // Writes test/tolglow/surface/css_animation_browser.edn (#1441): run by hand.
  {name: 'css-animation-fixture', status: 'helper', script: studio('css-animation-fixture.mjs')},
];
