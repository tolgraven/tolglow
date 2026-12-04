import assert from 'node:assert/strict';
import test from 'node:test';
import transit from 'transit-js';
import {checkInitialDesktopMotion, compareGeometry, compareMotion, stateObserver} from './timeline-desktop-diagnostics.mjs';

const keyword = transit.keyword;
const asMap = fields => transit.map(Object.entries(fields).flatMap(([key, value]) => [keyword(key), value]));
const wire = value => transit.writer('json').write(asMap(value));
const query = [keyword('timeline/view'), asMap({bars: 8})];
const owner = {runtimeId: 'runtime', showId: 'venue', epoch: 0};
const frame = (at, x, beat) => ({at, rafAt: at, x, beat});

test('the observer tracks the shared window even with a separate eight-bar query', () => {
  const follow = [keyword('timeline/view'), asMap({'follow?': true})];
  const sample = beat => asMap({value: asMap({beat})});
  for (const entries of [[follow, sample(6), query, sample(4)], [query, sample(4), follow, sample(6)]]) {
    const samples = [], faults = [];
    const observer = stateObserver(samples, faults);
    observer.received(wire({protocol: 'tolglow-state/2', kind: keyword('full'), token: 'base',
      view: asMap({subscriptions: transit.map(entries)})}));
    observer.sent(wire({op: keyword('ack'), token: 'base'}));
    assert.deepEqual(faults, []);
    assert.deepEqual(samples.map(row => row.beat), [6]);
  }
});

test('an ACK identifies its baseline when a subscription queues two full envelopes', () => {
  const samples = [], faults = [];
  const observer = stateObserver(samples, faults);
  for (const [token, beat] of [['first', 16], ['next', 16.5]]) {
    const sample = asMap({value: asMap({beat})});
    observer.received(wire({protocol: 'tolglow-state/2', kind: keyword('full'), token,
      view: asMap({subscriptions: transit.map([query, sample])})}));
  }
  for (const token of ['first', 'next']) observer.sent(wire({op: keyword('ack'), token}));
  assert.deepEqual(faults, []);
  assert.deepEqual(samples.map(({token, beat}) => [token, beat]), [['first', 16], ['next', 16.5]]);
});

test('an observer follows acknowledged full/patch tokens and records stale owner sources', () => {
  const samples = [], faults = [];
  const observer = stateObserver(samples, faults);
  const result = asMap({value: asMap({
    beat: 50, 'time-ms': 25000, 'playing?': true,
    sections: asMap({items: [
      asMap({label: 'Bass change', source: keyword('causal'), 'start-beat': 40}),
      asMap({label: 'A', source: keyword('reference'), state: keyword('matched'), 'start-beat': 48}),
      asMap({label: 'B', source: keyword('reference'), state: keyword('predicted'), 'start-beat': 56.125}),
    ]}),
    grid: asMap({lines: [asMap({kind: keyword('bar'), beat: 40})]}),
  })});
  const view = asMap({'runtime-id': 'runtime', 'show-id': keyword('venue'), epoch: 0, 'frame-number': 12,
    subscriptions: transit.map([query, result])});
  const protocol = 'tolglow-state/2';
  observer.received(wire({protocol, kind: keyword('full'), token: 'first', view}));
  assert.deepEqual(samples, []);
  observer.sent(wire({op: keyword('ack'), token: 'first'}));
  assert.deepEqual(samples[0].causal, [{label: 'Bass change', beat: 40}]);
  assert.deepEqual(samples[0].predicted, [{label: 'B', beat: 56.125}]);
  observer.received(wire({protocol, kind: keyword('patch'), token: 'second', 'base-token': 'first', changes: [
    [keyword('set'), [keyword('frame-number')], 13],
    [keyword('set'), [keyword('subscriptions'), query, keyword('stale')], asMap({reason: keyword('late'), 'frame-number': 12})],
  ]}));
  observer.sent(wire({op: keyword('ack'), token: 'second'}));
  assert.deepEqual(samples.map(({frame, beat, stale}) => ({frame, beat, stale})), [
    {frame: 12, beat: 50, stale: null}, {frame: 13, beat: 50, stale: {reason: 'late', frame: 12}},
  ]);
  observer.sent(wire({op: keyword('resync')}));
  observer.received(wire({protocol, kind: keyword('full'), token: 'after-resync', view}));
  observer.sent(wire({op: keyword('ack'), token: 'after-resync'}));
  assert.equal(samples.at(-1).token, 'after-resync');
  assert.deepEqual(faults, []);
});

test('an acknowledged patch replaces entries in large owner maps', () => {
  const samples = [], faults = [];
  const observer = stateObserver(samples, faults);
  const filler = Object.fromEntries(Array.from({length: 40}, (_, i) => ['other-' + i, i]));
  const value = asMap({...filler, beat: 50, 'time-ms': 25000, 'playing?': true});
  const view = asMap({...filler, 'runtime-id': 'runtime', 'show-id': 'venue', epoch: 0, 'frame-number': 12,
    subscriptions: transit.map([query, asMap({value})])});
  const protocol = 'tolglow-state/2';
  observer.received(wire({protocol, kind: keyword('full'), token: 'base', view}));
  observer.sent(wire({op: keyword('ack'), token: 'base'}));
  const path = [keyword('subscriptions'), query, keyword('value')];
  observer.received(wire({protocol, kind: keyword('patch'), token: 'later', 'base-token': 'base', changes: [
    [keyword('set'), [keyword('frame-number')], 13],
    [keyword('set'), [...path, keyword('beat')], 50.05],
    [keyword('set'), [...path, keyword('time-ms')], 25025],
  ]}));
  observer.sent(wire({op: keyword('ack'), token: 'later'}));
  assert.deepEqual(samples.map(({frame, beat, timeMs}) => [frame, beat, timeMs]), [
    [12, 50, 25000], [13, 50.05, 25025],
  ]);
  assert.deepEqual(faults, []);
});

test('the observer refuses to attribute a patch to the wrong base', () => {
  const samples = [], faults = [];
  const observer = stateObserver(samples, faults);
  observer.received(wire({protocol: 'tolglow-state/2', kind: keyword('patch'),
    token: 'patch', 'base-token': 'missing', changes: []}));
  observer.sent(wire({op: keyword('ack'), token: 'patch'}));
  assert.deepEqual(samples, []);
  assert.match(faults[0], /no matching base/);
});

test('a correctly positioned owner boundary can fail the phrase oracle by 118.875 pixels', () => {
  const ticks = [{kind: 'phrase', beat: 32}, {kind: 'bar', beat: 40}, {kind: 'phrase', beat: 48}];
  const causal = [{label: 'Bass change', beat: 40}];
  const grid = {origin: 32, x: 461.03125, ppb: 951 / 64};
  const x = beat => grid.x + (beat - grid.origin) * grid.ppb;
  const probe = {at: 135, grid, viewport: {left: 253, centre: 728.5, right: 1204},
    ticks: ticks.map(row => ({kind: row.kind, x: x(row.beat)})),
    causal: causal.map(row => ({label: row.label, x: x(row.beat)})), predicted: []};
  const samples = [
    {...owner, at: 110, beat: 49.9, token: 'before', causal, ticks, predicted: []},
    {...owner, at: 151, beat: 50.1, token: 'after', causal, ticks, predicted: []},
  ];
  const matched = compareGeometry(probe, samples);
  assert.equal(matched.status, 'aligned-with-owner-off-phrase');
  assert.equal(matched.visible[0].phraseErrorPx, 118.875);
  assert.equal(compareGeometry({...probe, causal: [{label: 'Bass change', x: x(40) + 12}]}, samples).status, 'mismatch');
  assert.equal(compareGeometry(probe, [samples[0], {...samples[1], causal: []}]).status, 'unqualified');
});

test('both section lanes follow their acknowledged starts and reject a one-bar shift', () => {
  const ticks = [{kind: 'bar', beat: 40}, {kind: 'phrase', beat: 48}];
  const causal = [{label: 'Bass change', beat: 40}];
  const predicted = [{label: 'A', beat: 56.125}, {label: 'B', beat: 88}];
  const grid = {origin: 32, x: 461, ppb: 951 / 64};
  const x = beat => grid.x + (beat - grid.origin) * grid.ppb;
  const draw = rows => rows.map(({label, beat}) => ({label, x: x(beat)}));
  const probe = {at: 135, grid, viewport: {left: 253, centre: 728.5, right: 1204},
    ticks: ticks.map(row => ({kind: row.kind, x: x(row.beat)})), causal: draw(causal), predicted: draw(predicted)};
  const earlier = {...owner, at: 110, beat: 49.9, token: 'before', causal, predicted, ticks};
  const later = {...earlier, at: 151, beat: 50.1, token: 'after',
    predicted: [{label: 'A', beat: 56.145}]};

  const result = compareGeometry(probe, [earlier, later]);
  assert.equal(result.status, 'aligned-with-owner-off-phrase');
  assert.deepEqual(result.visible.map(row => [row.beat, row.errorPx]), [[40, 0]]);
  assert.deepEqual(result.predictedVisible.map(row => [row.beat, row.errorPx]), [[56.125, 0]]);
  for (const lane of ['causal', 'predicted']) {
    const displaced = {...probe, [lane]: probe[lane].map(row => ({...row, x: row.x + 4 * grid.ppb}))};
    assert.deepEqual(compareGeometry(displaced, [earlier, later]).mismatches, [lane]);
  }
  const missing = {...probe, predicted: probe.predicted.slice(1)};
  assert.deepEqual(compareGeometry(missing, [earlier, later]).mismatches, ['predicted']);
  assert.equal(compareGeometry(probe, [earlier, {...later, predicted: []}]).status, 'unqualified');
});

test('motion diagnostics distinguish interpolation, hold and overshoot', () => {
  const samples = [
    {...owner, at: 0, timeMs: 5000, beat: 10, playing: true},
    {...owner, at: 25, timeMs: 5025, beat: 10.05, playing: true},
    {...owner, at: 55, timeMs: 5025, beat: 10.05, playing: true, stale: {reason: 'late'}},
  ];
  const frames = [
    frame(26, 0, 10), frame(35, -0.2, 10.02), frame(49, -0.5, 10.05),
    frame(66, -0.5, 10.05), frame(101, -0.6, 10.06),
  ];
  const report = compareMotion(frames, samples);
  assert.equal(report.invalidFrames, 0);
  assert.equal(report.movedFraction, 0.75);
  assert.equal(report.intermediate, 1);
  assert.equal(report.heldAtCommit, 1);
  assert.equal(report.staleSamples, 1);
  assert.equal(report.beyondCommit, 1);
  assert.equal(report.backwards, 0);
});

test('stale acknowledgements alone cannot qualify motion below an owner beat', () => {
  const stale = {...owner, at: 0, timeMs: 5000, beat: 10, playing: true, stale: {reason: 'late'}};
  const frames = [frame(1, 0, 9), frame(1000, -1, 9.2), frame(2000, -2, 9.4), frame(3000, -3, 9.6)];
  const report = compareMotion(frames, [stale]);
  assert.equal(report.freshSamples, 0);
  assert.equal(report.intermediate, 0);
  assert.equal(report.unsettled, 2);
});

test('a duplicate ACK cannot renew the interpolation window', () => {
  const baseline = {...owner, at: 0, timeMs: 5000, beat: 10, playing: true};
  const advancing = {...baseline, at: 25, timeMs: 5025, beat: 10.05};
  const stale = {...advancing, at: 900, stale: {reason: 'late'}};
  const frames = [frame(26, 0, 10), frame(35, -0.2, 10.02), frame(890, -0.3, 10.03), frame(905, -0.4, 10.04)];
  const report = compareMotion(frames, [baseline, advancing, stale]);
  assert.equal(report.intermediate, 1);
  assert.equal(report.unsettled, 1);
});

test('a nonfinite or repeated display frame cannot qualify a moved fraction', () => {
  const frames = [frame(1, 0, 10), frame(16, -1, 11), frame(32, -2, 12)];
  for (const invalid of [{x: NaN, beat: null}, {rafAt: 1}]) {
    const report = compareMotion([frames[0], {...frames[1], ...invalid}, frames[2]], []);
    assert.equal(report.invalidFrames, 1);
    assert.equal(report.movedFraction, null);
    assert.equal(report.moved, 0);
    assert.equal(report.intermediate, 0);
  }
});


test('a failing stock tempo check keeps the endpoints and both clock fits', async () => {
  const measurements = {};
  const pixelsPerBeat = 951 / 64;
  const frames = Array.from({length: 181}, (_, index) => ({
    rafAt: 500 + 3049.88 * index / 180,
    at: 540 + 3020 * index / 180,
    x: -87.84 * index / 180,
  }));
  await assert.rejects(checkInitialDesktopMotion(measurements, frames, pixelsPerBeat, async () => 120),
    /scroll speed is the transport tempo/);
  const receipt = measurements.desktopMotion[120];
  assert.deepEqual(receipt.frames, frames);
  assert.deepEqual(receipt.first, frames[0]);
  assert.deepEqual(receipt.last, frames.at(-1));
  assert.ok(Math.abs(receipt.motion.seconds - 3.04988) < 1e-9);
  assert.ok(Math.abs(receipt.readSeconds - 3.02) < 1e-9);
  assert.ok(Math.abs(receipt.endpointBpm.raf - 116.29479635316059) < 1e-9);
  assert.ok(Math.abs(receipt.fittedBpm.raf - receipt.endpointBpm.raf) < 1e-9);
  assert.ok(Math.abs(receipt.fittedBpm.read - receipt.endpointBpm.read) < 1e-9);
  assert.ok(receipt.fittedBpm.read > 117);
});

test('a genuine frame spike still fails with a 120 BPM endpoint rate', async () => {
  const measurements = {};
  const pixelsPerBeat = 951 / 64;
  const distance = 6 * pixelsPerBeat;
  const spike = 8 * distance / 180;
  const frames = Array.from({length: 181}, (_, index) => ({
    rafAt: 3000 * index / 180,
    at: 3000 * index / 180 + 1,
    x: index === 0 ? 0 : -spike - (distance - spike) * (index - 1) / 179,
  }));
  await assert.rejects(checkInitialDesktopMotion(measurements, frames, pixelsPerBeat, async () => 120), /no jumps/);
  const receipt = measurements.desktopMotion[120];
  assert.equal(receipt.endpointBpm.raf, 120);
  assert.ok(receipt.motion.speed.max > receipt.motion.speed.median * 6);
  assert.equal(receipt.frames[1].x, -spike);
});
