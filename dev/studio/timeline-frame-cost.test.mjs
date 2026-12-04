import test from 'node:test';
import assert from 'node:assert/strict';
import {compareTimelineBudget, frameCostSummary, installCallbackMeter, timelineBudgetOrder} from './timeline-frame-cost.mjs';

test('sum callbacks sharing a display timestamp across microtasks and exclude the edge frames', async () => {
  let now = 0;
  const pending = new Map();
  let id = 0;
  const target = {
    document: new EventTarget(), performance: {now: () => now},
    requestAnimationFrame(fn) { pending.set(++id, fn); return id; },
  };
  installCallbackMeter(target);
  const activity = detail => target.document.dispatchEvent(Object.assign(new Event('tolglow-preview-activity'), {detail}));
  activity(true);
  target.startRoomPassSample();
  for (const [time, costs] of [[12, [15]], [30, [3, 4]], [47, [2]], [64, [1]]]) {
    for (const cost of costs) {
      const handle = target.requestAnimationFrame(function(stamp) {
        assert.equal(this, target); assert.equal(stamp, time); now += cost;
      });
      pending.get(handle).call(target, time);
      await Promise.resolve();
    }
  }
  activity(false); activity(true);
  const {rows, interrupted} = target.finishRoomPassSample();
  assert.equal(interrupted, true);
  assert.deepEqual(rows, [{time: 30, callbacks: 2, costMs: 7}, {time: 47, callbacks: 1, costMs: 2}]);
  assert.deepEqual(frameCostSummary(rows), {median: 2, p95: 7, max: 7});
  target.startRoomPassSample();
  assert.deepEqual(target.finishRoomPassSample(), {rows: [], interrupted: false});
  assert.throws(() => frameCostSummary([]), /No complete/);
});

test('matched sampling catches brief control and document-focus changes without charging the observer', () => {
  let now = 0, pending, focused = true, tier = 'desktop';
  const target = Object.assign(new EventTarget(), {
    document: Object.assign(new EventTarget(), {hasFocus: () => focused}),
    performance: {now: () => now},
    requestAnimationFrame(fn) { pending = fn; },
    readTimelineBudgetControls() { now += 10; return {tier}; },
  });
  installCallbackMeter(target);
  target.document.dispatchEvent(Object.assign(new Event('tolglow-preview-activity'), {detail: true}));
  target.startRoomPassSample();
  for (const [time, choice] of [[10, 'desktop'], [20, 'mobile'], [30, 'desktop'], [40, 'desktop']]) {
    tier = choice;
    target.requestAnimationFrame(() => { now += 2; });
    pending(time);
  }
  focused = false;
  target.dispatchEvent(new Event('blur'));
  focused = true;
  const {rows, interrupted, controls} = target.finishRoomPassSample();
  assert.deepEqual(rows.map(row => row.costMs), [2, 2]);
  assert.equal(interrupted, false, 'focus is independent of Room activity');
  assert.equal(controls.focusInterrupted, true);
  assert.deepEqual(controls.changed, ['tier']);
  assert.equal(controls.observations, 6);
  assert.deepEqual(controls.costs, [10, 10, 10, 10, 10, 10]);
});

function matchedArms() {
  return timelineBudgetOrder.map((name, index) => ({
    name, frames: 478, callbackMs: [{median: 1, p95: 2}, {median: 2.5, p95: 5}, {median: 1.125, p95: 2.25}][index],
    room: {css: [768, 460], presented: {frames: 480, hz: 60}, windowRaf: {hz: 60},
      invalid: [], policySamples: [{measuredDisplayHz: 60}],
      sampleBoundaryEpochMs: {start: 10000 * index, end: 10000 * index + 8000}},
    controls: {observations: 480, changed: [], focusInterrupted: false, first: {
      timelineOpen: name === 'open',
      focusedElement: 'BODY',
      scene: {runtime: 'fixture'}, rig: 'eight fixed heads',
      renderer: {device: 'renderer', software: false, reducedMotion: true}, targetHz: 60,
      tier: {requested: 'desktop', actual: 'desktop'},
      raster: {scene: [400, 240], backing: [768, 460], scale: 1},
      camera: {name: 'audience', position: [0, 1, 2], target: [0, 0, 0]},
      lighting: {mode: 'hold', fog: 0, fogTime: 0, budget: 4, film: {bloom: 0, grain: 0},
        output: [['head', '{"dimmer":0.45}']], active: 8},
    }},
    transport: {before: {beat: index * 16, bpm: 120, playing: true, runtime: 'fixture', pending: 8,
      readMs: {start: 10000 * index, end: 10000 * index + 10}, fired: [{id: 'prior', beat: -1}]},
      after: {beat: (index + 1) * 16, bpm: 120, playing: true, runtime: 'fixture', pending: 5,
        readMs: {start: 10000 * index + 8000, end: 10000 * index + 8010}, fired: [{id: `event-${index}`, beat: index * 16 + 4}]}},
    timeline: name === 'open' ? {before: {beat: 16, readMs: 10015, events: [{id: 'event-1', state: 'pending'}]},
      after: {beat: 32, readMs: 18015, events: [{id: 'event-1', state: 'fired'}]}} : undefined,
  }));
}

const display = {refreshHz: 60, displayId: 'external', windowId: 14, pid: 32};
const openProgress = {ownerBeats: 16, renderedBeats: 16, readSkewMs: 0, requestUncertaintyMs: 10,
  expectedBeats: 16, toleranceBeats: 1.02, matches: true};
const calibration = () => ({profileDir: '/qa/profile', samples: [0, 10000, 20000].flatMap(start =>
  [1000, 3000, 5000, 7000].map(offset => ({...display, profileDir: '/qa/profile', atEpochMs: start + offset,
    frontmost: true, fitsDisplay: true})))});
const physical = (arms, observation = calibration()) => compareTimelineBudget(arms, 'desktop', 'fixture',
  {physical: true, headed: true, calibration: observation});

test('match the hidden / open / hidden bracket and average the two hidden statistics', () => {
  assert.deepEqual(physical(matchedArms()), {
    status: 'attributed', controls: 'matched', baseline: 'mean of bracketing hidden arm statistics',
    addedMedianMs: 1.4375, addedP95Ms: 2.875, hiddenBracketSpreadMs: {median: .125, p95: .25},
    hiddenBracketLimitMs: {median: .25, p95: .5}, display, openProgress,
    openCadence: {roomHz: 60, windowHz: 60, roomFrames: 480, completeCallbackTimestamps: 478},
  });
});

test('withhold added time when a control or the fixture workload does not match', () => {
  const cases = [
    ['bracket', arms => arms.reverse()],
    ['Timeline state', arms => { arms[1].controls.first.timelineOpen = false; }],
    ['transport', arms => { arms[1].transport.after.bpm = 90; }],
    ['scheduled workload', arms => { arms[1].transport.before.pending = 0; }],
    ['newly fired', arms => { arms[1].transport.after.fired = [{id: 'prior', beat: 18}]; }],
    ['newly fired', arms => { arms[1].transport.after.fired[0].beat = 15; }],
    ['Rendered Timeline', arms => { arms[1].timeline.after.beat = 16; }],
    ['Rendered Timeline', arms => { arms[1].timeline.after.beat = 16.001; }],
    ['Rendered Timeline', arms => { arms[1].timeline.after.events[0].state = 'pending'; }],
    ['focus', arms => { arms[1].controls.focusInterrupted = true; }],
    ['DOM focus', arms => { arms[1].controls.first.focusedElement = 'BUTTON'; }],
    ['activity', arms => { arms[1].interrupted = true; }],
    ['activity', arms => { arms[1].room = null; }],
    ['Room CSS size', arms => { arms[1].room.css = [750, 450]; }],
    ['fixed render tier', arms => { arms[1].controls.first.tier.requested = 'auto'; }],
    ['lighting', arms => { arms[1].controls.first.lighting.output[0][1] = '{"dimmer":0.31}'; }],
    ['lighting', arms => { arms[1].controls.first.lighting.fog = 0.4; }],
    ['lighting', arms => { arms[1].controls.first.lighting.fogTime = 0.04; }],
    ['raster', arms => { arms[1].controls.first.raster.backing[0]--; }],
    ['camera', arms => { arms[1].controls.first.camera.position[0]++; }],
    ['renderer', arms => { arms[1].controls.first.renderer.device = 'different'; }],
    ['rig', arms => { arms[1].controls.first.rig = 'another rig'; }],
    ['controls changed', arms => { arms[1].controls.changed = ['tier']; }],
    ['target changed', arms => { arms[1].controls.changed = ['targetHz']; }],
    ['200 complete', arms => { arms[0].frames = 199; }],
    ['configured cadence', arms => { arms[0].room.presented.hz = 55; }],
    ['observed display rate', arms => { arms[2].room.windowRaf.hz = 14; }],
    ['baseline limit', arms => { arms[2].callbackMs.p95 = 2.6; }],
  ];
  for (const [reason, change] of cases) {
    const arms = matchedArms();
    change(arms);
    const result = physical(arms);
    assert.equal(result.status, 'unqualified', reason);
    assert.ok(result.reasons.some(problem => problem.includes(reason)), result.reasons.join('; '));
    assert.equal(Object.hasOwn(result, 'addedMedianMs'), false);
    assert.equal(Object.hasOwn(result, 'addedP95Ms'), false);
  }
});

test('use the observed software replay as a layout smoke without attributing added time', () => {
  const arms = matchedArms();
  arms.forEach((arm, i) => {
    arm.frames = [47, 26, 113][i];
    arm.room.presented = {frames: [5, 3, 3][i], hz: [5, 3, 3][i] / 8};
    arm.room.windowRaf.hz = [6.1, 3.5, 14.3][i];
    arm.controls.first.renderer.software = true;
    arm.callbackMs.p95 = [52.665, 80, 27.670][i];
  });
  assert.deepEqual(compareTimelineBudget(arms, 'desktop', 'fixture'), {status: 'software-smoke', controls: 'matched', openProgress});
  const rejected = physical(arms);
  assert.match(rejected.reasons.join('\n'), /hardware renderer/);
  assert.equal(Object.hasOwn(rejected, 'addedP95Ms'), false);
});

test('compare owner and rendered beat progress using the measured read skew', () => {
  const arms = matchedArms();
  arms[1].timeline.after.readMs += 600;
  arms[1].timeline.after.beat += 1.2;
  const matched = physical(arms);
  assert.equal(matched.status, 'attributed');
  assert.equal(matched.openProgress.readSkewMs, 600);
  assert.equal(matched.openProgress.expectedBeats, 17.2);

  arms[1].timeline.after.beat = 16.001;
  const frozen = physical(arms);
  assert.equal(frozen.status, 'unqualified');
  assert.equal(frozen.openProgress.matches, false);
  assert.equal(Object.hasOwn(frozen, 'addedP95Ms'), false);
});

test('report a slower open arm or an open stall with healthy hidden controls', () => {
  const arms = matchedArms();
  const open = arms[1];
  open.frames = 238;
  open.room.presented = {frames: 240, hz: 30};
  open.room.windowRaf.hz = 30;
  assert.equal(physical(arms).status, 'attributed');
  assert.equal(physical(arms).openCadence.roomHz, 30);

  open.room.presented = {frames: 1, hz: 0.125};
  open.room.invalid = ['fewer than two completed renderer frames'];
  open.frames = 26;
  open.timeline.after.beat = open.timeline.before.beat;
  const stalled = physical(arms);
  assert.equal(stalled.status, 'stalled');
  assert.equal(stalled.openCadence.roomFrames, 1);
  assert.equal(Object.hasOwn(stalled, 'addedP95Ms'), false);
});

test('require an independent owned foreground display receipt and allow a slower display than the tier', () => {
  const arms = matchedArms();
  for (const arm of arms) arm.controls.first.targetHz = 120;
  assert.equal(physical(arms).status, 'attributed', 'a 60 Hz monitor limits the achievable Room cadence');
  for (const change of [samples => samples.splice(0, 4), samples => { samples[5].frontmost = false; },
    samples => { samples[7].displayId = 'laptop'; }, samples => { samples[0].profileDir = '/other/chrome'; }]) {
    const observation = calibration();
    change(observation.samples);
    const result = physical(arms, observation);
    assert.equal(result.status, 'unqualified');
    assert.match(result.reasons[0], /Independent/);
    assert.equal(Object.hasOwn(result, 'addedP95Ms'), false);
  }
});
