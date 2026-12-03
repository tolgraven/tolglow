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
    name, callbackMs: [{median: 1, p95: 2}, {median: 2.5, p95: 5}, {median: 2, p95: 4}][index],
    room: {css: [768, 460], presented: {frames: 480}, invalid: ['headless browser has no foreground display']},
    controls: {observations: 480, changed: [], focusInterrupted: false, first: {
      timelineOpen: name === 'open',
      focusedElement: 'BODY',
      scene: {runtime: 'fixture'}, rig: 'eight fixed heads',
      renderer: {device: 'renderer', targetHz: 60, reducedMotion: true},
      tier: {requested: 'desktop', actual: 'desktop'},
      raster: {scene: [400, 240], backing: [768, 460], scale: 1},
      camera: {name: 'audience', position: [0, 1, 2], target: [0, 0, 0]},
      lighting: {mode: 'hold', fog: 0, fogTime: 0, budget: 4, film: {bloom: 0, grain: 0},
        output: [['head', '{"dimmer":0.45}']], active: 8},
    }},
    transport: {before: {beat: index * 16, bpm: 120, playing: true, runtime: 'fixture', pending: 8},
      after: {beat: (index + 1) * 16, bpm: 120, playing: true, runtime: 'fixture', pending: 5}},
    timeline: name === 'open' ? {before: {beat: 16, events: 8}, after: {beat: 32, events: 5}} : undefined,
  }));
}

test('match the hidden / open / hidden bracket and average the two hidden statistics', () => {
  assert.deepEqual(compareTimelineBudget(matchedArms(), 'desktop', 'fixture'), {
    status: 'matched', baseline: 'mean of bracketing hidden arm statistics',
    addedMedianMs: 1, addedP95Ms: 2, hiddenBracketSpreadMs: {median: 1, p95: 2},
  });
});

test('withhold added time when a control or the fixture workload does not match', () => {
  const cases = [
    ['bracket', arms => arms.reverse()],
    ['Timeline state', arms => { arms[1].controls.first.timelineOpen = false; }],
    ['transport', arms => { arms[1].transport.after.bpm = 90; }],
    ['scheduled workload', arms => { arms[1].transport.before.pending = 0; }],
    ['rendered Timeline', arms => { arms[1].timeline.after.beat = 16; }],
    ['rendered Timeline', arms => { arms[1].timeline.before.events = 0; }],
    ['focus', arms => { arms[1].controls.focusInterrupted = true; }],
    ['DOM focus', arms => { arms[1].controls.first.focusedElement = 'BUTTON'; }],
    ['render continuously', arms => { arms[1].interrupted = true; }],
    ['render continuously', arms => { arms[1].room = null; }],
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
    ['callback timing', arms => { arms[1].callbackMs = null; }],
  ];
  for (const [reason, change] of cases) {
    const arms = matchedArms();
    change(arms);
    const result = compareTimelineBudget(arms, 'desktop', 'fixture');
    assert.equal(result.status, 'unqualified', reason);
    assert.ok(result.reasons.some(problem => problem.includes(reason)), result.reasons.join('; '));
    assert.equal(Object.hasOwn(result, 'addedMedianMs'), false);
    assert.equal(Object.hasOwn(result, 'addedP95Ms'), false);
  }
});
