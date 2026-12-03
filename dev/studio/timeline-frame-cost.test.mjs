import test from 'node:test';
import assert from 'node:assert/strict';
import {installCallbackMeter, frameCostSummary} from './timeline-frame-cost.mjs';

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
