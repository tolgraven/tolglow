import test from 'node:test';
import assert from 'node:assert/strict';
import { ShowAtmosphere, FAINT_DENSITY } from '../../../js/preview/show-atmosphere.js';
import { FogField } from '../../../js/preview/fog-field.js';

const fogger = (id, position, local, emitted, flow = 2) => ({
  'fixture-id': id,
  position,
  direction: [1, 0.2, 0],
  'local-m3': local,
  'emitted-m3': emitted,
  'flow-m3-s': flow
});
const sample = (time, sources, mixed = 0, volume = 120) => ({
  'sample-time-ms': time,
  epoch: 1,
  'volume-m3': volume,
  'mixed-m3': mixed,
  'mixed-density': mixed / volume,
  sources
});
const near = (actual, expected) =>
  assert.ok(Math.abs(actual - expected) < 1e-5, `${actual} != ${expected}`);
const field = () => new FogField({ room: [10, 3, 4], grid: [20, 12, 16] });

test('accepted equivalent output is distributed once, independent of draw and show update rates', () => {
  const model = new ShowAtmosphere(),
    volume = field();
  const empty = sample(0, [fogger('a', [-2, 0.3, 0], 0, 0)]);
  model.accept('venue', empty);
  model.paint(volume, 0);
  near(volume.stats().massEstimate, 0);
  const live = sample(500, [fogger('a', [-2, 0.3, 0], 0.8, 1), fogger('b', [2, 0.3, 0], 0.1, 0.2)], 0.3);
  model.accept('venue', live);
  model.paint(volume, 0);
  near(volume.stats().massEstimate, 1.2);
  assert.ok(volume.stats().maximumDensity > 10 * volume.stats().meanDensity);
  for (let i = 0; i < 80; i++) {
    model.accept('venue', live);
    model.paint(volume, 1 / 120);
  }
  near(volume.stats().massEstimate, 1.2);
  assert.equal(model.accept('venue', empty), false);
  const mixed = sample(1000, [fogger('a', [-2, 0.3, 0], 0, 1, 0)], 1.2);
  model.accept('venue', mixed);
  model.paint(volume, 0);
  near(volume.stats().maximumDensity, 0.01);
  near(volume.stats().massEstimate, 1.2);
  assert.equal(model.stats().localVolumeM3, 0);
});

test('epoch, visibility and grid changes restore only mass still present in the latest sample', () => {
  const model = new ShowAtmosphere(),
    a = field();
  model.accept('old show', sample(100, [fogger('left', [-2, 0.2, 0], 10, 200)]));
  model.paint(a, 0);
  model.suspend();
  const latest = sample(90000, [fogger('left', [-2, 0.2, 0], 0.35, 1500, 0)], 3);
  model.accept('old show', latest);
  model.paint(a, 0);
  near(a.stats().massEstimate, 3.35);
  const b = new FogField({ grid: [14, 10, 8], room: [10, 3, 4] });
  model.paint(b, 0);
  near(b.stats().massEstimate, 3.35);
  model.accept('new show', sample(0, []));
  model.paint(b, 0);
  near(b.stats().massEstimate, 0);
  assert.equal(model.stats().foggerCount, 0);
});

test('one cubic metre of room haze halves in concentration at twice the venue volume', () => {
  for (const [w, v] of [
    [10, 120],
    [20, 240]
  ]) {
    const a = new ShowAtmosphere(),
      f = new FogField({ grid: [18, 8, 8], room: [w, 3, 4] });
    a.accept('venue', sample(0, [], 1, v));
    a.paint(f, 0);
    near(f.stats().meanDensity, 1 / v);
    near(f.stats().massEstimate, 1);
  }
});

test('a second presentation at the same clock time may change the delivered DMX or venue', () => {
  const model = new ShowAtmosphere(), volume = field();
  const off = sample(100, [fogger('nozzle', [1, 1, 1], 0, 0, 0)]);
  const on = sample(100, [fogger('nozzle', [1, 1, 1], 0, 0, 4)]);
  assert.ok(model.accept('venue', off));
  assert.equal(model.accept('venue', structuredClone(off)), false);
  assert.ok(model.accept('venue', on));
  assert.equal(model.sample.sources[0]['flow-m3-s'], 4);
  model.suspend();
  assert.equal(model.accept('venue', sample(50, [])), false);
  assert.ok(model.accept('venue', sample(100, [], .6)));
  model.paint(volume, 0);
  near(volume.stats().massEstimate, .6);
});

test('what is left of a plume joins the even room once it is too thin to see', () => {
  const model = new ShowAtmosphere(),
    volume = new FogField({ room: [12, 5, 10], grid: [32, 16, 28] });
  // A 3.5 m³ burst that stopped at zero seconds. The host mixes it into the
  // room with an eight-second time constant, so its local volume never
  // reaches zero.
  const at = (seconds, mixed = 60) =>
    sample(1000 * seconds, [fogger('a', [-4, 0.3, -2], 3.5 * Math.exp(-seconds / 8), 3.5, 0)], mixed, 600);
  let even = null;
  for (let seconds = 0; seconds <= 90; seconds += 0.25) {
    model.accept('venue', at(seconds));
    model.paint(volume, 0);
    if (!model.plume) even ??= seconds;
    else assert.equal(even, null, 'a decaying plume never comes back');
  }
  assert.ok(even > 10 && even < 60, `even after ${even} s`);
  assert.ok(model.stats().localVolumeM3 > 0);
  assert.equal(model.stats().plume, false);
  const { maximumDensity, meanDensity } = volume.stats();
  near(maximumDensity, 0.1);
  near(meanDensity, 0.1);
  // The cells already hold this level: nothing to paint or upload.
  model.accept('venue', at(90.25));
  assert.equal(model.paint(volume, 0), false);
  model.accept('venue', at(90.5, 66));
  assert.equal(model.paint(volume, 0), true);
  near(volume.stats().maximumDensity, 0.11);
  // Just before it joined, the densest cell stood less than the threshold above the room.
  const late = new ShowAtmosphere();
  let peak = 0;
  for (let seconds = 0; seconds < even; seconds += 0.25) {
    late.accept('venue', at(seconds));
    late.paint(volume, 0);
    peak = volume.stats().maximumDensity - 0.1;
  }
  assert.ok(peak > 0 && peak <= 2 * FAINT_DENSITY, `${peak} above the room`);
  // While the leftover only thins the grid is not painted at all: no parcel
  // is deposited, also after the view was hidden and its history rebuilt.
  const cells = volume.data;
  volume.data = new Proxy(cells, { set() { throw new Error('painted a faint room'); } });
  model.accept('venue', at(90.75, 66));
  assert.equal(model.paint(volume, 0), false);
  volume.data = cells;
  model.suspend();
  model.accept('venue', at(140, 66));
  model.paint(volume, 0);
  assert.equal(model.plume, false);
  near(volume.stats().maximumDensity, 0.11);
  // New output is a plume again, also when a second sample arrives before the paint.
  model.accept('venue', sample(140500, [fogger('a', [-4, 0.3, -2], 3.5, 7, 0)], 66, 600));
  model.accept('venue', sample(140600, [fogger('a', [-4, 0.3, -2], 3.45, 7, 0)], 66, 600));
  model.paint(volume, 0);
  assert.equal(model.plume, true);
  assert.ok(volume.stats().maximumDensity > 1);
});
