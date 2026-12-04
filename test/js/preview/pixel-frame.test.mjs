import assert from 'node:assert/strict';
import test from 'node:test';
import * as THREE from 'three';
import {createDiffuserTubes} from '../../../js/preview/diffuser-tubes.js';
import {LightingSamples} from '../../../js/preview/lighting-samples.js';
import {draftPixelProjector, pixelOrder} from '../../../js/preview/pixel-frame.js';

const fixture = (layout, index) => ({id: layout + index, 'pixel-layout-id': layout,
  'pixel-index': index, 'diffuser-radius-m': .04, position: [index, 0, layout === 'B' ? 1 : 0]});

test('packed sleeve colours follow physical indices within first-appearance layout order', () => {
  const fixtures = [fixture('B', 1), fixture('A', 1), fixture('A', 0), fixture('B', 0)];
  assert.deepEqual(pixelOrder(fixtures).map(strip => [strip.start, ...strip.pixels.map(pixel => pixel.id)]),
    [[0, 'B0', 'B1'], [2, 'A0', 'A1']]);
  const room = new THREE.Group(), tubes = createDiffuserTubes(fixtures, room);
  const colors = new Float32Array([1,0,0,0, 0,1,0,0, 0,0,1,0, .5,.5,.5,0]);
  for (const tube of tubes) tube.update({}, colors);
  const first = room.children[0].geometry.attributes.color;
  const second = room.children[1].geometry.attributes.color;
  assert.ok(Math.abs(first.getX(0) - .84) < 1e-6);
  assert.ok(Math.abs(first.getY(0) - .16) < 1e-6);
  assert.ok(Math.abs(second.getX(0) - .08) < 1e-6);
  assert.ok(Math.abs(second.getZ(0) - .92) < 1e-6);
});

test('a same-count live repatch lights an unsaved diffuser draft by fixture ID', () => {
  const extra = Array.from({length: 137}, (_, i) => fixture('C', i));
  const committed = [fixture('A', 0), fixture('A', 1), fixture('B', 0), fixture('B', 1), fixture('B', 2), ...extra];
  const draft = [fixture('A', 0), fixture('A', 1), fixture('A', 2), fixture('B', 0), fixture('B', 1), ...extra];
  const packed = {
    rgba: Float32Array.from(committed.flatMap(({id}) => {
      if (id === 'B0') return [0, 0, 1, 2];
      return id.startsWith('A') ? [1, 0, 0, 0] : [0, 1, 0, 0];
    })),
    shutters: new Float64Array(committed.length * 2).fill(NaN)
  };
  packed.shutters.set([.2001, 7], 4);
  const values = Object.fromEntries(committed.slice(0, 128).map(({id}) => [id, {}]));
  const project = draftPixelProjector(committed, draft);
  const pixels = project(packed, values);
  assert.deepEqual(Array.from(pixels.rgba.subarray(8, 16)), [0, 0, 0, 4, 0, 0, 1, 2]);
  assert.deepEqual(Array.from(pixels.shutters.subarray(4, 8)), [NaN, NaN, .2001, 7]);
  assert.equal(values.C136, undefined);
  assert.deepEqual(Array.from(pixels.rgba.subarray(-4)), [0, 1, 0, 0]);

  const room = new THREE.Group(), tubes = createDiffuserTubes(draft, room);
  const samples = new LightingSamples();
  samples.accept({output: {values, pixels}}, draft, 0);
  for (const tube of tubes) tube.update(values, samples.pixels(draft.length, 0));
  const colors = room.children[0].geometry.attributes.color;
  assert.ok(Math.abs(colors.getX(colors.count - 1) - .16) < 1e-6);
  assert.equal(colors.getZ(colors.count - 1), 0);

  const withKeyed = project(packed, {A2: {'emitted-color': [0, .5, 0], 'cut?': true, channels: {shutter: .2}}});
  assert.deepEqual(Array.from(withKeyed.rgba.subarray(8, 12)), [0, .5, 0, 1]);
  assert.deepEqual(Array.from(withKeyed.shutters.subarray(4, 6)), [NaN, .2]);
  assert.deepEqual(Array.from(pixels.rgba.subarray(8, 12)), [0, 0, 0, 4], 'prior samples retain ownership');
  assert.deepEqual(Array.from(packed.rgba.subarray(8, 12)), [0, 0, 1, 2], 'the committed sample is untouched');
  assert.equal(project({...packed, rgba: packed.rgba.subarray(4)}, values), null);
});

test('the same ordered diffuser IDs reuse the committed frame across geometry edits', () => {
  const committed = [fixture('A', 1), fixture('B', 0), fixture('A', 0)];
  const draft = [fixture('A', 0), fixture('A', 1), {...fixture('B', 0), position: [2, 1, 0]}];
  const packed = {rgba: new Float32Array(12), shutters: new Float64Array(6)};
  assert.equal(draftPixelProjector(committed, draft)(packed), packed);
});

const packet = (n, rgb, flags, shutters, cut = false) => ({
  'runtime-id': 'host', 'show-id': 'room', epoch: 1, revision: 1,
  'frame-number': n, 'time-ms': 25 * n, 'cut?': cut,
  output: {pixels: {
    rgba: Float32Array.from(flags.flatMap(flag => [...rgb, flag])),
    shutters: Float64Array.from(shutters)
  }}
});

test('pixel sampling compares both shutter fields exactly and uses the ordinary cut rules', () => {
  const rig = {}, samples = new LightingSamples();
  const before = packet(1, [1,0,0], [0,0,1,0,2,4], [NaN,NaN, .2,NaN, 5,7, 5,7, NaN,NaN, NaN,NaN]);
  const after = packet(2, [0,0,1], [0,0,0,0,0,0], [NaN,NaN, .2001,NaN, 5,7, 5,8, NaN,NaN, NaN,NaN]);
  assert.equal(Math.round(.2 * 255), Math.round(.2001 * 255));
  samples.setMode('interpolate');
  samples.accept(before, rig, 100);
  samples.accept(after, rig, 125);
  const sampled = samples.pixels(6, 137.5);
  assert.deepEqual([0,1,2,3,4,5].map(i => Array.from(sampled.subarray(i * 4, i * 4 + 3))),
    [[.5,0,.5], [0,0,1], [.5,0,.5], [0,0,1], [0,0,1], [0,0,1]]);
  const cut = packet(3, [0,1,0], [0,0,0,0,0,0], after.output.pixels.shutters, true);
  samples.accept(cut, rig, 150);
  assert.equal(samples.pixels(6, 151), cut.output.pixels.rgba);
  assert.equal(samples.pixels(5, 151), null);
});
