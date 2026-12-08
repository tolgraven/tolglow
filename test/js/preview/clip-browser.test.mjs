import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync, readFileSync} from 'node:fs';
import {chromium} from 'playwright-core';
import {clipSchedule, clipMeters} from '../../../js/preview/clip.js';

// room-clip/2 (#840): bar-aligned clips of committed frames at beat subdivisions.
const frames = [0, .3, 1, 2.5, 4, 7.9, 8].map((beat, i) => ({beat, snapshot: {'frame-number': i}, meters: {flashing: i / 10, strobe: i % 2}}));

test('clips sample the latest committed frame at each beat subdivision', () => {
  const {start, end, samples} = clipSchedule(frames, {fromBar: 0, bars: 2, framesPerBeat: 2});
  assert.equal(start, 0); assert.equal(end, 8); assert.equal(samples.length, 16);
  assert.deepEqual(samples.slice(0, 7).map(s => [s.beat, s.frame]), [[0, 0], [.5, 1], [1, 2], [1.5, 2], [2, 2], [2.5, 3], [3, 3]]);
  assert.deepEqual(samples.at(-1), {index: 15, beat: 7.5, frame: 4});
  // Every committed frame in the window keeps its meters, sampled or not.
  assert.deepEqual(clipMeters(frames, clipSchedule(frames, {fromBar: 0, bars: 2, framesPerBeat: 2})).map(m => [m.beat, m.frame, m.strobe]),
    [[0, 0, 0], [.3, 1, 1], [1, 2, 0], [2.5, 3, 1], [4, 4, 0], [7.9, 5, 1]]);
  // A window past the passage's end would show frozen frames.
  assert.throws(() => clipSchedule(frames, {fromBar: 1, bars: 2}), /passage ends at beat 8/);
  const longer = [...frames, {beat: 15.9, snapshot: {'frame-number': 7}, meters: {flashing: 1, strobe: 1}}];
  const later = clipSchedule(longer, {fromBar: 1, bars: 2, framesPerBeat: 8});
  assert.equal(later.samples[0].frame, 4);
  // The frame on screen at the start counts even when it was committed before the window.
  const shifted = [{beat: 3.9, snapshot: {'frame-number': 0}, meters: {flashing: .8, strobe: 1}}, {beat: 4.2, snapshot: {'frame-number': 1}}, {beat: 12, snapshot: {'frame-number': 2}}];
  assert.deepEqual(clipMeters(shifted, clipSchedule(shifted, {fromBar: 1, bars: 2})).map(m => [m.beat, m.strobe]), [[3.9, 1], [4.2, null]]);
});

test('clips are whole bars, two to eight of them, over ordered frames', () => {
  for (const window of [{fromBar: 0, bars: 1}, {fromBar: 0, bars: 9}, {fromBar: .5, bars: 2}, {fromBar: -1, bars: 2}])
    assert.throws(() => clipSchedule(frames, window), RangeError, JSON.stringify(window));
  assert.throws(() => clipSchedule([frames[1], frames[0]], {fromBar: 0, bars: 2}), RangeError);
  assert.throws(() => clipSchedule(frames.slice(1), {fromBar: 0, bars: 2}), /No committed frame/);
});

async function probe() {
  const {ClipRenderer, CLIP_RENDERER} = await import('/preview.js');
  const rig = {room: {width: 12, height: 5, depth: 10}, trusses: [{id: 't', position: [0, 4.35, -1], length: 11}],
    fixtures: Array.from({length: 12}, (_, i) => ({id: 'h' + String(i).padStart(2, '0'), channels: {pan: 1, tilt: 2},
      position: [-5 + i * .9, 3.55, -1], 'zoom-range-deg': [8, 40]}))};
  const palette = [[1, .25, .08], [.15, .35, 1], [.9, .1, .7], [.2, 1, .45]];
  // One committed frame every quarter beat over two bars; heads sweep and blink.
  const passage = seed => Array.from({length: 33}, (_, n) => ({beat: n / 4, meters: {flashing: n % 4 ? 0 : .5, strobe: 0},
    snapshot: {'show-id': 'clip', epoch: 1, revision: 1, 'frame-number': n, 'time-ms': 125 * n, rig,
      output: {atmosphere: {'mixed-density': .4}, values: Object.fromEntries(rig.fixtures.map((f, i) => [f.id,
        (n + i + seed) % 5 ? {direction: [Math.sin(n * .2 + i + seed) * .5, -1, .2], 'emitted-color': palette[(i + seed) % 4], zoom: .3}
          : {direction: [0, -1, 0], 'emitted-color': [0, 0, 0]}]))}}}));
  const opts = {size: [192, 108], framesPerBeat: 2};
  const run = async (renderer, seed) => {
    const sums = [];
    const manifest = await renderer.render(passage(seed), {fromBar: 0, bars: 2}, (i, rgba) => {
      let s = 0; for (let k = 0; k < rgba.length; k += 4) s += rgba[k] + rgba[k + 1] + rgba[k + 2]; sums.push(s);
    });
    return {manifest, sums};
  };
  const a = new ClipRenderer(opts);
  try {
    const first = await run(a, 0);
    const repeat = await run(a, 0);
    const other = await run(a, 1);
    const again = await run(a, 0);
    const fresh = new ClipRenderer(opts); const third = await run(fresh, 0); fresh.dispose();
    let badCamera = null; try { await new ClipRenderer({...opts, camera: null}).render(passage(0), {fromBar: 0, bars: 2}); } catch (error) { badCamera = error.name; }
    let oversize = null; try { new ClipRenderer({size: [4000, 3000]}).dispose(); } catch (error) { oversize = error.name; }
    const digests = r => r.manifest.frames.map(f => f.digest);
    return {renderer: CLIP_RENDERER, manifest: {...first.manifest, frames: first.manifest.frames.slice(0, 3)},
      count: first.manifest.frames.length, meters: first.manifest.meters.length,
      first: digests(first), repeat: digests(repeat), again: digests(again), fresh: digests(third), other: digests(other), sums: first.sums,
      spots: a.engine.spots.length, quality: a.engine.quality, oversize, badCamera, fog: {time: a.engine.fog.field.time, sources: a.engine.fog.field.sources.length}};
  } finally { a.dispose(); }
}

test('room-clip/2 renders a passage the same way every time, from any history', {timeout: 300000}, async t => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Set CHROMIUM_PATH for the WebGL clip test');
  const asset = new URL('../../../resources/studio/preview.js', import.meta.url);
  const browser = await chromium.launch({executablePath, args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
  try {
    const page = await browser.newPage(), errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.route('http://localhost/clip', route => route.fulfill({contentType: 'text/html', body: '<p>clip</p>'}));
    await page.route('http://localhost/preview.js', route => route.fulfill({contentType: 'text/javascript', body: readFileSync(asset)}));
    await page.goto('http://localhost/clip');
    const r = await page.evaluate(probe);
    t.diagnostic(JSON.stringify({manifest: r.manifest, spots: r.spots, quality: r.quality}));
    assert.deepEqual(errors, []);
    assert.equal(r.manifest.renderer, 'room-clip/2'); assert.equal(r.quality, 'desktop');
    assert.ok(r.spots > 0, 'clips keep full lights');
    assert.equal(r.count, 16); assert.equal(r.meters, 32, 'every committed frame in the window has its meters');
    assert.deepEqual(r.manifest.frames.map(f => [f.beat, f.committedFrame]), [[0, 0], [.5, 2], [1, 4]]);
    assert.deepEqual(r.manifest.size, [192, 108]); assert.equal(r.manifest.camera.name, 'foh');
    assert.deepEqual(r.repeat, r.first, 'same passage repeated');
    assert.deepEqual(r.again, r.first, 'same passage after another clip');
    assert.deepEqual(r.fresh, r.first, 'same passage in a new renderer');
    assert.notDeepEqual(r.other, r.first, 'a different take renders differently');
    assert.ok(new Set(r.first).size > 4, 'moving heads change the frames');
    assert.ok(r.sums.every(s => s > 0));
    assert.deepEqual(r.fog, {time: 0, sources: 0});
    assert.equal(r.oversize, 'RangeError'); assert.equal(r.badCamera, 'RangeError');
  } finally { await browser.close(); }
});
