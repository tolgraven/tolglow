import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync, readFileSync} from 'node:fs';
import {chromium} from 'playwright-core';

// room-look/3 (#851): fixed cameras over committed frames, pinned fog and clocks.
async function probe() {
  const {LookRenderer, lookCameras, summarizeSamples, contactSheet, lookDigest} = await import('/preview.js');
  const rig = {room: {width: 12, height: 5, depth: 10}, trusses: [{id: 't', position: [0, 4.35, -1], length: 11}],
    // More fixtures than the low tier's 32 meshes: the rest are meshless beams.
    fixtures: Array.from({length: 40}, (_, i) => ({id: 'h' + String(i).padStart(2, '0'), channels: {pan: 1, tilt: 2},
      position: [-5 + (i % 10) * 1.1, 3.55, -3 + Math.floor(i / 10) * 2], 'zoom-range-deg': [8, 40]}))};
  const palette = [[1, .25, .08], [.15, .35, 1], [.9, .1, .7], [.2, 1, .45]];
  const frame = (n, lit = () => true) => ({'show-id': 'look', epoch: 1, revision: 1, 'frame-number': n, 'time-ms': 25 * n, rig,
    output: {atmosphere: {'mixed-density': .4}, values: Object.fromEntries(rig.fixtures.map((f, i) => [f.id, lit(i)
      ? {direction: [Math.sin(n * .3 + i) * .5, -1, .2], 'emitted-color': palette[i % 4], zoom: .3}
      : {direction: [0, -1, 0], 'emitted-color': [0, 0, 0]}]))}});
  const hex = async bytes => lookDigest(bytes);
  const a = new LookRenderer(), b = new LookRenderer({size: [160, 90]});
  try {
    const first = a.render(frame(7));
    const again = a.render(frame(7));
    // Different history in between: another frame, then the same one.
    a.render(frame(30)); const later = a.render(frame(7));
    const fresh = new LookRenderer(); const other = fresh.render(frame(7)); fresh.dispose();
    const dark = a.render(frame(8, () => false));
    // Sparse frames: fewer lit than the 32 mesh slots. Which unlit heads have
    // bodies must not depend on the previous sparse frame.
    const sparseA = frame(40, i => i < 10), sparseB = frame(41, i => i >= 30);
    const sparseFirst = a.render(sparseA); a.render(sparseB); const sparseAgain = a.render(sparseA);
    const sparseFresh = new LookRenderer(); const sparseOther = sparseFresh.render(sparseA); sparseFresh.dispose();
    let oversize = null; try { new LookRenderer({size: [640, 360]}).dispose(); } catch (error) { oversize = error.name; }
    const sum = buffer => buffer.reduce((s, v, i) => (i & 3) === 3 ? s : s + v, 0);
    const samples = [9, 10, 11, 12].map(n => a.render(frame(n)));
    const summary = summarizeSamples(samples), sheet = contactSheet(summary);
    const still = summarizeSamples([9, 9, 9, 9].map(n => a.render(frame(n))));
    const large = b.render(frame(7));
    const engine = a.engine, telemetry = engine.getTelemetry();
    return {
      cameras: first.cameras, size: first.size, largeSize: large.size, largeBytes: large.views.foh.length,
      digests: await Promise.all(first.cameras.map(name => hex(first.views[name]))),
      again: await Promise.all(first.cameras.map(name => hex(again.views[name]))),
      later: await Promise.all(first.cameras.map(name => hex(later.views[name]))),
      fresh: await Promise.all(first.cameras.map(name => hex(other.views[name]))),
      sparse: await Promise.all(first.cameras.map(name => hex(sparseFirst.views[name]))),
      sparseAgain: await Promise.all(first.cameras.map(name => hex(sparseAgain.views[name]))),
      sparseFresh: await Promise.all(first.cameras.map(name => hex(sparseOther.views[name]))), oversize,
      lit: first.cameras.map(name => sum(first.views[name])), dark: first.cameras.map(name => sum(dark.views[name])),
      motion: summary.cameras.map(name => sum(summary.views[name].difference)),
      stillMotion: still.cameras.map(name => sum(still.views[name].difference)),
      sheet: [sheet.width, sheet.height, sheet.rgba.length], frames: summary.frames,
      fog: {mode: engine.fog.mode, time: engine.fog.field.time, sources: engine.fog.field.sources.length, atmosphere: Boolean(engine.fog.showAtmosphere)},
      lod: telemetry.lightLod, spots: engine.spots.length, pixels: telemetry.pixels, quality: telemetry.quality,
      timing: first.timing, cameraSet: lookCameras(rig.room, rig.fixtures)};
  } finally { a.dispose(); b.dispose(); }
}

test('room-look/3 renders three fixed cameras deterministically from committed frames', {timeout: 180000}, async t => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Set CHROMIUM_PATH for the WebGL look test');
  const asset = new URL('../../../resources/studio/preview.js', import.meta.url);
  const browser = await chromium.launch({executablePath, args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
  try {
    const page = await browser.newPage(), errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.route('http://localhost/look', route => route.fulfill({contentType: 'text/html', body: '<p>look</p>'}));
    await page.route('http://localhost/preview.js', route => route.fulfill({contentType: 'text/javascript', body: readFileSync(asset)}));
    await page.goto('http://localhost/look');
    const r = await page.evaluate(probe);
    t.diagnostic(JSON.stringify({timing: r.timing, lit: r.lit, dark: r.dark, motion: r.motion, lod: r.lod, pixels: r.pixels}));
    assert.deepEqual(errors, []);
    assert.deepEqual(r.cameras, ['foh', 'top', 'side']);
    assert.deepEqual(r.size, [96, 54]); assert.deepEqual(r.pixels, [96, 54]);
    assert.deepEqual(r.largeSize, [160, 90]); assert.equal(r.largeBytes, 160 * 90 * 4);
    assert.equal(r.quality, 'low'); assert.equal(r.spots, 0);
    // Every lit fixture is a faked beam, meshless ones included.
    assert.equal(r.lod.budget, 0); assert.equal(r.lod.fakedBeams, 40);
    // Show atmosphere is ignored; the haze field never runs its clock.
    assert.deepEqual(r.fog, {mode: 'haze', time: 0, sources: 0, atmosphere: false});
    // Same frame, same bytes: repeated, after other frames, and in a new renderer.
    assert.deepEqual(r.again, r.digests, "again"); assert.deepEqual(r.later, r.digests, "later"); assert.deepEqual(r.fresh, r.digests, "fresh");
    assert.equal(new Set(r.digests).size, 3, 'cameras see different views');
    assert.deepEqual(r.sparseAgain, r.sparse); assert.deepEqual(r.sparseFresh, r.sparse);
    assert.equal(r.oversize, 'RangeError');
    r.lit.forEach((value, i) => assert.ok(value > r.dark[i] * 1.2, `camera ${i} shows the lit rig`));
    r.motion.forEach(value => assert.ok(value > 0, 'moving heads give a difference image'));
    assert.deepEqual(r.stillMotion, [0, 0, 0]);
    assert.deepEqual(r.sheet, [192, 162, 192 * 162 * 4]); assert.deepEqual(r.frames, [9, 10, 11, 12]);
  } finally { await browser.close(); }
});
