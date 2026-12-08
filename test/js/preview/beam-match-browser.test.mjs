import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync, readFileSync} from 'node:fs';
import {chromium} from 'playwright-core';

// The analytic beams against the raymarch they stand in for (#1531), on the
// generated preview bundle: one beam in an even room, drawn through each fog
// path from the same camera.
async function probe() {
  const {SceneRenderer} = await import('/preview.js');
  const engine = new SceneRenderer(new OffscreenCanvas(1, 1), null, {worker: true, autoStart: false,
    reducedMotion: true, coarsePointer: false, displayHz: 60, viewport: {width: 320, height: 180, pixelRatio: 1}});
  let frame = 0;
  const snapshot = (scene, on) => ({'show-id': 'match', epoch: 1, revision: 1, 'frame-number': ++frame, 'time-ms': 25 * frame,
    rig: {room: {width: 12, height: 5, depth: 10}, trusses: [],
      fixtures: [{id: 'beam', channels: {pan: 1, tilt: 2}, position: scene.position, 'zoom-range-deg': [10, 30]}]},
    output: {values: {beam: {direction: scene.direction, 'emitted-color': on ? [.8, .8, .8] : [0, 0, 0]}}}});
  const read = () => {
    engine.renderer.setRenderTarget(null);
    const gl = engine.renderer.getContext(), pixels = new Uint8Array(gl.drawingBufferWidth * gl.drawingBufferHeight * 4);
    gl.readPixels(0, 0, gl.drawingBufferWidth, gl.drawingBufferHeight, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
    return pixels;
  };
  const linear = v => (v / 255) ** 2.2;
  try {
    if (engine.error) throw Error(engine.error);
    engine.setQuality('desktop'); engine.setFog(1); engine.setWorkLight(0); engine.setLightingMode('hold');
    engine.setFilm({bloom: 0, grain: 0});
    const fog = engine.fog, budget = fog.budget;
    const even = () => { fog.field.clear(.1); fog.field.evenOut(); fog.upload(); };
    // One beam's light in the air and on the room: lit frame minus dark frame.
    const shot = (scene, path, shadows = true) => {
      engine.camera.position.fromArray(scene.eye); engine.controls.target.fromArray(scene.target); engine.controls.update();
      fog.evenPath = path === 'haze'; fog.budget = shadows ? budget : {...budget, shadows: 0};
      let stats = null;
      const frames = [true, false].map(on => {
        engine.update(snapshot(scene, on));
        // The second frame draws the light at its settled detail.
        engine.draw(0); engine.applyLighting(engine.displayedValues); engine.draw(0);
        stats ||= {shadows: engine.beams.stats().shadows, marched: fog.lights.length};
        return read();
      });
      if (fog.path !== path) throw Error(`drew ${fog.path}, wanted ${path}`);
      const [lit, dark] = frames, light = new Float64Array(lit.length / 4);
      let sum = 0;
      for (let i = 0; i < light.length; i++) {
        light[i] = Math.max(0, linear(lit[i * 4 + 1]) - linear(dark[i * 4 + 1])); sum += light[i];
      }
      return {sum, light, ...stats};
    };
    const compare = scene => {
      const march = shot(scene, 'raymarch'), analytic = shot(scene, 'haze');
      let apart = 0;
      for (let i = 0; i < march.light.length; i++) if (Math.abs(march.light[i] - analytic.light[i]) > .05) apart++;
      return {march: march.sum, analytic: analytic.sum, ratio: analytic.sum / march.sum, apart: apart / march.light.length,
        marched: [march.marched, analytic.marched], shadows: analytic.shadows, light: analytic.light, marchLight: march.light};
    };
    even();
    const down = {position: [0, 3.5, 0], direction: [0, -1, 0]};
    // Seen side-on, and from above at thirty degrees to the beam: the chord
    // through the cone is twice as long there.
    const side = compare({...down, eye: [0, 1.75, 3], target: [0, 1.75, 0]});
    const along = compare({...down, eye: [0, 4.35, 1.5], target: [0, 1.75, 0]});
    // A beam that ends on the speaker stack: the fog behind the stack is in its shadow.
    const blocked = {position: [3, 3.5, -3.1], direction: [1.74, -2.6, 0], eye: [3.5, 1.6, 3.5], target: [4.9, 1.2, -3.1]};
    const shadowed = compare(blocked), unshadowed = shot(blocked, 'haze', false);
    // Pixels where fog is lit beyond the stack: without the shadow map, and
    // with it but not in the march.
    let shaft = 0, leak = 0;
    for (let i = 0; i < unshadowed.light.length; i++) {
      if (unshadowed.light[i] - shadowed.light[i] > .0008) shaft++;
      if (shadowed.light[i] - shadowed.marchLight[i] > .0008) leak++;
    }
    fog.budget = budget;
    // The path follows the fog: even air is analytic, a plume is marched, and
    // neither change builds a program.
    fog.evenPath = true;
    engine.update(snapshot(down, true)); engine.draw(0);
    const programs = engine.renderer.info.programs.length;
    const paths = [[fog.path, fog.lights.length, engine.beams.count]];
    fog.burst(); engine.draw(0);
    paths.push([fog.path, fog.lights.length]);
    even(); engine.draw(0);
    paths.push([fog.path, fog.lights.length, engine.beams.count]);
    const programsAfter = engine.renderer.info.programs.length;
    engine.setQuality('low'); engine.update(snapshot(down, true)); engine.draw(0);
    fog.burst(); engine.draw(0);
    const low = [fog.mode, fog.path, fog.lights.length];
    const strip = ({light, marchLight, ...rest}) => rest;
    return {side: strip(side), along: strip(along), shadowed: strip(shadowed), shaft, leak, unshadowedShadows: unshadowed.shadows,
      paths, low, programs, programsAfter};
  } finally { engine.dispose(); }
}

test('analytic beams match the raymarch from any angle, shadows included, and take over an even room', {timeout: 300000}, async t => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Set CHROMIUM_PATH for the WebGL scene test');
  const asset = new URL('../../../resources/studio/preview.js', import.meta.url);
  const browser = await chromium.launch({executablePath, args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
  try {
    const page = await browser.newPage(), errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.route('http://localhost/match', route => route.fulfill({contentType: 'text/html', body: '<p>match</p>'}));
    await page.route('http://localhost/preview.js', route => route.fulfill({contentType: 'text/javascript', body: readFileSync(asset)}));
    await page.goto('http://localhost/match');
    const r = await page.evaluate(probe);
    t.diagnostic(JSON.stringify(r));
    assert.deepEqual(errors, []);
    for (const view of [r.side, r.along, r.shadowed]) {
      assert.ok(view.march > 1, 'the beam is visible');
      // The old cones lost half their light seen along the beam.
      assert.ok(Math.abs(view.ratio - 1) < .08, `analytic / raymarch ${view.ratio}`);
      assert.ok(view.apart < .002, `${view.apart} of the pixels differ visibly`);
      assert.deepEqual(view.marched, [1, 0], 'the march lights the beam on its path only');
    }
    assert.ok(r.along.march > r.side.march * 1.5, 'more fog is lit along the beam');
    assert.equal(r.shadowed.shadows, 1); assert.equal(r.unshadowedShadows, 0);
    assert.ok(r.shaft >= 12, `without its shadow map the beam passes through the stack (${r.shaft} pixels)`);
    assert.ok(r.leak <= 2, `the analytic shadow stops the beam where the march does (${r.leak} pixels)`);
    assert.deepEqual(r.paths, [['haze', 0, 1], ['raymarch', 1], ['haze', 0, 1]]);
    assert.deepEqual(r.low, ['haze', 'haze', 0]);
    assert.equal(r.programsAfter, r.programs, 'both paths are compiled before they are needed');
  } finally { await browser.close(); }
});
