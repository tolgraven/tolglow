import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync, readFileSync} from 'node:fs';
import {chromium} from 'playwright-core';

// The analytic beams against the raymarch they stand in for (#1531), on the
// generated preview bundle: one beam in an even room, drawn through each fog
// path from the same camera.
async function probe() {
  const {SceneRenderer} = await import('/preview.js');
  const create = () => new SceneRenderer(new OffscreenCanvas(1, 1), null, {worker: true, autoStart: false,
    reducedMotion: true, coarsePointer: false, displayHz: 60, viewport: {width: 320, height: 180, pixelRatio: 1}});
  const engine = create();
  let frame = 0;
  const snapshot = (scene, on) => ({'show-id': 'match', epoch: 1, revision: 1, 'frame-number': ++frame, 'time-ms': 25 * frame,
    rig: {room: {width: 12, height: 5, depth: 10}, trusses: [],
      fixtures: [{id: 'beam', channels: {pan: 1, tilt: 2}, position: scene.position, 'zoom-range-deg': scene.zoom || [10, 30]}]},
    ...(scene.glass ? {'glass-meshes': {ball: {kind: 'sphere'}}, 'glass-volumes': [{id: 'ball', mesh: 'ball', position: scene.glass, 'half-size': [.35, .35, .35]}]} : {}),
    output: {values: {beam: {direction: scene.direction, 'emitted-color': on ? Array(3).fill(scene.level ?? .8) : [0, 0, 0]}}}});
  const linear = v => (v / 255) ** 2.2;
  // The standing haze of fog-field.js.
  const even = target => { target.fog.field.clear(.17); target.fog.field.evenOut(); target.fog.upload(); };
  try {
    if (engine.error) throw Error(engine.error);
    engine.setQuality('desktop'); engine.setFog(1); engine.setWorkLight(0); engine.setLightingMode('hold');
    engine.setFilm({bloom: 0, grain: 0});
    const fog = engine.fog, budget = fog.budget;
    // A light's full-light weight, forced: null leaves the ranking's own.
    let forced = null;
    const assign = engine.assignLights.bind(engine);
    engine.assignLights = lit => { assign(lit); if (forced != null) for (const entry of engine.fixtures) if (entry.light) entry.fullWeight = forced; };
    const half = h => { const e = (h >> 10) & 31, f = h & 1023; return (h & 0x8000 ? -1 : 1) * (e === 0 ? f * 2 ** -24 : (1 + f / 1024) * 2 ** (e - 15)); };
    // The fog's own raster, linear: [green, transmission] per pixel. It holds
    // the march and the analytic beams before the composite and the tone map.
    const readFog = () => {
      const raw = new Uint16Array(fog.width * fog.height * 4), out = [new Float64Array(fog.width * fog.height), new Float64Array(fog.width * fog.height)];
      engine.renderer.readRenderTargetPixels(fog.target, 0, 0, fog.width, fog.height, raw);
      for (let i = 0; i < out[0].length; i++) { out[0][i] = half(raw[i * 4 + 1]); out[1][i] = half(raw[i * 4 + 3]); }
      return out;
    };
    const sum = values => values.reduce((a, b) => a + b, 0);
    const read = () => {
      engine.renderer.setRenderTarget(null);
      const gl = engine.renderer.getContext(), pixels = new Uint8Array(gl.drawingBufferWidth * gl.drawingBufferHeight * 4);
      gl.readPixels(0, 0, gl.drawingBufferWidth, gl.drawingBufferHeight, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
      return pixels;
    };
    // One beam's light: lit frame minus dark frame. `path` null draws no fog at all.
    const shot = (scene, path, shadows = true, weight = null) => {
      engine.camera.position.fromArray(scene.eye); engine.controls.target.fromArray(scene.target); engine.controls.update();
      engine.setFog(path ? 1 : 0);
      // `local` is production in a plume: the march lights only the rays through the plume's box.
      fog.evenPath = path !== 'raymarch'; fog.budget = shadows ? budget : {...budget, shadows: 0};
      let stats = null; forced = weight;
      const rasters = [];
      const frames = [true, false].map(on => {
        engine.update(snapshot(scene, on));
        // The second frame draws the light at its settled detail.
        engine.draw(0); engine.applyLighting(engine.displayedValues); engine.draw(0);
        stats ||= {shadows: engine.beams.stats().shadows, marched: fog.lights.length};
        if (path) rasters.push(readFog());
        return read();
      });
      forced = null;
      if (path && fog.path !== (path === 'local' ? 'raymarch' : path)) throw Error(`drew ${fog.path}, wanted ${path}`);
      stats.march = fog.stats().march;
      const [lit, dark] = frames, light = new Float64Array(lit.length / 4);
      for (let i = 0; i < light.length; i++) light[i] = Math.max(0, linear(lit[i * 4 + 1]) - linear(dark[i * 4 + 1]));
      // The beam's light in the fog raster: lit minus dark.
      const air = path ? rasters[0][0].map((v, i) => v - rasters[1][0][i]) : null;
      // How far the raster's alpha moves with the beam: on the march's path it is the fog's transmission, and no light changes that.
      const alpha = path ? rasters[0][1].reduce((most, v, i) => Math.max(most, Math.abs(v - rasters[1][1][i])), 0) : null;
      return {light, air, alpha, ...stats};
    };
    // Compare the light in the air: pixels where the beam lands on a surface
    // hold the same surface light on both paths and would hide a difference.
    const compare = (scene, path = 'haze') => {
      const surface = shot(scene, null).light, march = shot(scene, 'raymarch'), analytic = shot(scene, path);
      let apart = 0, air = 0, marched = 0, drawn = 0, holes = 0, peak = 0;
      for (let i = 0; i < surface.length; i++) if (surface[i] <= .002) peak = Math.max(peak, march.light[i]);
      for (let i = 0; i < surface.length; i++) {
        // Visibly different: off by a quarter of the brightest lit air in the view.
        if (Math.abs(march.light[i] - analytic.light[i]) > .25 * peak) apart++;
        // Lit by the march, all but dark here: a piece of the beam is missing.
        // The floor for "lit" was .001 of light when a side-on beam had a seventh
        // of the light it has with the side-on gain: the same share of the beam.
        if (march.light[i] > .007 && analytic.light[i] < .5 * march.light[i]) holes++;
        if (surface[i] > .002) continue;
        air++; marched += march.light[i]; drawn += analytic.light[i];
      }
      return {march: marched, analytic: drawn, ratio: drawn / marched, raster: sum(analytic.air) / sum(march.air), marchAir: march.air,
        apart: apart / surface.length, holes, air: air / surface.length,
        marched: [march.marched, analytic.marched], shadows: analytic.shadows, box: analytic.march, whole: march.march, alpha: [march.alpha, analytic.alpha],
        light: analytic.light, marchLight: march.light, surface};
    };
    even(engine);
    const down = {position: [0, 3.5, 0], direction: [0, -1, 0]};
    // Seen side-on, and from above at thirty degrees to the beam, where the
    // chord through the cone is twice as long.
    const side = compare({...down, eye: [0, 1.75, 3], target: [0, 1.75, 0]});
    const along = compare({...down, eye: [0, 4.35, 1.5], target: [0, 1.75, 0]});
    // From inside a wash, looking across it and out through its side.
    const wash = {position: [0, 4, 0], direction: [0, -1, 0], zoom: [46, 46]};
    const inside = compare({...wash, eye: [.3, 1.5, 0], target: [5, 1.5, 0]});
    // A flood so wide that the far cap of its bounding frustum lies beyond the camera's far plane.
    const flood = compare({position: [0, 4.5, 0], direction: [0, -1, 0], zoom: [160, 160], level: .3, eye: [0, 1.3, 4.5], target: [0, 1.3, 0]});
    // A beam that ends on the speaker stack: the fog behind the stack is in its shadow.
    const blocked = {position: [3, 3.5, -3.1], direction: [1.74, -2.6, 0], eye: [3.5, 1.6, 3.5], target: [4.9, 1.2, -3.1]};
    const shadowed = compare(blocked), unshadowed = shot(blocked, 'haze', false);
    // The light a shadow map takes out of the air beyond the stack, and how
    // much of it the analytic shadow leaves compared with the march.
    let shaft = 0, leak = 0;
    for (let i = 0; i < unshadowed.light.length; i++) {
      if (shadowed.surface[i] > .002) continue;
      const removed = unshadowed.light[i] - shadowed.light[i];
      if (removed <= 0) continue;
      shaft += removed; leak += Math.max(0, shadowed.light[i] - shadowed.marchLight[i]);
    }
    fog.budget = budget;
    // A bar one pixel wide, on an even and on an odd column: the reduced
    // raster has a sample at the depth of one of the two and none at the
    // other's. Of the beam's light on the bar's pixels without the bar, a bar
    // behind the beam keeps it and a bar in front of the beam hides it.
    const Mesh = fog.quad.constructor, Plane = fog.quad.geometry.constructor;
    const bar = new Mesh(new Plane(1, 3.2), engine.materials.wall); engine.scene.add(bar); bar.visible = false;
    const across = {...down, eye: [0, 1.75, 3], target: [0, 1.75, 0]};
    const kept = (z, side, x = 0, scene = across) => {
      const plain = () => {
        engine.camera.position.fromArray(scene.eye); engine.controls.target.fromArray(scene.target); engine.controls.update();
        engine.setFog(0); engine.setWorkLight(1); engine.update(snapshot(scene, false));
        engine.draw(0); engine.applyLighting(engine.displayedValues); engine.draw(0);
        const pixels = read(); engine.setWorkLight(0); return pixels;
      };
      const pixel = 2 * (scene.eye[2] - z) * Math.tan(engine.camera.fov * Math.PI / 360) / engine.renderer.getContext().drawingBufferHeight;
      bar.position.set((Math.round(x / pixel) + side / 2) * pixel, 1.75, z); bar.scale.x = pixel;
      // Edge smoothing would blend a one-pixel bar with the lit air beside it.
      const edges = engine.edges.enabled; engine.edges.enabled = false;
      const open = shot(scene, 'haze').light, bare = plain();
      bar.visible = true;
      const barred = plain(), behind = shot(scene, 'haze').light;
      bar.visible = false; engine.edges.enabled = edges;
      let pixels = 0, before = 0, after = 0;
      for (let i = 0; i < open.length; i++) if (Math.abs(bare[i * 4 + 1] - barred[i * 4 + 1]) >= 3) { pixels++; before += open[i]; after += behind[i]; }
      return {pixels, lit: before, kept: after / before};
    };
    const crossed = [-1, 1].map(side => kept(-2, side)), hidden = [-1, 1].map(side => kept(1.5, side));
    // Far off the view's axis, where a ray's length and its view depth part:
    // a bar 0.4 m of view depth behind the beam, on the lines of sight through it.
    const aside = {position: [1.8, 3.5, 0], direction: [0, -1, 0], eye: [0, 1.75, 3], target: [0, 1.75, 0]};
    const offAxis = [-1, 1].map(side => kept(-.4, side, 1.8 * 3.4 / 3, aside));
    // A glass ball in front of the beam, under the work light: glass takes the
    // fog in front of it from the march's raster, and there is none on the
    // haze path. The ball looks the same on both.
    const ball = {...across, glass: [0, 1.5, 1.5]};
    const glassy = (path, scene) => {
      engine.camera.position.fromArray(scene.eye); engine.controls.target.fromArray(scene.target); engine.controls.update();
      engine.setFog(1); engine.setWorkLight(1); fog.evenPath = path !== 'raymarch';
      for (let i = 0; i < 2; i++) { engine.update(snapshot(scene, false)); engine.draw(0); engine.applyLighting(engine.displayedValues); engine.draw(0); }
      const pixels = read(); engine.setWorkLight(0);
      if (fog.path !== path) throw Error(`drew ${fog.path}, wanted ${path}`);
      return pixels;
    };
    const glassHaze = glassy('haze', ball), glassMarch = glassy('raymarch', ball), noGlass = glassy('haze', across);
    const glass = {pixels: 0, apart: 0};
    for (let i = 0; i < glassHaze.length; i += 4) if (Math.abs(glassHaze[i + 1] - noGlass[i + 1]) >= 6) { glass.pixels++; glass.apart += Math.abs(glassHaze[i + 1] - glassMarch[i + 1]); }
    glass.apart /= glass.pixels;
    // A plume two seconds old at the upstage machine, and a beam that starts
    // well clear of it and ends in it. Production marches only the plume's
    // box with lights; the rest of the beam is analytic.
    // (A calm field evens a plume out on its first step; the frames below take none.)
    fog.burst({duration: .6}); fog.field.calm = false;
    for (let i = 0; i < 40; i++) fog.field.advance(.05);
    fog.upload();
    const plume = {position: [0, 3.5, 0], direction: [-4.08, -3.2, -2.4], eye: [-1, 1.8, 3.4], target: [-2.6, 1.5, -1.4]};
    const local = compare(plume, 'local');
    // A light fading into its slot, and one with no share of it: the analytic
    // pass draws what the march does not, on a march of the room and of the box.
    // (About two thirds of this raster's light is the floor bounce in the
    // plume, which no weight changes: a lost beam share moves `whole` by a third of it.)
    const fades = [.5, 0].map(weight => {
      const whole = shot(plume, 'raymarch', true, weight).air, split = shot(plume, 'local', true, weight).air;
      const peak = whole.reduce((a, b) => Math.max(a, b), 0);
      return {weight, whole: sum(whole) / sum(local.marchAir), local: sum(split) / sum(whole),
        apart: whole.reduce((n, v, i) => n + (Math.abs(v - split[i]) > .25 * peak), 0) / whole.length};
    });
    // A thin bar two metres behind a beam that is clear of the box. No sample
    // of the reduced raster stands for the bar's pixels, so the composite
    // integrates them itself, and the beam in front of the bar is still there.
    bar.position.set(0, 1.75, -2); bar.scale.x = .03; bar.visible = true;
    const thin = compare(across, 'local');
    engine.scene.remove(bar); bar.geometry.dispose();
    // Under the work light with the beam dark: the rays that are not marched
    // with lights carry the same ambient light and transmission as the rest.
    engine.setWorkLight(1);
    const ambient = ['raymarch', 'local'].map(path => {
      fog.evenPath = path !== 'raymarch'; engine.update(snapshot(plume, false));
      engine.draw(0); engine.applyLighting(engine.displayedValues); engine.draw(0);
      return readFog();
    });
    const far = (a, b) => a.reduce((most, v, i) => Math.max(most, Math.abs(v - b[i])), 0);
    const lightless = {peak: ambient[0][0].reduce((a, b) => Math.max(a, b), 0), light: far(ambient[0][0], ambient[1][0]), transmission: far(ambient[0][1], ambient[1][1])};
    engine.setWorkLight(0);
    even(engine);
    // The path follows the fog: even air is analytic, a plume is marched.
    engine.setFog(1); fog.evenPath = true;
    engine.update(snapshot(down, true)); engine.draw(0);
    const paths = [[fog.path, fog.lights.length, engine.beams.count]];
    fog.burst(); engine.draw(0);
    paths.push([fog.path, fog.lights.length]);
    even(engine); engine.draw(0);
    paths.push([fog.path, fog.lights.length, engine.beams.count]);
    engine.setQuality('low'); engine.update(snapshot(down, true)); engine.draw(0);
    // The low tier marches nothing, a plume's box or not: every beam is the analytic pass's.
    fog.burst(); fog.field.calm = false;
    for (let i = 0; i < 40; i++) fog.field.advance(.05);
    fog.upload(); engine.draw(0);
    const low = [fog.mode, fog.path, fog.lights.length, fog.plumeMin.x < fog.plumeMax.x, fog.stats().march];
    // A renderer that has drawn nothing but even air already holds the
    // programs of the march, and of beams that sample a plume.
    const fresh = create(), programs = [];
    try {
      const count = () => fresh.renderer.info.programs.length;
      fresh.setQuality('desktop'); fresh.setFog(1); even(fresh);
      fresh.update(snapshot(down, true)); fresh.draw(0);
      programs.push([fresh.fog.path, count()]);
      fresh.fog.burst(); fresh.draw(0);
      programs.push([fresh.fog.path, count()]);
      fresh.setQuality('low'); even(fresh); fresh.update(snapshot(down, true)); fresh.draw(0);
      programs.push([fresh.fog.path, fresh.fog.even, count()]);
      fresh.fog.burst(); fresh.draw(0);
      programs.push([fresh.fog.path, fresh.fog.even, count()]);
    } finally { fresh.dispose(); }
    const strip = ({light, marchLight, marchAir, surface, ...rest}) => rest;
    return {side: strip(side), along: strip(along), inside: strip(inside), flood: strip(flood), shadowed: strip(shadowed), local: strip(local),
      fades, thin: strip(thin), crossed, hidden, offAxis, glass, lightless, shaft, leak, unshadowedShadows: unshadowed.shadows, paths, low, programs};
  } finally { engine.dispose(); }
}

test('analytic beams match the raymarch from outside and inside the cone, shadows included, and take over an even room', {timeout: 300000}, async t => {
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
    for (const [name, view] of Object.entries({side: r.side, along: r.along, inside: r.inside, flood: r.flood, shadowed: r.shadowed})) {
      assert.ok(view.march > 1 && view.air > .05, `${name}: the beam is visible in the air`);
      // The old cones lost half their light seen along the beam.
      assert.ok(Math.abs(view.ratio - 1) < .08, `${name}: analytic / raymarch ${view.ratio}`);
      assert.ok(view.apart < .0005, `${name}: ${view.apart} of the pixels differ visibly`);
      assert.ok(view.holes <= 10, `${name}: ${view.holes} pixels of the beam are missing`);
      assert.deepEqual(view.marched, [1, 0], 'the march lights the beam on its path only');
    }
    // The plume: the local march against a march of the whole room.
    assert.ok(r.local.march > 1 && r.local.air > .05, 'the beam and the plume are visible');
    assert.ok(Math.abs(r.local.ratio - 1) < .08, `local / whole march ${r.local.ratio}`);
    // In the fog's own linear raster, before the tone map compresses it.
    assert.ok(Math.abs(r.local.raster - 1) < .03, `local / whole march in the fog raster ${r.local.raster}`);
    for (const fade of r.fades) {
      assert.ok(Math.abs(fade.whole - 1) < .04, `at weight ${fade.weight} the beam keeps its light: ${fade.whole}`);
      assert.ok(Math.abs(fade.local - 1) < .03 && fade.apart < .001, `at weight ${fade.weight} local / whole march ${fade.local}, ${fade.apart} apart`);
    }
    assert.ok(typeof r.thin.box === 'object' && r.thin.holes <= 10 && Math.abs(r.thin.ratio - 1) < .08, `in front of a thin bar: ${r.thin.holes} holes, ratio ${r.thin.ratio}`);
    // The same bar in an even room, where the analytic pass draws the whole beam.
    for (const bar of [...r.crossed, ...r.hidden, ...r.offAxis]) assert.ok(bar.pixels > 50 && bar.lit > .2, `the bar crosses the beam: ${JSON.stringify(bar)}`);
    // (Less than all of it on screen: the tone map compresses light over the bar's lit face.)
    for (const pair of [r.crossed, r.offAxis]) {
      for (const bar of pair) assert.ok(bar.kept > .7, `a beam in front of a thin bar keeps ${bar.kept} of its light there`);
      assert.ok(Math.abs(pair[0].kept - pair[1].kept) < .05, `with a sample at the bar's depth or without one: ${pair.map(bar => bar.kept)}`);
    }
    for (const bar of r.hidden) assert.ok(bar.kept < .05, `a beam behind a thin bar leaves ${bar.kept} of its light on it`);
    assert.ok(r.glass.pixels > 500 && r.glass.apart < 6, `glass in an even room: ${JSON.stringify(r.glass)}`);
    // The beams add nothing to the march's transmission.
    assert.ok(r.local.alpha.every(v => v < .002), `the march's transmission moved with the beam: ${r.local.alpha}`);
    assert.ok(r.lightless.peak > .001, 'the work light is in the fog');
    assert.ok(r.lightless.light < .005 * r.lightless.peak && r.lightless.transmission < .005, `lightless rays differ: ${JSON.stringify(r.lightless)}`);
    assert.ok(r.local.apart < .0005 && r.local.holes <= 10, `local march differs: ${r.local.apart}, ${r.local.holes} holes`);
    assert.deepEqual([r.local.marched, r.local.whole], [[1, 1], 'room']);
    const size = [0, 1, 2].map(axis => r.local.box.max[axis] - r.local.box.min[axis]);
    assert.ok(size.every(v => v > .5) && size[0] * size[1] * size[2] < .25 * 12 * 5 * 10, `the plume's box is ${size} m`);
    for (const view of [r.side, r.along, r.inside, r.flood, r.shadowed]) assert.deepEqual([view.box, view.whole], ['none', 'room']);
    assert.equal(r.shadowed.shadows, 1); assert.equal(r.unshadowedShadows, 0);
    assert.ok(r.shaft > .005 * r.shadowed.march, `without its shadow map the beam passes through the stack (${r.shaft})`);
    assert.ok(r.leak < .25 * r.shaft, `the analytic shadow stops the beam where the march does (${r.leak} of ${r.shaft})`);
    assert.deepEqual(r.paths, [['haze', 0, 1], ['raymarch', 1], ['haze', 0, 1]]);
    assert.deepEqual(r.low, ['haze', 'haze', 0, true, 'none']);
    const [evenRoom, plume, lowEven, lowPlume] = r.programs;
    assert.deepEqual([evenRoom[0], plume[0]], ['haze', 'raymarch']);
    assert.equal(plume[1], evenRoom[1], 'the march is compiled before the first plume');
    assert.deepEqual([lowEven.slice(0, 2), lowPlume.slice(0, 2)], [['haze', true], ['haze', false]]);
    assert.equal(lowPlume[2], lowEven[2], 'the beams that sample a plume are compiled before the first plume');
  } finally { await browser.close(); }
});
