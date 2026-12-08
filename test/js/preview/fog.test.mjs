import test from 'node:test';
import assert from 'node:assert/strict';
import { performance } from 'node:perf_hooks';
import { FogField, FOG_PUMP, FOG_QUALITY, FLOW_PER_STRENGTH, MAX_DENSITY, STANDING_HAZE, intersectRoom, intersectCone, integrateHomogeneous } from '../../../js/preview/fog-field.js';
import {VolumetricFog, PLUME_DENSITY, SCATTER_SIDE, SCATTER_NARROW_DEG, scatterPhase, scatterPhaseGLSL} from '../../../js/preview/fog.js';

const near = (a, b, tolerance = 1e-6) => assert.ok(Math.abs(a - b) < tolerance, `${a} != ${b}`);

test('quality changes keep linked material owners and carry the live fog field forward', () => {
  const fog = new VolumetricFog({}, {quality: 'mobile'});
  fog.setRoom([10, 4, 8]);
  fog.setAmount(.62);
  fog.burst({position: [0, .3, -2], duration: 1, strength: 1});
  fog.update(.1);
  const {volumeMaterial, compositeMaterial, density, target} = fog;
  const field = fog.field, time = field.time, sources = field.sources;
  let freed = 0;
  density.addEventListener('dispose', () => {freed++;});
  fog.setQuality('desktop');
  assert.deepEqual(fog.field.grid, FOG_QUALITY.desktop.grid);
  assert.deepEqual(fog.field.room, [10, 4, 8]);
  assert.equal(fog.field.time, time);
  assert.deepEqual(fog.field.sources, sources);
  assert.equal(fog.amount, .62);
  assert.equal(fog.volumeMaterial, volumeMaterial);
  assert.equal(fog.compositeMaterial, compositeMaterial);
  assert.equal(fog.target, target);
  assert.equal(fog.compositeUniforms.densityTexture.value, fog.density);
  assert.equal(fog.uniforms.raySteps.value, FOG_QUALITY.desktop.steps);
  const desktopDensity = fog.density;
  fog.setQuality('desktop');
  assert.equal(fog.density, desktopDensity);
  assert.equal(freed, 1);
  fog.dispose();
});

test('fog upload keeps uniform haze coarse and pads dense cells through interpolation support', () => {
  const fog = new VolumetricFog({}, {quality: 'mobile'});
  try {
    fog.setRoom([8, 4, 8]);
    fog.field.clear(.15); fog.upload();
    const lower = fog.uniforms.detailMin.value, upper = fog.uniforms.detailMax.value;
    assert.ok(lower.x > upper.x);
    const [nx, ny, nz] = fog.field.grid;
    fog.field.data[2 + 3 * nx + 4 * nx * ny] = .8; fog.upload();
    lower.toArray().forEach((value, i) => near(value, [(1 / nx - .5) * 8, 2 / ny * 4, (3 / nz - .5) * 8][i]));
    upper.toArray().forEach((value, i) => near(value, [(4 / nx - .5) * 8, 5 / ny * 4, (6 / nz - .5) * 8][i]));
    fog.field.clear(0); fog.upload();
    assert.ok(lower.x > upper.x);
  } finally {fog.dispose();}
});

test('analytic positive cone intervals retain narrow shafts and reject the backward cone', () => {
  const hit = intersectCone([-1, 0, -2], [1, 0, 0], [0, 0, 0], [0, 0, -1], .01, [0, 10]);
  near(hit[0], 1 - 2 * Math.tan(.01)); near(hit[1], 1 + 2 * Math.tan(.01));
  assert.equal(intersectCone([-1, 0, 2], [1, 0, 0], [0, 0, 0], [0, 0, -1], .1, [0, 10]), null);
  assert.deepEqual(intersectCone([0, 0, 2], [0, 0, -1], [0, 0, 0], [0, 0, -1], .1, [0, 10], 6), [2, 8]);
  assert.deepEqual(intersectCone([0, 0, -2], [0, 0, 1], [0, 0, 0], [0, 0, -1], .1, [0, 10]), [0, 2]);
  // Independent point-membership oracle, including near-parallel directions.
  let seed = 37;
  const random = () => { seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0; return seed / 4294967296; };
  for (let n = 0; n < 200; n++) {
    const origin = [random() * 6 - 3, random() * 6 - 3, random() * 6 - 3];
    const raw = [random() * 2 - 1, random() * 2 - 1, random() * 2 - 1], length = Math.hypot(...raw);
    const direction = raw.map(v => v / length), angle = .02 + random() * .7;
    const interval = intersectCone(origin, direction, [0, 0, 0], [0, 0, -1], angle, [0, 8], 6);
    for (let sample = 0; sample < 80; sample++) {
      const distance = (sample + .37) / 10, p = origin.map((v, i) => v + direction[i] * distance);
      const inside = -p[2] >= Math.cos(angle) * Math.hypot(...p) && Math.hypot(...p) <= 6;
      assert.equal(Boolean(interval && distance >= interval[0] && distance <= interval[1]), inside);
    }
  }
});

test('finite aperture covers the optical lens and excludes the volume behind its plane', () => {
  const angle = .1, radius = .12, apexDistance = radius / Math.tan(angle), apex = [0, 0, apexDistance];
  const lens = intersectCone([1, 0, 0], [-1, 0, 0], apex, [0, 0, -1], angle, [0, 2], 0, apexDistance);
  near(lens[0], 1 - radius); near(lens[1], 1 + radius);
  assert.equal(intersectCone([1, 0, .01], [-1, 0, 0], apex, [0, 0, -1], angle, [0, 2], 0, apexDistance), null);
  const axial = intersectCone([0, 0, 2], [0, 0, -1], apex, [0, 0, -1], angle, [0, 10], 0, apexDistance);
  near(axial[0], 2); near(axial[1], 10);
});
function moments(field) {
  const [nx, ny, nz] = field.grid, [sx, sy, sz] = field.spacing;
  let mass = 0, y = 0, support = 0;
  for (let z = 0; z < nz; z++) for (let j = 0; j < ny; j++) for (let x = 0; x < nx; x++) {
    const density = field.data[x + j * nx + z * nx * ny];
    mass += density; y += (j + .5) * sy * density;
    if (density > .001) support++;
  }
  return { y: mass ? y / mass : 0, support, mass: mass * sx * sy * sz };
}

test('empty atmosphere stays empty without a source', () => {
  const field = new FogField({ grid: [12, 8, 12], initialHaze: 0 });
  for (let n = 0; n < 100; n++) field.advance(.05);
  assert.ok(field.data.every(v => v === 0));
  assert.ok(field.temperature.every(v => v === 0));
  assert.deepEqual(integrateHomogeneous(0, 12, 100), { transmittance: 1, inscatter: 0 });
});

test('standing haze holds its level without simulation or invented structures', () => {
  const field = new FogField({ grid: [12, 8, 12] });
  assert.equal(field.standing, STANDING_HAZE);
  // The first step finds the field even; nothing changes after it.
  assert.equal(field.advance(.05), 1);
  assert.ok(field.settled);
  let changed = 0;
  for (let n = 0; n < 12000; n++) changed += field.advance(.05);
  assert.equal(changed, 0, 'ten minutes of an even room report no change to upload');
  assert.equal(field.steps, 1);
  near(field.time, 600.05, 1e-6);
  assert.ok(field.data.every(v => v === Math.fround(STANDING_HAZE)));
  const {meanDensity, maximumDensity, standingDensity, settled} = field.stats();
  assert.deepEqual([meanDensity, maximumDensity, standingDensity, settled],
    [Math.fround(STANDING_HAZE), Math.fround(STANDING_HAZE), STANDING_HAZE, true]);
});

test('a burst emits its rated volume, mixes into the closed room and ends as even haze above the standing level', () => {
  const field = new FogField({ grid: [16, 10, 16], room: [12, 5, 10] });
  const volume = 600, standing = STANDING_HAZE * volume;
  // 21.6 m³, a tenth of a Fog press: a cloud small enough to watch spread.
  const strength = 5.4 / FLOW_PER_STRENGTH;
  field.burst({ duration: 4, strength });
  const emitted = 4 * strength * FLOW_PER_STRENGTH;
  for (let n = 0; n < 80; n++) field.advance(.05);
  const pumped = field.stats();
  assert.equal(pumped.activeSources, 0);
  // Only clearance has acted on the excess: at most 4 s of a 180 s half-life.
  assert.ok(pumped.massEstimate - standing < emitted && pumped.massEstimate - standing > emitted * .98,
    `${pumped.massEstimate - standing} of ${emitted} m³`);
  assert.ok(pumped.maximumDensity > 10 * pumped.meanDensity, 'fresh fog is a dense local cloud');
  // One minute on, the walls have kept every cubic metre in the room.
  for (let n = 0; n < 1200; n++) field.advance(.05);
  const mixing = field.stats(), expected = emitted * 2 ** (-62 / 180);
  near(mixing.massEstimate - standing, expected, emitted * .03);
  assert.ok(mixing.maximumDensity < STANDING_HAZE + .2, 'the cloud has spread');
  // It ends as one even level, still above the standing haze, with no more steps.
  let seconds = 64;
  while (!field.settled && seconds < 600) { field.advance(.05); seconds += .05; }
  assert.ok(field.settled && seconds < 400, `settled after ${seconds} s`);
  const even = field.stats();
  assert.equal(even.maximumDensity, even.meanDensity);
  assert.ok(even.meanDensity > STANDING_HAZE + .005);
  near(even.massEstimate - standing, emitted * 2 ** (-seconds / 180), emitted * .03);
  const steps = field.steps;
  // The even excess keeps clearing, refreshed about once a second, down to the standing haze and no further.
  let refreshes = 0;
  for (let n = 0; n < 200; n++) refreshes += field.advance(.05);
  assert.equal(field.steps, steps);
  assert.ok(refreshes >= 9 && refreshes <= 10, `${refreshes} refreshes in 10 s`);
  assert.ok(field.stats().meanDensity < even.meanDensity);
  for (let n = 0; n < 20 * 3600; n++) field.advance(.05);
  assert.ok(field.data.every(v => v === Math.fround(STANDING_HAZE)), 'an hour later the room stands in its haze');
  assert.equal(field.advance(.05), 0);
  // More fog wakes it.
  field.burst();
  assert.equal(field.advance(.05), 1);
  assert.ok(!field.settled);
});

test('the side-on gain is for narrow beams: full across one, none along it, a quarter for a wash', () => {
  const isotropic = 1 / (4 * Math.PI), degrees = v => v * Math.PI / 180;
  const gain = (cosine, half) => scatterPhase(cosine, degrees(half)) / isotropic;
  near(gain(1, 5), 1, 1e-12); near(gain(-1, 5), 1, 1e-12);
  near(gain(0, 5), 1 + SCATTER_SIDE, 1e-12); near(gain(0, SCATTER_NARROW_DEG), 1 + SCATTER_SIDE, 1e-9);
  // Ten degrees off the axis the longer sight line makes up for the smaller share.
  near(gain(Math.cos(degrees(10)), 5) / Math.sin(degrees(10)), 1 + SCATTER_SIDE, .2);
  near(gain(0, 23), 1 + SCATTER_SIDE / 4, .01);
  assert.ok(gain(0, 45) < 1.3 && gain(0, 89) < 1.001);
  for (let half = 1; half < 89; half++) assert.ok(gain(0, half + 1) <= gain(0, half));
  // The shader is the same function: run its body as JavaScript.
  const body = scatterPhaseGLSL.replace(/^float scatterPhase\(float cosine,float coneCos\)\{/, '').replace(/\}$/, '')
    .replace(/float /g, 'let ').replace(/\bmin\(/g, 'Math.min(').replace(/\bmax\(/g, 'Math.max(').replace(/,side=/, ';let side=');
  const shader = new Function('cosine', 'coneCos', body);
  for (const half of [3, 12, 23, 40]) for (const cosine of [-1, -.4, 0, .7, 1])
    near(shader(cosine, Math.cos(degrees(half))), scatterPhase(cosine, degrees(half)), 1e-5);
});

test('a Fog press is a cloud at the nozzle, not a step in the even level', () => {
  for (const {grid} of Object.values(FOG_QUALITY)) {
    const field = new FogField({ grid, room: [12, 5, 10] });
    field.burst(FOG_PUMP);
    const emitted = FOG_PUMP.duration * FOG_PUMP.strength * FLOW_PER_STRENGTH, standing = STANDING_HAZE * 600;
    for (let n = 0; n < FOG_PUMP.duration * 20 + 1; n++) field.advance(.05);
    const pumped = field.stats(), excess = pumped.meanDensity - STANDING_HAZE;
    assert.equal(pumped.activeSources, 0);
    assert.ok(pumped.massEstimate - standing < emitted && pumped.massEstimate - standing > emitted * .97,
      `${pumped.massEstimate - standing} of ${emitted} m³`);
    // The density limit must not cut the cloud off: fog over the limit would
    // join the even level at once, and the far corner would have it already
    // (two thirds of it at a limit of 6; a quarter to a third is the transport's own).
    assert.ok(pumped.maximumDensity < MAX_DENSITY, `peak ${pumped.maximumDensity}`);
    const least = field.data.reduce((low, v) => Math.min(low, v), Infinity);
    assert.ok(least - STANDING_HAZE < .45 * excess, `${least - STANDING_HAZE} of ${excess} is everywhere already`);
  }
});

test('calm fog shows no plume: emission joins the even haze at once and still clears', () => {
  const field = new FogField({ grid: [12, 8, 12], room: [12, 5, 10] });
  field.calm = true;
  field.burst({ duration: 4, strength: 3 });
  assert.equal(field.advance(.05), 1);
  const even = field.stats(), emitted = 4 * 3 * FLOW_PER_STRENGTH;
  assert.deepEqual([even.settled, even.activeSources, even.steps, even.time], [true, 0, 0, 0]);
  assert.equal(even.maximumDensity, even.meanDensity);
  near(even.massEstimate, STANDING_HAZE * 600 + emitted, 1e-3);
  for (let n = 0; n < 20 * 180; n++) field.advance(.05);
  near(field.stats().massEstimate, STANDING_HAZE * 600 + emitted / 2, .05);
});

test('the default burst is one fog pump and the plume stands out from the lowest density of the room', () => {
  const fog = new VolumetricFog({}, {quality: 'mobile'});
  try {
    assert.equal(fog.amount, 1);
    assert.equal(fog.mixedDensity, STANDING_HAZE);
    fog.field.clear(STANDING_HAZE);
    assert.equal(fog.burst(), true);
    assert.deepEqual(fog.field.sources.map(s => [s.remaining, s.strength]), [[FOG_PUMP.duration, FOG_PUMP.strength]]);
    for (let n = 0; n < 200; n++) fog.update(.05);
    const {meanDensity, maximumDensity} = fog.field.stats();
    // The even background has risen with the room, so only the cloud counts as detail.
    assert.ok(fog.mixedDensity > STANDING_HAZE && fog.mixedDensity < meanDensity && meanDensity < maximumDensity);
    assert.equal(fog.mixedDensity, fog.field.floor);
    // Reduced motion: the same update evens the room out.
    fog.update(.05, [], true);
    assert.ok(fog.field.settled);
    assert.equal(Math.fround(fog.mixedDensity), fog.field.stats().maximumDensity);
    const lower = fog.uniforms.detailMin.value, upper = fog.uniforms.detailMax.value;
    assert.ok(lower.x > upper.x, 'an even room has no detail bounds');
  } finally {fog.dispose();}
});

test('fresh hot plume is local, rises, diffuses and cools after emission ends', () => {
  const field = new FogField({ grid: [24, 16, 24], room: [8, 4, 8], initialHaze: 0 });
  field.burst({ position: [-2, .2, -1], direction: [1, .15, 0], duration: 1, strength: 2.7 / FLOW_PER_STRENGTH });
  for (let n = 0; n < 20; n++) field.advance(.05);
  const fresh = field.stats(), early = moments(field);
  assert.ok(fresh.maximumDensity > fresh.meanDensity * 10, 'A burst is concentrated, not uniform room haze');
  assert.ok(fresh.maximumDensity > 1, 'Fresh fog begins optically dense');
  assert.equal(fresh.activeSources, 0);
  for (let n = 0; n < 140; n++) field.advance(.05);
  const dispersed = field.stats(), late = moments(field);
  assert.ok(late.y > early.y + .2, 'Warm emitted fog rises before cooling');
  assert.ok(late.support > early.support * 2, 'Fog spreads into a larger room volume');
  assert.ok(dispersed.maximumDensity < fresh.maximumDensity, 'The initial dense shape disperses');
  assert.ok(dispersed.heat < fresh.heat, 'Heat decays after the machine stops');
  assert.ok(dispersed.meanDensity > 0, 'Dispersed haze remains after the original plume');
  assert.ok(field.data.every(v => Number.isFinite(v) && v >= 0 && v <= MAX_DENSITY));
});

test('fixed timesteps retain deterministic history and bound long-frame catchup', () => {
  const options = { grid: [12, 8, 12], initialHaze: 0 };
  const a = new FogField(options), b = new FogField(options);
  a.burst(); b.burst();
  for (let n = 0; n < 20; n++) { a.advance(.1); b.advance(.025); b.advance(.025); b.advance(.025); b.advance(.025); }
  assert.deepEqual(a.data, b.data);
  const before = a.stats();
  assert.equal(a.advance(3600), 2);
  assert.equal(a.stats().steps - before.steps, 2);
  near(a.stats().time - before.time, .1);
  near(a.stats().droppedSeconds, 3599.9);
  assert.throws(() => a.advance(Infinity));
  assert.throws(() => a.advance(-1));
});

test('quality changes resample owned density and preserve evolving source history', () => {
  const source = new FogField({grid: [12, 8, 12], initialHaze: .07});
  source.burst({duration: 4});
  for (let n = 0; n < 20; n++) source.advance(.05);
  const target = new FogField({grid: [24, 16, 24], initialHaze: 0});
  target.copyFrom(source);
  assert.equal(target.time, source.time);
  assert.equal(target.steps, source.steps);
  assert.deepEqual(target.sources, source.sources);
  assert.notEqual(target.sources[0], source.sources[0]);
  near(target.stats().massEstimate, source.stats().massEstimate, .01);
  const original = source.data.slice(), sourceRemaining = source.sources[0].remaining;
  target.advance(.05);
  assert.deepEqual(source.data, original);
  assert.equal(source.sources[0].remaining, sourceRemaining);
  assert.ok(target.sources[0].remaining < sourceRemaining);
});

test('machine count and burst duration are bounded, room changes reset owned history', () => {
  const field = new FogField({ grid: [12, 8, 12], initialHaze: 0 });
  for (let n = 0; n < 10; n++) field.burst({ position: [n * .1, .2, 0], duration: 100 });
  assert.equal(field.sources.length, 4);
  assert.ok(field.sources.every(s => s.remaining === 8));
  field.advance(.1);
  const original = field.data.slice();
  assert.equal(field.setRoom([12, 5, 10]), false);
  assert.deepEqual(field.data, original);
  assert.equal(field.setRoom([20, 8, 15]), true);
  assert.ok(field.data.every(v => v === 0));
  assert.equal(field.sources.length, 0);
  assert.throws(() => field.setRoom([0, 1, 1]));
  assert.throws(() => field.burst({ direction: [0, 0, 0] }));
});

test('room intersection and extinction bound integration to opaque surfaces', () => {
  assert.deepEqual(intersectRoom([0, 2, 8], [0, 0, -1], [10, 5, 10]), [3, 13]);
  assert.deepEqual(intersectRoom([0, 2, 0], [0, 0, -1], [10, 5, 10]), [0, 5]);
  assert.equal(intersectRoom([8, 2, 0], [0, 0, -1], [10, 5, 10]), null);
  const roomInterval = intersectRoom([0, 2, 8], [0, 0, -1], [10, 5, 10]);
  const opaqueSurfaceDistance = 5;
  const integral = integrateHomogeneous(.2, Math.min(roomInterval[1], opaqueSurfaceDistance) - roomInterval[0], 2);
  near(integral.transmittance, Math.exp(-.4));
  const full = integrateHomogeneous(.2, 10, 2), half = integrateHomogeneous(.2, 5, 2);
  near(full.transmittance, half.transmittance * half.transmittance);
  near(full.inscatter, half.inscatter + half.transmittance * half.inscatter);
  assert.ok(integral.inscatter < full.inscatter);
});

test('tier field work is bounded; record local CPU timings without device claims', t => {
  const results = [];
  for (const quality of ['phone', 'mobile', 'desktop', 'high']) {
    const field = new FogField({ grid: FOG_QUALITY[quality].grid }); field.burst();
    for (let n = 0; n < 3; n++) field.advance(.05);
    const start = performance.now();
    for (let n = 0; n < 12; n++) assert.equal(field.advance(.05), 1);
    results.push({ quality, cells: field.data.length, meanStepMs: (performance.now() - start) / 12 });
  }
  t.diagnostic(JSON.stringify({ environment: 'Node CPU only; excludes GPU, shadows and compositing', results }));
});

test('an even room takes the haze path once its owner draws the beams; a plume is marched', () => {
  const fog = new VolumetricFog({}, {quality: 'desktop'});
  const lights = [{}, {}];
  const host = (mixed, local) => ({'sample-time-ms': 1000, epoch: 1, 'volume-m3': 600, 'mixed-m3': mixed * 600, 'mixed-density': mixed,
    sources: local ? [{'fixture-id': 'fog-1', position: [0, .3, 0], direction: [1, 0, 0], 'local-m3': local, 'emitted-m3': local, 'flow-m3-s': 0}] : []});
  try {
    // The constructor's opening burst is a plume.
    assert.equal(fog.even, false);
    fog.field.clear(STANDING_HAZE); fog.field.evenOut();
    assert.equal(fog.even, true);
    // Alone the fog cannot draw beams on the haze path, so it keeps marching.
    fog.update(0, lights);
    assert.deepEqual([fog.path, fog.lights.length, fog.stats().path], ['raymarch', 2, 'raymarch']);
    fog.evenPath = true;
    assert.equal(fog.choosePath(), 'haze');
    fog.update(0, lights);
    assert.deepEqual([fog.mode, fog.path, fog.lights.length, fog.stats().raySteps], ['raymarch', 'haze', 0, 8]);
    // A burst is in the air from the moment it is asked for.
    fog.burst();
    assert.equal(fog.choosePath(), 'raymarch');
    fog.update(0, lights);
    assert.equal(fog.lights.length, 2);
    // The frame keeps the path it was lit for even when its own step evens the room out.
    fog.update(.05, lights, true);
    assert.deepEqual([fog.field.settled, fog.path], [true, 'raymarch']);
    assert.equal(fog.choosePath(), 'haze');
    // A host venue is even while no fogger plume is in the air.
    fog.setAtmosphere('venue', host(.1, 0));
    assert.deepEqual([fog.even, fog.choosePath(), fog.mixedDensity], [true, 'haze', .1]);
    fog.setAtmosphere('venue', {...host(.1, 3), 'sample-time-ms': 1500});
    assert.deepEqual([fog.even, fog.choosePath()], [false, 'raymarch']);
    fog.setAtmosphere('venue', {...host(.1, 0), 'sample-time-ms': 2000});
    assert.equal(fog.choosePath(), 'haze');
    // What is left of a plume most of a minute later is too thin to see. The
    // host still reports local fog (it decays and never reaches zero).
    fog.setAtmosphere('venue', {...host(.1, 3), 'sample-time-ms': 2500}); fog.update(0, lights);
    assert.equal(fog.choosePath(), 'raymarch');
    for (let ms = 3000; ms <= 62500; ms += 500) {
      const sample = {...host(.1, 3 * Math.exp(-(ms - 2500) / 8000)), 'sample-time-ms': ms};
      sample.sources[0]['emitted-m3'] = 3;
      fog.setAtmosphere('venue', sample); fog.update(0, lights);
    }
    assert.ok(fog.stats().atmosphere.localVolumeM3 > 0);
    assert.deepEqual([fog.even, fog.choosePath(), fog.stats().atmosphere.plume], [true, 'haze', false]);
    // The low tier never marches.
    fog.setAtmosphere(null, null); fog.evenPath = false; fog.setQuality('phone');
    assert.deepEqual([fog.even, fog.choosePath()], [false, 'haze']);
  } finally {fog.dispose();}
});

test('a settled field stays settled on another grid, so a tier change keeps the even path', () => {
  const source = new FogField({grid: [12, 8, 12], initialHaze: .1});
  source.burst(); source.evenOut(); source.advance(.3);
  assert.ok(source.settled && source.floor > .1);
  const target = new FogField({grid: [24, 16, 24], initialHaze: 0});
  target.copyFrom(source);
  assert.deepEqual([target.settled, target.floor, target.idle], [true, source.floor, source.idle]);
  assert.ok(target.data.every(v => v === Math.fround(source.floor)));
  const fog = new VolumetricFog({}, {quality: 'desktop'});
  try {
    fog.evenPath = true; fog.field.clear(STANDING_HAZE); fog.field.evenOut();
    assert.equal(fog.choosePath(), 'haze');
    for (const quality of ['high', 'mobile', 'desktop']) {
      fog.setQuality(quality);
      assert.deepEqual([fog.even, fog.choosePath()], [true, 'haze'], quality);
    }
  } finally {fog.dispose();}
});


test('the march lights only a plume\'s box once its owner draws the beams outside it', () => {
  const fog = new VolumetricFog({}, {quality: 'desktop'});
  const march = () => { fog.upload(); fog.choosePath(); return fog.stats().march; };
  try {
    fog.field.clear(STANDING_HAZE); fog.field.evenOut();
    // Alone the fog marches the whole room; an even room on the haze path marches nothing.
    assert.equal(march(), 'room');
    fog.evenPath = true;
    assert.deepEqual([march(), fog.path], ['none', 'haze']);
    // A two-second plume at the default machine: a box around it, far smaller than the room.
    fog.burst();
    for (let i = 0; i < 40; i++) fog.field.advance(.05);
    const box = march(), [rx, ry, rz] = fog.field.room, source = [-rx * .34, .22, -rz * .24];
    assert.equal(fog.path, 'raymarch');
    assert.ok(source.every((v, axis) => box.min[axis] <= v && v <= box.max[axis]), JSON.stringify(box));
    const size = box.max.map((v, axis) => v - box.min[axis]);
    assert.ok(size[0] * size[1] * size[2] < .25 * rx * ry * rz, `box ${size}`);
    fog.localMarch = false;
    assert.equal(march(), 'room');
    fog.localMarch = true;
    // A tier without a march has no box to hand the beams, plume or not.
    fog.mode = 'haze';
    assert.deepEqual([march(), fog.path, fog.plumeMin.x < fog.plumeMax.x], ['none', 'haze', true]);
    fog.mode = 'raymarch';
    // A soft cloud that fades into the room: the box is the cells above the
    // plume level and one cell around them, so every cell outside it is
    // within that level of the room.
    const [nx, ny, nz] = fog.field.grid, cell = [rx / nx, ry / ny, rz / nz], centre = [10, 8, 12];
    const at = i => [i % nx, Math.floor(i / nx) % ny, Math.floor(i / (nx * ny))];
    fog.field.clear(STANDING_HAZE);
    for (let i = 0; i < fog.field.data.length; i++) fog.field.data[i] += .3 * Math.exp(-at(i).reduce((d, v, axis) => d + (v - centre[axis]) ** 2, 0) / 18);
    const cloud = march(), dense = [[nx, ny, nz], [-1, -1, -1]];
    for (let i = 0; i < fog.field.data.length; i++) {
      const position = at(i);
      if (fog.field.data[i] >= fog.mixedDensity + PLUME_DENSITY) position.forEach((v, axis) => { dense[0][axis] = Math.min(dense[0][axis], v); dense[1][axis] = Math.max(dense[1][axis], v); });
      else if (position.some((v, axis) => (v + .5) * cell[axis] - (axis === 1 ? 0 : fog.field.room[axis] / 2) < cloud.min[axis] || (v + .5) * cell[axis] - (axis === 1 ? 0 : fog.field.room[axis] / 2) > cloud.max[axis]))
        assert.ok(fog.field.data[i] < fog.mixedDensity + PLUME_DENSITY, `cell ${position} holds ${fog.field.data[i]}`);
    }
    const origin = axis => axis === 1 ? 0 : fog.field.room[axis] / 2;
    for (let axis = 0; axis < 3; axis++) {
      assert.ok(Math.abs(cloud.min[axis] - ((dense[0][axis] - 1) * cell[axis] - origin(axis))) < 1e-6, `lower ${axis}: ${cloud.min[axis]}`);
      assert.ok(Math.abs(cloud.max[axis] - ((dense[1][axis] + 2) * cell[axis] - origin(axis))) < 1e-6, `upper ${axis}: ${cloud.max[axis]}`);
    }
    assert.ok(dense[1][0] - dense[0][0] > 4 && dense[1][0] - dense[0][0] < 16, 'the cloud fades out inside the room');
    // Fog that is uneven but nowhere dense is still marched, without lights.
    const inner = 5 + nx * (5 + ny * 5);
    fog.field.clear(STANDING_HAZE); fog.field.data[inner] += .5 * PLUME_DENSITY;
    assert.deepEqual([march(), fog.path, fog.even], ['none', 'raymarch', false]);
    // One dense cell: its box is that cell and one cell on every side.
    fog.field.data[inner] += PLUME_DENSITY;
    const one = march();
    assert.ok(one.max.every((v, axis) => Math.abs(v - one.min[axis] - 3 * cell[axis]) < 1e-6), JSON.stringify(one));
  } finally {fog.dispose();}
});
