// Fixed-camera look views of committed frames (#851). Spec:
// docs/research/native-agent/interface.md, "Rendered views: the pipeline".
//
// A view is a function of rig, committed frame, camera set and renderer
// revision. Everything history- or clock-dependent in the Room is pinned:
// the fog field is one uniform haze whose clock never advances, every light
// is a faked beam (low tier, full-light budget 0, so no LOD cross-fades),
// lighting is held (no interpolation), grain is off and exposure is fixed.
// Nothing here evaluates an effect: it only draws frames it is given.
import * as THREE from 'three';
import {SceneRenderer} from './scene-renderer.js';
import {TIERS} from './render-quality.js';
import {roomDimensions} from './math.js';
import {diffusedPixel} from './pixel-frame.js';

export const LOOK_RENDERER = 'room-look/3';
export const LOOK_CAMERAS = Object.freeze(['foh', 'top', 'side']);
export const LOOK_DEFAULTS = Object.freeze({size: [96, 54], haze: .07, fog: .5, workLight: 0, exposure: .85, bloom: .28});

// Fixture bounds clipped to the room, falling back to the room itself.
function rigBounds(room, fixtures = []) {
  const [w, h, d] = room, min = [Infinity, Infinity, Infinity], max = [-Infinity, -Infinity, -Infinity];
  for (const fixture of fixtures) {
    const p = fixture?.position;
    if (!Array.isArray(p) || !p.every(Number.isFinite)) continue;
    p.forEach((v, i) => {min[i] = Math.min(min[i], v); max[i] = Math.max(max[i], v);});
  }
  const limits = [[-w / 2, w / 2], [0, h], [-d / 2, d / 2]];
  if (!Number.isFinite(min[0])) return {min: limits.map(l => l[0]), max: limits.map(l => l[1])};
  const clip = (v, i) => Math.max(limits[i][0], Math.min(limits[i][1], v));
  return {min: min.map(clip), max: max.map(clip)};
}

/**
 * Three fixed cameras from the room and rig bounds: front of house at
 * audience eye height, top down, and a three-quarter side view. Pure, so the
 * camera set is part of the view's identity.
 */
export function lookCameras(roomSpec, fixtures = []) {
  const room = Array.isArray(roomSpec) ? roomSpec : roomDimensions(roomSpec);
  const [w, h, d] = room, {min, max} = rigBounds(room, fixtures);
  // Aim a little above halfway between the floor and the rig, so the rig and its
  // floor footprints are both in frame.
  const cx = (min[0] + max[0]) / 2, cz = (min[2] + max[2]) / 2;
  const cy = Math.min(h * .5, Math.max(.8, (min[1] + max[1]) * .3));
  const target = [cx, cy, cz];
  return [
    {name: 'foh', position: [cx, Math.min(1.7, h * .9), d * .48], target, up: [0, 1, 0]},
    {name: 'top', position: [cx, h * .98, cz + 1e-3], target: [cx, 0, cz], up: [0, 0, -1]},
    // Below the rig's height and in the corner, so no head sits in front of the lens.
    {name: 'side', position: [w * .46, h * .42, d * .46], target, up: [0, 1, 0]},
  ];
}

// Committed output without the show's atmosphere stream (its field has its
// own clock) or editor state (selection outlines are an operator overlay).
// Shared with clip.js.
export function lookSnapshot(snapshot) {
  const output = snapshot.output ? {...snapshot.output} : {};
  delete output.atmosphere;
  const copy = {...snapshot, output};
  delete copy.editor;
  return copy;
}

/**
 * Mesh slots in the rig-order assignment a rebuild makes. The Room keeps
 * slots for the fixtures it showed last; starting from this makes which
 * unlit heads have bodies depend on the frame only. Shared with clip.js.
 */
export function canonicalMeshSlots(engine, rig) {
  const fixtures = rig?.fixtures;
  if (!fixtures || !engine.fixtures?.length) return;
  const canonical = fixtures.filter(f => !diffusedPixel(f)).slice(0, engine.fixtures.length);
  // No current fixture: the engine then reapplies identity, aperture and
  // pose to every slot it assigns.
  engine.fixtures.forEach((entry, i) => {entry.id = String(canonical[i]?.id); entry.fixture = null;});
}

/** One uniform haze with a stopped field clock: no bursts, no simulation. Shared with clip.js. */
export function pinHaze(engine, haze) {
  const fog = engine.fog, field = fog.field;
  if (field.sources.length || field.time || field.steps || field.data[0] !== Math.fround(haze) ||
      field.data[field.data.length - 1] !== Math.fround(haze)) {
    field.clear(haze); fog.upload();
  }
  // Settled, so the pinned haze takes the same fog path whatever came before
  // (a cleared field counts as a plume until its first step evens it out).
  if (!field.settled) field.evenOut();
}

/** Renders the look cameras for one committed frame into RGBA bytes. */
export class LookRenderer {
  constructor(options = {}) {
    this.options = {...LOOK_DEFAULTS, ...options};
    const [width, height] = this.options.size;
    // Above the Low tier's pixel cap the scene raster would be scaled down.
    if (![width, height].every(n => Number.isInteger(n) && n > 0) || width * height > TIERS.low.maxPixels)
      throw new RangeError(`Look size must be whole pixels, at most ${TIERS.low.maxPixels} in all`);
    this.width = width; this.height = height;
    this.canvas = options.canvas || new OffscreenCanvas(width, height);
    // The tier scales its raster by `dpr`; renderScale undoes that, so the
    // scene raster is exactly the view size.
    this.engine = new SceneRenderer(this.canvas, null, {worker: true, autoStart: false, reducedMotion: true,
      coarsePointer: false, displayHz: 60, viewport: {width, height, pixelRatio: 1}});
    const engine = this.engine;
    try {
      if (engine.error) throw new Error(engine.error);
      engine.batch(() => {engine.setQuality('low'); engine.setLightBudget(0);});
      engine.renderScale = 1 / TIERS.low.dpr; engine.resize();
      engine.setLightingMode('hold'); engine.setWorkLight(this.options.workLight); engine.setFog(this.options.fog);
      engine.setFilm({bloom: this.options.bloom, exposure: this.options.exposure, grain: 0});
    } catch (error) {engine.dispose(); throw error;}
    this.pixels = new Uint8Array(width * height * 4);
    this.renders = 0;
  }
  check() {
    const engine = this.engine;
    if (engine.error) throw new Error(engine.error);
    if (engine.lost || !engine.renderer || engine.disposed) throw new Error('Look renderer has no graphics context');
  }
  // The Room keeps mesh slots for the fixtures it showed last. Start every
  // look from the rig-order assignment a rebuild makes, so which unlit heads
  // have bodies depends on this frame only.
  resetMeshSlots(rig) {canonicalMeshSlots(this.engine, rig);}
  get revision() {return `${LOOK_RENDERER} three r${THREE.REVISION}`;}
  pinFog() {pinHaze(this.engine, this.options.haze);}
  /**
   * Draw every camera for one committed frame. Returns copies of the RGBA
   * rows (top row first) and wall-clock times. `renderMs` is command
   * submission; `readbackMs` waits for the GPU to finish the drawing.
   */
  render(snapshot, cameras = null) {
    const engine = this.engine, gl = engine.renderer.getContext();
    const started = performance.now();
    this.check();
    this.resetMeshSlots(snapshot.rig);
    engine.update(lookSnapshot(snapshot), false, 0);
    this.check();
    this.pinFog();
    const set = cameras || lookCameras(engine.room, snapshot.rig?.fixtures);
    const views = {}, timing = {renderMs: 0, readbackMs: 0};
    const row = this.width * 4;
    for (const camera of set) {
      const t0 = performance.now();
      engine.camera.up.fromArray(camera.up || [0, 1, 0]);
      engine.camera.position.fromArray(camera.position);
      engine.controls.target.fromArray(camera.target);
      engine.footprints.force = true;
      engine.draw(0);
      this.check();
      const t1 = performance.now();
      // The editor overlay restores the composer's target after drawing to the canvas.
      engine.renderer.setRenderTarget(null);
      gl.readPixels(0, 0, this.width, this.height, gl.RGBA, gl.UNSIGNED_BYTE, this.pixels);
      const image = new Uint8Array(this.pixels.length);
      // GL rows start at the bottom.
      for (let y = 0; y < this.height; y++) image.set(this.pixels.subarray((this.height - 1 - y) * row, (this.height - y) * row), y * row);
      views[camera.name] = image;
      const t2 = performance.now();
      timing.renderMs += t1 - t0; timing.readbackMs += t2 - t1;
    }
    engine.camera.up.set(0, 1, 0);
    this.renders++;
    timing.totalMs = performance.now() - started;
    return {renderer: LOOK_RENDERER, frame: snapshot['frame-number'] ?? null, size: [this.width, this.height],
      cameras: set.map(camera => camera.name), views, timing};
  }
  dispose() {this.engine.dispose();}
}

/**
 * Mean image and mean absolute successive difference per camera, over the
 * samples of one beat (each a `render` result, oldest first).
 */
export function summarizeSamples(samples) {
  if (!samples.length) throw new RangeError('No look samples');
  const [first] = samples, n = samples.length, result = {};
  for (const name of first.cameras) {
    const length = first.views[name].length, sum = new Uint32Array(length), change = new Uint32Array(length);
    samples.forEach((sample, s) => {
      const image = sample.views[name], previous = s ? samples[s - 1].views[name] : null;
      if (image?.length !== length) throw new RangeError('Look samples differ in size');
      for (let i = 0; i < length; i++) {
        sum[i] += image[i];
        if (previous) change[i] += Math.abs(image[i] - previous[i]);
      }
    });
    const mean = new Uint8Array(length), difference = new Uint8Array(length);
    for (let i = 0; i < length; i++) {
      const alpha = (i & 3) === 3;
      mean[i] = alpha ? 255 : Math.round(sum[i] / n);
      difference[i] = alpha ? 255 : n > 1 ? Math.round(change[i] / (n - 1)) : 0;
    }
    result[name] = {mean, difference};
  }
  return {renderer: first.renderer, size: first.size, cameras: first.cameras,
    frames: samples.map(sample => sample.frame), views: result};
}

/** One RGBA contact sheet: a row per camera, mean image left, difference right. */
export function contactSheet(summary) {
  const [w, h] = summary.size, width = w * 2, height = h * summary.cameras.length;
  const rgba = new Uint8Array(width * height * 4);
  summary.cameras.forEach((name, r) => {
    const {mean, difference} = summary.views[name];
    for (let y = 0; y < h; y++) {
      const to = ((r * h + y) * width) * 4;
      rgba.set(mean.subarray(y * w * 4, (y + 1) * w * 4), to);
      rgba.set(difference.subarray(y * w * 4, (y + 1) * w * 4), to + w * 4);
    }
  });
  return {width, height, rgba};
}

/** Content address for stored thumbnails: `sha256:<hex>`. */
export async function lookDigest(bytes) {
  const hash = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes));
  return 'sha256:' + Array.from(hash, b => b.toString(16).padStart(2, '0')).join('');
}
