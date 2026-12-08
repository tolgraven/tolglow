// Room clips of a replayed passage (#840). Spec:
// docs/research/native-agent/interface.md, "Clips for the reward model".
//
// A clip is a function of rig, the passage's committed frames, the clip
// window, one camera and the renderer revision. Frames are sampled at beat
// subdivisions (eight a beat by default), never at wall-clock times, so a
// clip is tempo-invariant. Unlike room-look/3 a clip may use full lights
// and shadows; the fog is one uniform haze with a stopped field clock (even,
// so its beams are analytic), and every renderer clock (light-detail fades, glass)
// reads virtual clip time. A clip carries its own renderer name and is never
// compared with live look views. Nothing here evaluates an effect.
import * as THREE from 'three';
import {SceneRenderer} from './scene-renderer.js';
import {TIERS} from './render-quality.js';
import {lookCameras, lookDigest, lookSnapshot, canonicalMeshSlots, pinHaze} from './look.js';

export const CLIP_RENDERER = 'room-clip/3';
export const CLIP_DEFAULTS = Object.freeze({size: [640, 360], quality: 'desktop', camera: 'foh', framesPerBeat: 8,
  beatsPerBar: 4, secondsPerBeat: .5, haze: .07, fog: .5, workLight: 0, exposure: .85, bloom: .28});

/**
 * The sample beats of a clip and the committed frame shown at each: the
 * latest frame at or before the sample beat, as a display holds the last
 * frame it received. `frames` are `{beat, snapshot}` in beat order. Clips are
 * cut on bar lines and run two to eight bars.
 */
export function clipSchedule(frames, {fromBar, bars, beatsPerBar = 4, framesPerBeat = 8}) {
  if (!Number.isInteger(fromBar) || fromBar < 0) throw new RangeError('Clips start on a whole bar');
  if (!Number.isInteger(bars) || bars < 2 || bars > 8) throw new RangeError('Clips run two to eight whole bars');
  if (!Number.isInteger(framesPerBeat) || framesPerBeat < 1 || !Number.isInteger(beatsPerBar) || beatsPerBar < 1)
    throw new RangeError('framesPerBeat and beatsPerBar must be positive whole numbers');
  for (let i = 1; i < frames.length; i++)
    if (!(frames[i].beat >= frames[i - 1].beat)) throw new RangeError('Committed frames must be in beat order');
  const start = fromBar * beatsPerBar, count = bars * beatsPerBar * framesPerBeat, samples = [];
  let at = -1;
  for (let k = 0; k < count; k++) {
    const beat = start + k / framesPerBeat;
    while (at + 1 < frames.length && frames[at + 1].beat <= beat + 1e-9) at++;
    if (at < 0) throw new RangeError(`No committed frame at or before beat ${beat}`);
    samples.push({index: k, beat, frame: at});
  }
  // Holding the last frame past the passage's end would show a frozen take.
  if (frames.at(-1).beat < samples.at(-1).beat) throw new RangeError(`The passage ends at beat ${frames.at(-1).beat}, before the clip does`);
  return {start, end: start + bars * beatsPerBar, samples};
}

/**
 * Flashing and strobe for every committed frame shown during the clip (the
 * one on screen at its start, then every frame before its end), from the
 * frames' own L0 meters (`meters` beside each frame), because a sampled frame
 * can miss a strobe. Frames without meters record nulls.
 */
export function clipMeters(frames, {end, samples}) {
  return frames.slice(samples[0].frame).filter(f => f.beat < end).map(f => ({
    beat: f.beat, frame: f.snapshot?.['frame-number'] ?? null,
    flashing: f.meters?.flashing ?? null, strobe: f.meters?.strobe ?? null}));
}

/** Renders bar-aligned clips of committed frames from one camera into RGBA bytes. */
export class ClipRenderer {
  constructor(options = {}) {
    this.options = {...CLIP_DEFAULTS, ...options};
    const {size: [width, height], quality} = this.options;
    if (!TIERS[quality]) throw new RangeError(`Unknown clip quality ${quality}`);
    if (![width, height].every(n => Number.isInteger(n) && n > 0) || width * height > TIERS[quality].maxPixels)
      throw new RangeError(`Clip size must be whole pixels, at most ${TIERS[quality].maxPixels} in all at ${quality}`);
    this.width = width; this.height = height; this.time = 0;
    this.canvas = options.canvas || new OffscreenCanvas(width, height);
    this.engine = new SceneRenderer(this.canvas, null, {worker: true, autoStart: false, reducedMotion: true,
      coarsePointer: false, displayHz: 60, viewport: {width, height, pixelRatio: 1}, now: () => this.time});
    const engine = this.engine;
    try {
      if (engine.error) throw new Error(engine.error);
      engine.batch(() => engine.setQuality(quality));
      engine.renderScale = 1 / TIERS[quality].dpr; engine.resize();
      engine.setLightingMode('hold'); engine.setWorkLight(this.options.workLight); engine.setFog(this.options.fog);
      engine.setFilm({bloom: this.options.bloom, exposure: this.options.exposure, grain: 0});
    } catch (error) {engine.dispose(); throw error;}
    this.pixels = new Uint8Array(width * height * 4);
  }
  check() {
    const engine = this.engine;
    if (engine.error) throw new Error(engine.error);
    if (engine.lost || !engine.renderer || engine.disposed) throw new Error('Clip renderer has no graphics context');
  }
  get revision() {return `${CLIP_RENDERER} three r${THREE.REVISION}`;}
  camera(rig) {
    const {camera} = this.options;
    if (camera && typeof camera === 'object') {
      if (!['position', 'target'].every(k => Array.isArray(camera[k]) && camera[k].length === 3))
        throw new RangeError('A clip camera needs a position and a target');
      return camera;
    }
    const found = lookCameras(rig?.room ?? this.engine.room, rig?.fixtures).find(c => c.name === camera);
    if (!found) throw new RangeError(`Unknown clip camera ${camera}`);
    return found;
  }
  // Every clip starts from the state a fresh renderer has: canonical mesh
  // slots, no light ranking, fades or remembered view, no glass surfaces, and
  // shadow maps redrawn (a map is redrawn only when its light moves).
  resetHistory(rig) {
    const engine = this.engine;
    canonicalMeshSlots(engine, rig);
    engine.resetLightDetail();
    engine.lodView = null;
    engine.glass?.dispose();
    for (const light of engine.spots || []) if (light.castShadow) light.shadow.needsUpdate = true;
  }
  /**
   * Render one clip. `frames` are the passage's committed frames as
   * `{beat, snapshot, meters?}` in beat order; `window` is `{fromBar, bars}`.
   * `onFrame(index, rgba)` receives each frame (top row first) as it is read
   * back; the bytes are reused, so copy what you keep. Returns the manifest.
   */
  async render(frames, window, onFrame) {
    const {framesPerBeat, beatsPerBar, secondsPerBeat} = this.options;
    const schedule = clipSchedule(frames, {...window, beatsPerBar, framesPerBeat});
    const engine = this.engine, gl = () => engine.renderer.getContext(), row = this.width * 4;
    const image = new Uint8Array(this.pixels.length), digests = [];
    const started = performance.now();
    let shown = -1, camera = null;
    for (const sample of schedule.samples) {
      this.check();
      this.time = (sample.beat - schedule.start) * secondsPerBeat * 1000;
      const {snapshot} = frames[sample.frame];
      if (sample.index === 0) {
        // Place the camera first: light ranking reads the view, and its hold
        // keeps the first choice.
        camera = this.camera(snapshot.rig);
        engine.camera.up.fromArray(camera.up || [0, 1, 0]);
        engine.camera.position.fromArray(camera.position);
        engine.controls.target.fromArray(camera.target);
        engine.camera.lookAt(engine.controls.target);
        engine.camera.updateMatrixWorld();
        this.resetHistory(snapshot.rig);
        engine.update(lookSnapshot(snapshot), true, this.time);
      } else if (sample.frame !== shown) {
        engine.update(lookSnapshot(snapshot), false, this.time);
      }
      shown = sample.frame;
      this.check();
      pinHaze(engine, this.options.haze);
      engine.footprints.force = true;
      engine.draw(sample.index ? secondsPerBeat / framesPerBeat : 0);
      this.check();
      engine.renderer.setRenderTarget(null);
      gl().readPixels(0, 0, this.width, this.height, gl().RGBA, gl().UNSIGNED_BYTE, this.pixels);
      for (let y = 0; y < this.height; y++) image.set(this.pixels.subarray((this.height - 1 - y) * row, (this.height - y) * row), y * row);
      digests.push(await lookDigest(image));
      await onFrame?.(sample.index, image);
    }
    engine.camera.up.set(0, 1, 0);
    const {haze, fog, workLight, exposure, bloom, quality} = this.options;
    return {renderer: CLIP_RENDERER, revision: this.revision, size: [this.width, this.height], quality, haze, fog,
      workLight, exposure, bloom, camera, framesPerBeat, beatsPerBar, secondsPerBeat,
      window: {fromBar: window.fromBar, bars: window.bars, startBeat: schedule.start, endBeat: schedule.end},
      frames: schedule.samples.map((s, i) => ({index: s.index, beat: s.beat,
        committedFrame: frames[s.frame].snapshot?.['frame-number'] ?? null, digest: digests[i]})),
      meters: clipMeters(frames, schedule), renderMs: performance.now() - started,
      lightLod: engine.getTelemetry?.().lightLod ?? null};
  }
  dispose() {this.engine.dispose();}
}
