// Browser entry for dev/preview/room-look.mjs (#851). Engineering timing only:
// the look renderer (host B, a page the application owns) beside a Room
// SceneRenderer on the synthetic dense rig, with no host, show, device or output.
import {SceneRenderer} from '../../js/preview/scene-renderer.js';
import {LookRenderer, summarizeSamples, contactSheet, lookDigest} from '../../js/preview/look.js';
import {denseRig, denseOutput} from './dense-scene.mjs';

const median = values => {const s = [...values].sort((a, b) => a - b); return s.length ? s[s.length >> 1] : null;};
const p95 = values => {const s = [...values].sort((a, b) => a - b); return s.length ? s[Math.min(s.length - 1, Math.ceil(s.length * .95) - 1)] : null;};
let frameNumber = 0;
const frame = (rig, time) => ({'show-id': 'look-bench', epoch: 1, revision: 1, 'frame-number': ++frameNumber,
  'time-ms': Math.round(time * 1000), rig, output: {values: denseOutput(rig, time, true)}});

async function png({width, height, rgba}) {
  const canvas = new OffscreenCanvas(width, height);
  canvas.getContext('2d').putImageData(new ImageData(new Uint8ClampedArray(rgba), width, height), 0, 0);
  const bytes = new Uint8Array(await (await canvas.convertToBlob({type: 'image/png'})).arrayBuffer());
  let text = ''; for (const b of bytes) text += String.fromCharCode(b);
  return btoa(text);
}

/** Per-sample render/readback cost of the look cameras, plus determinism. */
window.lookSamples = async ({width, height, fixtures, samples, warmup}) => {
  const rig = denseRig(fixtures), look = new LookRenderer({size: [width, height]});
  try {
    for (let i = 0; i < warmup; i++) look.render(frame(rig, i * .1));
    const rows = [];
    for (let i = 0; i < samples; i++) rows.push(look.render(frame(rig, 1 + i * .125)).timing);
    // Four samples across a beat at 120 BPM.
    const beat = [0, 1, 2, 3].map(i => look.render(frame(rig, 10 + i * .125)));
    const summary = summarizeSamples(beat), sheet = contactSheet(summary);
    const fixed = frame(rig, 3), first = look.render(fixed), second = look.render(fixed);
    const digests = async result => Promise.all(result.cameras.map(name => lookDigest(result.views[name])));
    const [a, b] = [await digests(first), await digests(second)];
    const pick = key => rows.map(row => row[key]);
    return {width, height, fixtures, samples, revision: look.revision,
      renderMs: {median: median(pick('renderMs')), p95: p95(pick('renderMs'))},
      readbackMs: {median: median(pick('readbackMs')), p95: p95(pick('readbackMs'))},
      totalMs: {median: median(pick('totalMs')), p95: p95(pick('totalMs'))},
      deterministic: a.every((digest, i) => digest === b[i]), digests: a,
      deviceRenderer: look.engine.deviceRenderer, sheet: await png(sheet)};
  } finally { look.dispose(); }
};

/**
 * Room frame cost alone and with a look sample after every `every`-th Room
 * frame. Each Room frame ends in a one-pixel readback: Chrome's gl.finish()
 * returned early here and let the next context's readback absorb the Room's work.
 */
window.roomBeside = async ({width, height, fixtures, frames, every, lookWidth, lookHeight}) => {
  const rig = denseRig(fixtures);
  const room = new SceneRenderer(new OffscreenCanvas(width, height), null, {worker: true, autoStart: false,
    reducedMotion: false, coarsePointer: false, displayHz: 60, viewport: {width, height, pixelRatio: 1}});
  if (room.error) throw new Error(room.error);
  room.setQuality('desktop'); room.setWorkLight(.22); room.setFog(.7);
  const look = new LookRenderer({size: [lookWidth, lookHeight]}), gl = room.renderer.getContext(), fence = new Uint8Array(4);
  const run = withLook => {
    const times = [], lookTimes = [], began = performance.now();
    for (let i = 0; i < frames; i++) {
      const snapshot = frame(rig, i / 60), start = performance.now();
      room.update(snapshot); room.draw(1 / 60);
      room.renderer.setRenderTarget(null); gl.readPixels(0, 0, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, fence);
      times.push(performance.now() - start);
      if (withLook && i % every === 0) lookTimes.push(look.render(snapshot).timing.totalMs);
    }
    // Wall time of the whole arm, including the look samples' own cost.
    return {wallMs: performance.now() - began, room: {median: median(times), p95: p95(times), mean: times.reduce((a, b) => a + b, 0) / times.length}, look: lookTimes.length ? {median: median(lookTimes), p95: p95(lookTimes)} : null};
  };
  try {
    run(true);
    // Alternate arms so drift lands on both.
    const off = [], on = [];
    for (let round = 0; round < 2; round++) {off.push(run(false)); on.push(run(true));}
    return {width, height, fixtures, frames, every, look: [lookWidth, lookHeight], off, on, deviceRenderer: room.deviceRenderer};
  } finally { look.dispose(); room.dispose(); }
};
window.lookReady = true;
