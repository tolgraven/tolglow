// Browser entry for dev/preview/room-gpu-profile.mjs. Engineering attribution
// only: it draws the source SceneRenderer on a synthetic rig with no host, show,
// device or output, and times each pass with gl.finish() fences.
import * as THREE from 'three';
import {SceneRenderer} from '../../js/preview/scene-renderer.js';
import {TIERS} from '../../js/preview/render-quality.js';
import {FOG_QUALITY} from '../../js/preview/fog-field.js';
import {ROOM, denseRig, denseOutput} from './dense-scene.mjs';

// Production tier settings by default. `forceRaster` (driver --force-raster)
// lifts every tier's pixel and mesh caps so passes compare at the requested
// raster and fixture count; results then are not production behaviour.
const productionTiers = structuredClone(TIERS);
function forceRaster(force) {
  for (const [name, tier] of Object.entries(TIERS)) Object.assign(tier, force
    ? {maxPixels: 3840 * 2160, dpr: Math.max(1, productionTiers[name].dpr), fixtures: 128} : productionTiers[name]);
}

function median(values) {
  const sorted = values.filter(Number.isFinite).sort((a, b) => a - b);
  if (!sorted.length) return null;
  const mid = sorted.length >> 1;
  return sorted.length % 2 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
}

const formatName = target => {
  const t = target.texture || target.textures?.[0];
  const type = {[THREE.HalfFloatType]: 'RGBA16F', [THREE.FloatType]: 'RGBA32F', [THREE.UnsignedByteType]: 'RGBA8'}[t?.type] || t?.type;
  return `${target.width}x${target.height} ${type}${target.samples ? ` MSAA${target.samples}` : ''}${target.depthTexture ? ' +depthTex' : target.depthBuffer ? ' +depth' : ''}`;
};

let engine, canvas, presenter, rig, frameNumber = 1, sceneSamplesDefault = 0;
// The developed cloud per fog grid (a tier change rebuilds the field at another
// size), so a configuration that evens the room does not leak into the next.
const clouds = new Map();
function restoreCloud() {
  const field = engine.fog.field, cloud = clouds.get(field.data.length);
  if (!cloud) return;
  field.data.set(cloud.data); field.temperature.set(cloud.temperature);
  if (cloud.floor != null) { field.floor = cloud.floor; field.settled = false; }
}
function keepCloud() {
  const field = engine.fog.field;
  if (!clouds.has(field.data.length))
    clouds.set(field.data.length, {data: Float32Array.from(field.data), temperature: Float32Array.from(field.temperature), floor: field.floor});
}

function snapshot(time, moving) {
  return {'show-id': 'gpu-profile', epoch: 1, revision: 1, 'frame-number': ++frameNumber, rig,
    output: {values: denseOutput(rig, time, moving)}};
}

window.setupRoom = async ({width, height, fixtures, force = false, room = null}) => {
  forceRaster(force);
  // The production worker path: an OffscreenCanvas renderer whose frames are
  // transferred as ImageBitmaps to a bitmaprenderer canvas.
  canvas = new OffscreenCanvas(width, height);
  engine = new SceneRenderer(canvas, null, {worker: true, autoStart: false, reducedMotion: false,
    coarsePointer: false, displayHz: 60, viewport: {width, height, pixelRatio: 1}});
  if (engine.error) throw Error(engine.error);
  engine.setQuality('desktop');
  engine.setWorkLight(.22);
  engine.setFog(.7);
  rig = denseRig(fixtures, room ? {width: room[0], height: room[1], depth: room[2]} : ROOM);
  engine.update(snapshot(0, false));
  engine.resize();
  engine.setCamera('audience');
  // Let the default manual fog burst develop into a dense plume, then hold it.
  for (let i = 0; i < 80; i++) { engine.clock += .05; engine.fog.update(.05, []); }
  clouds.clear(); keepCloud();
  engine.draw(0);
  sceneSamplesDefault = engine.sceneTarget.samples;
  const gl = engine.renderer.getContext();
  await gpuIdle(gl);
  return {renderer: engine.deviceRenderer, pixels: [engine.width, engine.height],
    display: [engine.displayWidth, engine.displayHeight], samples: engine.sceneTarget.samples,
    timerQuery: Boolean(gl.getExtension('EXT_disjoint_timer_query_webgl2')), userAgent: navigator.userAgent};
};

async function gpuIdle(gl) {
  const fence = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0); gl.flush();
  while (gl.clientWaitSync(fence, 0, 0) === gl.TIMEOUT_EXPIRED) await new Promise(resolve => setTimeout(resolve, 0));
  gl.deleteSync(fence);
}

function prepare(config, frame) {
  if (config.moving || frame === 0) engine.update(snapshot(frame / 60, config.moving));
}

function applyConfig(config) {
  // A tier change resamples the current field: make that the cloud first.
  restoreCloud();
  // Quality and the light budget can rebuild the scene; apply them before the
  // toggles below so those act on the rebuilt lights.
  engine.setQuality(config.tier || 'desktop');
  keepCloud();
  if (engine.setLightBudget) engine.setLightBudget(config.fullLights ?? null);
  if (engine.edges) engine.edges.enabled = config.fxaa !== false;
  const samples = config.samples ?? sceneSamplesDefault;
  if (engine.sceneTarget.samples !== samples) { engine.sceneTarget.dispose(); engine.sceneTarget.samples = samples; }
  const fogScale = config.fogScale ?? FOG_QUALITY[engine.fog.quality]?.scale;
  const fogPixels = config.fogPixels ?? FOG_QUALITY[engine.fog.quality]?.pixels;
  if ((fogScale && engine.fog.budget.scale !== fogScale) || engine.fog.budget.pixels !== fogPixels) {
    engine.fog.budget = {...engine.fog.budget, scale: fogScale, pixels: fogPixels}; engine.fog.setSize(engine.width, engine.height);
  }
  if (config.raySteps) engine.fog.uniforms.raySteps.value = config.raySteps;
  else if (engine.fog.uniforms.raySteps) engine.fog.uniforms.raySteps.value = engine.fog.budget.steps;
  engine.setFog(config.fog ?? .7);
  // The developed cloud, or the room at rest: even at the level it stands at
  // with no source (nothing at all before the standing haze existed).
  if (config.even) {
    engine.fog.field.clear(engine.fog.field.standing ?? 0);
    // Settled, as a room at rest is: that is what lets it skip the march.
    engine.fog.field.evenOut?.();
  }
  if (config.puff) {
    const field = engine.fog.field;
    field.clear(field.standing ?? 0); field.burst({duration: .5});
    for (let i = 0; i < 60; i++) field.advance(.05);
  }
  engine.fog.upload();
  engine.setFilm({bloom: config.bloom === false ? 0 : .28});
  const shadows = config.shadows ?? engine.options.shadows;
  // Visible spotlights participate in forward shading; hidden ones do not.
  engine.spots.forEach((light, i) => {
    light.visible = config.spots == null || i < config.spots;
    const cast = i < shadows;
    if (light.castShadow !== cast) { light.castShadow = cast; light.shadow.needsUpdate = true; }
  });
  if (engine.beams) engine.beams.mesh.visible = config.fakedBeams !== false;
  if (engine.fog.hazeMaterial) {
    const mode = config.fogMode ?? FOG_QUALITY[engine.fog.quality].mode;
    // An explicit mode pins the path too: `raymarch` also marches an even room.
    const evenPath = config.fogMode == null;
    if (engine.fog.mode !== mode || ('evenPath' in engine.fog && engine.fog.evenPath !== evenPath)) {
      engine.fog.mode = mode;
      if ('evenPath' in engine.fog) engine.fog.evenPath = evenPath;
      engine.applyLighting(engine.displayedValues);
    }
  }
  if (engine.footprints) engine.footprints.disabled = config.footprints === false;
  if (!engine.setLightBudget) {
    // Before the LOD change the fog takes at most 16 entries in fixture order.
    engine.fogLightLimit = config.fullLights ?? 16;
    if (!engine.fogLimited) {
      const update = engine.fog.update;
      engine.fog.update = function (dt, lights) { return update.call(this, dt, lights.slice(0, engine.fogLightLimit)); };
      engine.fogLimited = true;
    }
  }
}

// Attribution is by difference: each configuration toggles one pass and the
// driver subtracts its wall-clock frame cost from the full scene's. Two
// observations rule out per-pass fences on this platform. ANGLE Metal's
// EXT_disjoint_timer_query_webgl2 results do not match wall time (a 960x540
// frame that completes in 6 ms reported 78 ms of passes), and a clear+readPixels
// fence on a private framebuffer did not wait for earlier passes (fog cost
// surfaced under the final canvas pass). performance.now() is also coarsened
// to 0.1 ms in this non-isolated page, so frames are timed in batches.
window.profileRoom = async config => {
  applyConfig(config);
  const frames = config.frames ?? 40, warm = config.warm ?? 12, repeats = config.repeats ?? 5;
  const gl = engine.renderer.getContext(), renderer = engine.renderer;
  presenter ||= Object.assign(document.createElement('canvas'), {width: 8, height: 8}).getContext('bitmaprenderer');
  const present = () => presenter.transferFromImageBitmap(canvas.transferToImageBitmap());
  // Warm: compile programs and allocate targets for this configuration.
  let frame = 0;
  for (let f = 0; f < warm; f++) { prepare(config, frame++); engine.draw(0); present(); }
  await gpuIdle(gl);
  // Back-to-back frames, each presented as the worker does, then one GPU
  // completion fence. This includes CPU submission: a wall-clock frame cost.
  const batches = [], cpu = [];
  for (let r = 0; r < repeats; r++) {
    const start = performance.now();
    for (let f = 0; f < frames; f++) { prepare(config, frame++); engine.draw(0); present(); cpu.push(engine.lastCPU); }
    await gpuIdle(gl);
    batches.push((performance.now() - start) / frames);
  }
  renderer.info.autoReset = false; renderer.info.reset();
  prepare(config, frame++); engine.draw(0); present();
  const drawCalls = renderer.info.render.calls, triangles = renderer.info.render.triangles;
  renderer.info.autoReset = true;
  await gpuIdle(gl);
  const t = engine.getTelemetry();
  return {config, room: engine.room, atlasRedraws: engine.footprints?.redraws ?? 0, atlasTileDraws: engine.footprints?.tileDraws ?? 0, meshes: engine.fixtures.length, fakedBeams: engine.beams?.count ?? 0, frameMs: median(batches), batches, cpuDrawMs: median(cpu), drawCalls, triangles, quality: t.quality,
    scene: t.pixels, display: t.displayPixels, samples: engine.sceneTarget.samples,
    fog: {target: t.fog.targetSize, steps: engine.fog.uniforms.raySteps?.value, mode: t.fog.path || t.fog.mode || 'raymarch',
      lights: t.fog.lightCount, shadows: t.fog.shadowCount, meanDensity: t.fog.meanDensity,
      // What the march lights: 'room', 'none', or the plume box it is held to.
      march: t.fog.march ?? null},
    lights: {spotsVisible: engine.spots.filter(l => l.visible).length,
      shadowMaps: t.shadowCount, active: t.activeLights, lod: t.lightLod || null},
    programs: renderer.info.programs.length, textures: renderer.info.memory.textures, geometries: renderer.info.memory.geometries};
};

window.inventory = () => {
  const targets = [['sceneTarget', engine.sceneTarget], ['compositeTarget', engine.compositeTarget],
    ['composer.read', engine.composer.readBuffer], ['composer.write', engine.composer.writeBuffer],
    ['bloom.bright', engine.bloom.renderTargetBright],
    ...engine.bloom.renderTargetsHorizontal.map((t, i) => ['bloom.h' + i, t]),
    ...engine.bloom.renderTargetsVertical.map((t, i) => ['bloom.v' + i, t]),
    ['fog.volume', engine.fog.target],
    ...engine.spots.filter(l => l.castShadow && l.shadow.map).map((l, i) => ['shadow' + i, l.shadow.map]),
    ...(engine.reflections?.lights || []).filter(l => l.castShadow && l.shadow.map).map((l, i) => ['reflectionShadow' + i, l.shadow.map])];
  let meshes = 0, casters = 0;
  engine.scene.traverse(o => { if (o.isMesh) { meshes++; if (o.castShadow) casters++; } });
  return {targets: targets.map(([name, target]) => ({name, format: formatName(target)})),
    programs: engine.renderer.info.programs.map(p => p.name + ':' + p.usedTimes),
    spots: engine.spots.length, shadowCasting: engine.spots.filter(l => l.castShadow).length, meshes, casters,
    canvas: [canvas.width, canvas.height]};
};

window.screenshot = async () => {
  engine.draw(0);
  const blob = await canvas.convertToBlob({type: 'image/png'});
  return await new Promise(resolve => { const reader = new FileReader(); reader.onload = () => resolve(reader.result); reader.readAsDataURL(blob); });
};

window.disposeRoom = () => { engine?.dispose(); engine = null; };

async function pixels() {
  const bitmap = canvas.transferToImageBitmap();
  const context = new OffscreenCanvas(bitmap.width, bitmap.height).getContext('2d');
  context.drawImage(bitmap, 0, 0); bitmap.close();
  return context.getImageData(0, 0, canvas.width, canvas.height).data;
}

function holdField(density) {
  // clear() makes this the field's even level too, which the shader subtracts to find plume detail.
  engine.fog.field.clear(density); engine.fog.upload();
}

// Faked against full beams on the same rig, camera and uniform density: mean
// luma of each, the largest per-pixel difference and the share of pixels that
// differ by more than 16/255. Fog at 1, work light off.
window.matchProbe = async ({densities = [.03, .1, .35]} = {}) => {
  engine.setQuality('desktop'); engine.setFog(1); engine.setWorkLight(0); engine.setFilm({bloom: .28});
  const rows = [], images = {};
  for (const density of densities) {
    const capture = async budget => {
      engine.setLightBudget(budget); holdField(density);
      for (let i = 0; i < 3; i++) engine.draw(0);
      engine.draw(0); const data = await pixels();
      engine.draw(0); const blob = await canvas.convertToBlob({type: 'image/png'});
      images[`${density}-n${budget}`] = await new Promise(resolve => { const reader = new FileReader(); reader.onload = () => resolve(reader.result); reader.readAsDataURL(blob); });
      return data;
    };
    const full = await capture(16), faked = await capture(0);
    let lumaFull = 0, lumaFaked = 0, max = 0, over = 0;
    const luma = (d, i) => .2126 * d[i] + .7152 * d[i + 1] + .0722 * d[i + 2];
    for (let i = 0; i < full.length; i += 4) {
      const a = luma(full, i), b = luma(faked, i);
      lumaFull += a; lumaFaked += b; const diff = Math.abs(a - b);
      max = Math.max(max, diff); if (diff > 16) over++;
    }
    const n = full.length / 4;
    rows.push({density, lumaFull: lumaFull / n, lumaFaked: lumaFaked / n, maxDiff: max, over16: over / n});
  }
  engine.setLightBudget(null); engine.setWorkLight(.22); engine.setFog(.7);
  return {rows, images};
};

// Frames across a tier handover: a faked light becomes the brightest, waits
// out the residents' hold, then cross-fades with the light it replaces.
window.crossfadeFrames = async ({budget = 4, density = .1, frames = 10, interval = 50} = {}) => {
  engine.setQuality('desktop'); engine.setFog(1); engine.setLightBudget(budget); holdField(density);
  engine.update(snapshot(0, false)); engine.draw(0);
  const target = engine.fixtures.find(entry => entry.beam && !entry.light)?.id;
  await new Promise(resolve => setTimeout(resolve, 700));
  const values = denseOutput(rig, 0, false);
  for (const [id, row] of Object.entries(values)) row['emitted-color'] = id === target ? [1, 1, 1] : row['emitted-color'].map(v => v * .35);
  engine.update({'show-id': 'gpu-profile', epoch: 1, revision: 1, 'frame-number': ++frameNumber, rig, output: {values}});
  const out = [];
  for (let i = 0; i < frames; i++) {
    engine.draw(0);
    const slot = engine.slotStates.find(s => s.id === target) || null;
    const blob = await canvas.convertToBlob({type: 'image/png'});
    const url = await new Promise(resolve => { const reader = new FileReader(); reader.onload = () => resolve(reader.result); reader.readAsDataURL(blob); });
    out.push({url, target, weight: slot?.weight ?? 0, slots: engine.slotStates.map(s => [s.id, +s.weight.toFixed(2)])});
    await new Promise(resolve => setTimeout(resolve, interval));
  }
  engine.setLightBudget(null);
  return out;
};

window.__engine = () => engine;
