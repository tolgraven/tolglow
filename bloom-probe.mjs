import * as THREE from 'three';
import {BlendFunction, BloomEffect, EffectPass} from 'postprocessing';
import {FullScreenQuad} from 'three/addons/postprocessing/Pass.js';
import {UnrealBloomPass} from 'three/addons/postprocessing/UnrealBloomPass.js';
import {SceneRenderer} from './js/preview/scene-renderer.js';

const viewport = {width: 384, height: 224, pixelRatio: 1};
const threshold = 1.1;
const smoothing = .01;
const strength = .28;
const centerX = 144;
const centerY = 84;
const stage = {
  'show-id': 'bloom-display-reference', epoch: 1, revision: 1, 'frame-number': 1,
  rig: {room: {width: 9.4, height: 3.7, depth: 8.2}, fixtures: [
    {id: 'violet', position: [-2.45, 3, -1.82], 'beam-angle': 19},
    {id: 'magenta', position: [2.35, 2.89, -1.62], 'beam-angle': 21},
    {id: 'amber', position: [0.12, 0.81, -3.54], 'beam-angle': 12}
  ], surfaces: [{id: 'wing', point: [-2.48, 0.78, 0.5], size: [0.79, 1.56],
    normal: [0, 0, 1], 'u-axis': [1, 0, 0]}]},
  output: {values: {
    violet: {'emitted-color': [0.28, 0.009, 1], direction: [2.57, -1.55, 1.12]},
    magenta: {'emitted-color': [0.86, 0.009, 0.45], direction: [-2.23, -1.44, 0.92]},
    amber: {'emitted-color': [1, 0.24, 0.033], direction: [0.28, -0.77, 4.28]}
  }}
};

function readHalf(renderer, target) {
  const words = new Uint16Array(target.width * target.height * 4);
  renderer.readRenderTargetPixels(target, 0, 0, target.width, target.height, words);
  return Float32Array.from(words, THREE.DataUtils.fromHalfFloat);
}

function readDisplay(gl, canvas, floatCanvas) {
  const type = floatCanvas ? gl.getParameter(gl.IMPLEMENTATION_COLOR_READ_TYPE) : gl.UNSIGNED_BYTE;
  const ArrayType = type === gl.HALF_FLOAT ? Uint16Array : type === gl.FLOAT ? Float32Array : Uint8Array;
  const pixels = new ArrayType(canvas.width * canvas.height * 4);
  gl.readPixels(0, 0, canvas.width, canvas.height, gl.RGBA, type, pixels);
  return type === gl.HALF_FLOAT ? Float32Array.from(pixels, THREE.DataUtils.fromHalfFloat) : pixels;
}

function watchDraws(gl, renderer, callback) {
  const draws = [], clears = [];
  const hooks = {drawArrays: draws, drawElements: draws, clear: clears};
  const originals = Object.entries(hooks).map(([method, log]) => {
    const original = gl[method];
    gl[method] = function(...args) {
      const target = renderer.getRenderTarget();
      log.push({target: target?.texture.name || (target ? 'composer' : 'display'),
        size: [target?.width ?? gl.drawingBufferWidth, target?.height ?? gl.drawingBufferHeight]});
      return original.apply(this, args);
    };
    return [method, original];
  });
  try { callback(); }
  finally { for (const [method, original] of originals) gl[method] = original; }
  return {draws, clears, coveredPixels: draws.reduce((n, {size: [w, h]}) => n + w * h, 0)};
}

function difference(base, candidate) {
  let changed = 0, alphaChanged = 0, maxRGB = 0, maxAlpha = 0, sum = 0, squared = 0;
  for (let i = 0; i < base.length; i++) {
    const error = Math.abs(base[i] - candidate[i]);
    if (i % 4 === 3) {
      if (error) alphaChanged++;
      maxAlpha = Math.max(maxAlpha, error);
    } else {
      if (error) changed++;
      maxRGB = Math.max(maxRGB, error);
      sum += error; squared += error * error;
    }
  }
  const components = base.length * .75;
  return {components, changed, alphaChanged, maxAlpha, maxRGB, meanRGB: sum / components, rmsRGB: Math.sqrt(squared / components)};
}

function range(pixels, white, ceiling) {
  let aboveWhite = 0, atCeiling = 0, maxRGB = 0, minAlpha = Infinity, maxAlpha = -Infinity;
  for (let i = 0; i < pixels.length; i++) {
    const value = pixels[i];
    if (!Number.isFinite(value)) throw new Error('Non-finite pixel');
    if (i % 4 === 3) { minAlpha = Math.min(minAlpha, value); maxAlpha = Math.max(maxAlpha, value); }
    else {
      if (value > white) aboveWhite++;
      if (value >= ceiling) atCeiling++;
      maxRGB = Math.max(maxRGB, value);
    }
  }
  return {aboveWhite, atCeiling, maxRGB, minAlpha, maxAlpha};
}

function makeCandidate(renderer, camera, {levels, radius, intensity, blend = BlendFunction.ADD}) {
  const effect = new BloomEffect({blendFunction: blend, luminanceThreshold: threshold,
    luminanceSmoothing: smoothing, intensity, levels, radius});
  const pass = new EffectPass(camera, effect);
  pass.initialize(renderer, renderer.getContext().getContextAttributes().alpha, THREE.HalfFloatType);
  pass.fullscreenMaterial.encodeOutput = false;
  const render = pass.render.bind(pass);
  // Three's pass order differs from pmndrs, whose composer also disables autoClear.
  pass.render = (gpu, writeBuffer, readBuffer, dt) => {
    const clear = gpu.autoClear;
    gpu.autoClear = false;
    try { render(gpu, readBuffer, writeBuffer, dt); }
    finally { gpu.autoClear = clear; }
  };
  return {effect, pass};
}

function impulseSource(width, height) {
  const material = new THREE.ShaderMaterial({uniforms: {shift: {value: 0}, signal: {value: 8}, side: {value: 4}},
    depthTest: false, depthWrite: false, blending: THREE.NoBlending, toneMapped: false,
    vertexShader: 'void main(){gl_Position=vec4(position.xy,0.,1.);}',
    fragmentShader: `uniform float shift, signal, side;
      void main(){float bias=side<2.?0.5:0.;
        vec2 delta=abs(gl_FragCoord.xy-vec2(${centerX}.0+shift+bias,${centerY}.0+bias));
        float v=max(delta.x,delta.y)<side*.5?signal:0.; gl_FragColor=vec4(v,v,v,.31);}`});
  const quad = new FullScreenQuad(material);
  const input = new THREE.WebGLRenderTarget(width, height, {type: THREE.HalfFloatType, depthBuffer: false});
  input.texture.colorSpace = THREE.LinearSRGBColorSpace;
  const output = input.clone();
  return {material, quad, input, output, dispose() {material.dispose(); quad.dispose(); input.dispose(); output.dispose();}};
}

const rings = [[4, 8], [8, 16], [16, 32], [32, 48], [48, 72]];
function profile(pixels, width, height, shift = 0) {
  const sums = new Float64Array(rings.length), counts = new Uint32Array(rings.length);
  let energy = 0, haloPixels = 0;
  for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
    const value = pixels[(y * width + x) * 4];
    const r = Math.hypot(x + .5 - centerX - shift, y + .5 - centerY);
    for (let i = 0; i < rings.length; i++) if (r >= rings[i][0] && r < rings[i][1]) {
      sums[i] += value; counts[i]++; break;
    }
    if (r >= 4) { energy += value; if (value > .001) haloPixels++; }
  }
  return {means: Array.from(sums, (value, i) => value / counts[i]), energy, haloPixels};
}

function scopeImpulse(engine, setting, calibrate) {
  const {renderer, width, height, bloom, camera} = engine;
  const gl = renderer.getContext();
  const probe = impulseSource(width, height);
  function one(pass, {signal = 8, shift = 0, side = 4} = {}) {
    const {material, quad, input, output} = probe;
    material.uniforms.shift.value = shift;
    material.uniforms.signal.value = signal;
    material.uniforms.side.value = side;
    renderer.setRenderTarget(input);
    quad.render(renderer);
    pass.setSize(width, height);
    const ops = watchDraws(gl, renderer, () => pass.render(renderer, output, input, 0, false));
    const pixels = readHalf(renderer, pass.needsSwap ? output : input);
    return {profile: profile(pixels, width, height, shift), ops, range: range(pixels, 1, 65504)};
  }
  try {
    const stock = one(bloom);
    let config = setting;
    const sweep = [];
    if (calibrate) {
      const control = stock.profile.means;
      for (const radius of [.2, .4, .65, .85, 1]) {
        const test = makeCandidate(renderer, camera, {levels: 5, radius, intensity: 1});
        try {
          const {means} = one(test.pass).profile;
          const gain = control[0] / means[0];
          const score = control.reduce((sum, target, i) => sum + (Math.log((gain * means[i] + 1e-6) / (target + 1e-6))) ** 2, 0);
          sweep.push({levels: 5, radius, intensity: gain, score});
        } finally {test.pass.dispose();}
      }
      const [{levels, radius, intensity}] = sweep.sort((a, b) => a.score - b.score);
      config = {levels, radius, intensity};
    }
    const candidate = makeCandidate(renderer, camera, config);
    const defaults = makeCandidate(renderer, camera, {levels: 8, radius: .85, intensity: 1});
    try {
      const primary = one(candidate.pass);
      const negative = [{signal: 1.095}, {signal: 1.13}, {signal: 1.8, side: 1.1, shift: 1}, {signal: 8, shift: 1}]
        .map(input => ({input, stock: one(bloom, input), candidate: one(candidate.pass, input)}));
      return {stock, candidate: primary, eightLevelsDrawCount: one(defaults.pass).ops.draws.length, negative, config, sweep};
    } finally {candidate.pass.dispose(); defaults.pass.dispose();}
  } finally {renderer.setRenderTarget(null); probe.dispose();}
}

function pairPng(stock, candidate, name, width, height) {
  const sheet = document.createElement('canvas');
  sheet.width = width * 2; sheet.height = height + 42;
  const context = sheet.getContext('2d');
  context.fillStyle = '#171723'; context.fillRect(0, 0, sheet.width, sheet.height);
  context.fillStyle = '#fafafa'; context.font = '14px system-ui';
  context.fillText(name, 8, 17);
  for (const [i, [label, rgba]] of [['Three r187 stock', stock], ['pmndrs 6.39.6 · calibrated 5-level', candidate]].entries()) {
    const pixels = new Uint8ClampedArray(rgba.length);
    const stride = width * 4;
    for (let y = 0; y < height; y++) pixels.set(rgba.subarray(y * stride, (y + 1) * stride), (height - y - 1) * stride);
    context.putImageData(new ImageData(pixels, width, height), i * width, 42);
    context.fillText(label, i * width + 8, 35);
  }
  return sheet.toDataURL('image/png').split(',')[1];
}

export function scopeIsolatedImpulse() {
  const renderer = new THREE.WebGLRenderer({canvas: new OffscreenCanvas(288, 168), alpha: true});
  const camera = new THREE.PerspectiveCamera(49, 1, .08, 100);
  const bloom = new UnrealBloomPass(new THREE.Vector2(288, 168), strength, .4, threshold);
  try {
    const gpu = renderer.getContext();
    const {UNMASKED_RENDERER_WEBGL} = gpu.getExtension('WEBGL_debug_renderer_info');
    const backend = gpu.getParameter(UNMASKED_RENDERER_WEBGL);
    const impulse = scopeImpulse({renderer, bloom, camera, width: 288, height: 168}, null, true);
    const error = gpu.getError();
    if (error !== gpu.NO_ERROR) throw new Error(`WebGL error 0x${error.toString(16)}`);
    return {backend, revision: THREE.REVISION, impulse};
  } finally {bloom.dispose(); renderer.dispose();}
}

export function scopeRoom({worker = false, extended = false, setting, media = false, clip = false, quick = false} = {}) {
  const canvas = worker ? new OffscreenCanvas(1, 1) : document.createElement('canvas');
  if (!worker) {
    canvas.style.cssText = `display:block;width:${viewport.width}px;height:${viewport.height}px`;
    document.body.append(canvas);
  }
  const originalMedia = globalThis.matchMedia;
  if (extended) globalThis.matchMedia = query => query === '(dynamic-range: high)' ? {matches: true} : originalMedia.call(globalThis, query);
  let engine, candidate;
  try {
    engine = new SceneRenderer(canvas, null, {worker, viewport, autoStart: false, reducedMotion: false, displayHz: 60});
    if (engine.error) throw new Error(engine.error);
    if (!worker) { engine.visible = true; if (!engine.renderer) engine.initialize(); }
    engine.setQuality('mobile');
    engine.renderScale = .75;
    engine.resize();
    engine.measureLoad = () => {};
    engine.setWorkLight(0);
    engine.setLightingMode('hold');
    engine.setFog(.38);
    engine.setFilm({bloom: strength, exposure: 1.1, grain: .012});
    engine.update(stage);
    engine.controls.enableDamping = false;
    engine.camera.position.set(-.63, 1.76, 4.26);
    engine.controls.target.set(0, 1.62, -2.05);
    engine.controls.update();
    engine.clock = .85;
    const {renderer, composer, bloom, camera, outputPass} = engine;
    const gl = renderer.getContext();
    const floatCanvas = gl.drawingBufferFormat === gl.RGBA16F;
    if (extended && !floatCanvas) throw new Error('Requested emulated extended output lacks RGBA16F');
    const impulse = setting ? null : scopeImpulse(engine, null, true);
    candidate = makeCandidate(renderer, camera, setting ?? impulse.config);
    candidate.pass.setSize(engine.width, engine.height);
    let linear, operations;
    const renderOutput = outputPass.render.bind(outputPass);
    outputPass.render = (...args) => {
      linear = readHalf(renderer, args[2]);
      return renderOutput(...args);
    };
    for (const pass of [bloom, candidate.pass]) {
      const render = pass.render.bind(pass);
      pass.render = (...args) => { operations = watchDraws(gl, renderer, () => render(...args)); };
    }
    const index = composer.passes.indexOf(bloom);
    const draw = (pass, dt = 0) => {
      linear = operations = null;
      composer.passes[index] = pass;
      engine.draw(dt);
      renderer.setRenderTarget(null);
      const output = readDisplay(gl, canvas, floatCanvas);
      const error = gl.getError();
      if (error !== gl.NO_ERROR) throw new Error(`WebGL error 0x${error.toString(16)}`);
      return {linear, output, operations};
    };
    const frames = [];
    function compareRoom(name, save) {
      const stock = draw(bloom), test = draw(candidate.pass), repeat = draw(bloom);
      bloom.enabled = candidate.pass.enabled = false;
      const off = draw(bloom), candidateOff = draw(candidate.pass);
      bloom.enabled = candidate.pass.enabled = true;
      const [white, ceiling] = floatCanvas ? [1, 4] : [254, 255];
      const summary = {name, display: difference(stock.output, test.output), linear: difference(stock.linear, test.linear),
        stockVsOff: difference(stock.output, off.output), candidateVsOff: difference(test.output, off.output),
        repeatDisplay: difference(stock.output, repeat.output), repeatLinear: difference(stock.linear, repeat.linear),
        disabled: difference(off.output, candidateOff.output), disabledOperations: [off.operations, candidateOff.operations],
        stockDisplay: range(stock.output, white, ceiling), candidateDisplay: range(test.output, white, ceiling),
        stockLinear: range(stock.linear, 1, 65504), candidateLinear: range(test.linear, 1, 65504),
        stockOperations: stock.operations, candidateOperations: test.operations,
        fog: {time: engine.fog.field.time, max: engine.fog.field.stats().maximumDensity}, worker};
      if (save) frames.push(pairPng(stock.output, test.output, name, canvas.width, canvas.height));
      return summary;
    }
    const cases = [compareRoom('Fixed audience view · crossing beams · maintained haze', media)];
    if (!quick) {
    const moved = structuredClone(stage);
    moved.revision = 2; moved['frame-number'] = 2;
    moved.output.values.violet.direction = [1.65, -2.02, 1.32];
    moved['glass-meshes'] = {lens: {kind: 'sphere'}};
    moved['glass-volumes'] = [{id: 'lens', mesh: 'lens', position: [.5, 1.48, .12],
      'half-size': [.65, .65, .65], color: [.23, .89, 1], strength: 1}];
    engine.update(moved);
    if (!engine.glass.enabled) throw new Error('Glass fixture was not installed');
    if (!engine.burst({position: [-1, .25, .4], direction: [1, .5, -.25], duration: 1.5, strength: 4}))
      throw new Error('Fresh plume was rejected');
    engine.draw(.09);
    const motionLabel = 'Fixed audience view · moving heads · glass and fresh plume';
    cases.push(compareRoom(motionLabel, media));
    if (media && clip) for (let i = 1; i < 6; i++) {
      const next = structuredClone(moved);
      next.revision += i; next['frame-number'] += i;
      next.output.values.violet.direction[0] += i * .12;
      next.output.values.magenta.direction[1] += i * .033;
      engine.update(next);
      engine.clock += 1 / 6;
      frames.push(pairPng(draw(bloom, 1 / 6).output, draw(candidate.pass).output, motionLabel, canvas.width, canvas.height));
    }
    }
    composer.passes[index] = bloom;
    const disabledUsesNoDraw = cases.every(row => row.disabledOperations.every(ops => ops === null));
    const report = {backend: engine.deviceRenderer, revision: THREE.REVISION, scene: [engine.width, engine.height],
      display: [canvas.width, canvas.height], fog: [engine.fog.width, engine.fog.height], samples: engine.sceneTarget.samples,
      displayRange: engine.displayRange, floatCanvas, workLight: engine.workLight, exposure: engine.filmSettings.exposure,
      viewingPosition: engine.camera.position.toArray(), cameraTarget: engine.controls.target.toArray(), disabledUsesNoDraw,
      outputColor: renderer.outputColorSpace, composerColor: composer.readBuffer.texture.colorSpace || 'NoColorSpace (raw linear)', cases, impulse};
    const texturesBefore = renderer.info.memory.textures;
    candidate.pass.dispose(); candidate = null;
    report.releasedCandidateTextures = texturesBefore - renderer.info.memory.textures;
    engine.dispose(); engine = null;
    return {report, frames};
  } finally {
    if (extended) globalThis.matchMedia = originalMedia;
    candidate?.pass.dispose(); engine?.dispose();
    if (!worker) canvas.remove();
  }
}

if (typeof WorkerGlobalScope !== 'undefined' && self instanceof WorkerGlobalScope) {
  self.onmessage = ({data}) => {
    try { self.postMessage(scopeRoom({...data, worker: true})); }
    catch (error) { self.postMessage({error: error.stack}); }
  };
}
