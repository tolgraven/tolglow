import {DisplayRefresh} from './display-clock.js';
import {RigEditorInput} from './editor.js';
import * as THREE from 'three';
import {SceneRenderer} from './scene-renderer.js';
import {cameraControls, cameraPreset} from './camera.js';
import {PreviewActivity} from './preview-activity.js';
import {CameraNavigator} from './camera-navigation.js';
import {LatestStateChannel} from './mailbox.js';
import {CommittedFrames, presentFrame, showIdentity} from './presentation.js';
import {diffusedPixel, pixelFrame} from './pixel-frame.js';
import {clamp, roomDimensions} from './math.js';
import {MAX_FULL_LIGHTS} from './render-quality.js';

const sceneFields = ['rig', 'editor', 'sculpt-guide', 'spatial-volumes', 'volume-guides', 'glass-meshes', 'glass-volumes', 'video-surfaces'];

export function workerSupported() {
  return typeof Worker !== 'undefined' && typeof OffscreenCanvas !== 'undefined'
    && typeof OffscreenCanvas.prototype.transferToImageBitmap === 'function';
}

// The worker can present completed frames itself when the visible canvas can be
// handed over and an offscreen canvas accepts bitmaps. A page thread busy with
// Studio state then no longer limits how often the room reaches the display.
export function surfaceSupported(canvas) {
  if (typeof canvas?.transferControlToOffscreen !== 'function' || typeof OffscreenCanvas === 'undefined') return false;
  try {return Boolean(new OffscreenCanvas(1, 1).getContext('bitmaprenderer'));}
  catch {return false;}
}

// Worker-owned presentation has been measured and reviewed only in Blink
// (#632). Safari and WKWebView expose the same APIs, but whether they show
// worker frames without a page task is unverified, so outside Blink the page
// keeps presenting acknowledged bitmaps unless {surface: true} is passed.
export const blinkEngine = (userAgent = globalThis.navigator?.userAgent ?? '') =>
  /Chrom(?:e|ium)\//.test(userAgent);

/** DOM/input owner only. Scene, fog and WebGL objects live in the worker. */
export class WorkerRoomPreview {
  constructor(canvas, status, options = {}) {
    this.canvas = canvas; canvas.tolglowPreview = this; this.status = status; this.disposed = false;
    this._ready = false; this.presented = false; this.room = [12, 5, 10]; this.snapshot = null;
    this.identity = showIdentity(null); this.visible = false; this.generation = 0; this.paused = false;
    this.filmSettings = {}; this.lightingMode = 'hold'; this.fogOverride = null; this.workLight = .12; this.qualityChoice = 'auto'; this.lightBudgetChoice = null; this.actions = []; this.actionId = 0;
    this.lastFrame = 0; this.discardedFrames = 0; this.telemetry = {}; this.rendering = false;
    this.surfaceAllowed = options.surface ?? blinkEngine(); this.surface = false;
    this.observationId = 0; this.videoId = 0; this.lookId = 0; this.lookRequest = null;
    this.readers = new CommittedFrames(frames => this.readCommitted(frames));
    this.navigationListeners = new Set();
    this.abort = new AbortController(); this.whenReady = new Promise(resolve => {this.resolveReady = resolve;});
    this.camera = new THREE.PerspectiveCamera(49, 1, .08, 100);
    this.controls = cameraControls(this.camera, canvas); cameraPreset(this.camera, this.controls, this.room, 'audience'); this.cameraName = 'audience';
    this.controls.addEventListener('change', () => this.sendState());
    this.reducedMotion = matchMedia('(prefers-reduced-motion: reduce)'); this.coarsePointer = matchMedia('(pointer: coarse)');
    const signal = this.abort.signal;
    canvas.ownerDocument?.addEventListener('visibilitychange', () => {
      if (canvas.ownerDocument.hidden) this.cancelObservation();
    }, {signal});
    this.reducedMotion.addEventListener('change', () => {this.navigation?.notify(); this.sendState();}, {signal});
    this.coarsePointer.addEventListener('change', () => this.sendState(), {signal});
    this.navigation = new CameraNavigator({camera: this.camera, controls: this.controls, canvas,
      room: () => this.room, snapshot: () => this.snapshot, visibleLights: () => this.telemetry.lightIds,
      active: () => this.visible && !this.paused && !this.disposed,
      reducedMotion: () => this.reducedMotion.matches, changed: () => this.sendState()});
    this.navigation.subscribe(state => this.notifyNavigation(state));
    this.resizeObserver = new ResizeObserver(() => this.resize()); this.resizeObserver.observe(canvas);
    this.displayHz = 60;
    this.refresh = new DisplayRefresh(hz => {this.displayHz = hz; this.sendState();});
    this.activity = new PreviewActivity(canvas, active => this.changeActivity(active));
    this.setStatus('Starting background room renderer…');
    try {
      const createWorker = options.workerFactory || (url => new Worker(url, {type: 'module', name: 'tolglow-room-preview'}));
      this.worker = createWorker(new URL('./preview-worker.js', import.meta.url));
      this.channel = new LatestStateChannel(message => {
        const {snapshot, receivedAt: _receivedAt, film, actions, ...controls} = message.state;
        const previous = this.lastSentSnapshot;
        const projection = snapshot && snapshot !== previous ? {...snapshot} : null;
        const controlsKey = controls.paused || actions.length ? null : JSON.stringify({...controls,
          film: Object.entries(film).filter(([, value]) => Number.isFinite(value))});
        let outputOnly = controlsKey !== null && !!projection && !!previous &&
          controlsKey === this.lastSentControls && showIdentity(snapshot) === showIdentity(previous);
        if (projection) for (const key of sceneFields) {
          if (snapshot[key] === previous?.[key]) delete projection[key];
          else outputOnly = false;
        }
        const transfers = [];
        if (pixelFrame(projection?.output?.pixels, this.diffuserIds?.size)) {
          // Retain the original for resume and direct-renderer fallback.
          const {rgba, shutters} = projection.output.pixels;
          const pixels = {rgba: rgba.slice(), shutters: shutters.slice()};
          const values = Object.fromEntries(Object.entries(projection.output.values || {})
            .filter(([id]) => !this.diffuserIds.has(id)));
          projection.output = {...projection.output, pixels, values};
          transfers.push(pixels.rgba.buffer, pixels.shutters.buffer);
        }
        this.worker.postMessage({...message, outputOnly, state: {...message.state, snapshot: projection}}, transfers);
        this.lastSentControls = controlsKey;
        this.lastSentSnapshot = snapshot;
      });
      this.worker.onmessage = event => this.receive(event.data);
      this.worker.onerror = event => {event.preventDefault(); this.fail(event.message || 'Background renderer failed');};
      this.worker.onmessageerror = () => this.fail('Background renderer message could not be read');
      this.checkStartup = () => {
        if (this.ready || this.disposed || this.fallback) return;
        if (this.visible && !this.paused) this.fail('Background renderer did not produce its first frame');
      };
      this.startupTimeout = options.startupTimeout ?? 45000;
      this.resize();
    } catch (error) {this.fail(error);}
  }
  get ready() {return this.fallback ? this.fallback.ready : this._ready;}
  setStatus(text) {if (this.status && this.status.textContent !== text) this.status.textContent = text;}
  changeActivity(active) {
    this.refresh.setActive(active && !this.paused);
    if (this.disposed || this.fallback) return;
    this.cancelObservation();
    this.video = null;
    this.visible = active; ++this.generation;
    this.navigation.refreshActivity(); clearTimeout(this.startupTimer);
    // Out-of-band cancellation also invalidates work already waiting on a GPU fence.
    this.worker?.postMessage({type: 'activity', active, generation: this.generation});
    this.lastSentSnapshot = null;
    if (active) {
      if (!this.ready && !this.paused) this.startupTimer = setTimeout(this.checkStartup, this.startupTimeout);
      this.sendState();
    } else {
      if (this.channel) this.channel.pending = null;
      this.actions = []; this.drawRequest?.resolve(false); this.drawRequest = null;
    }
  }
  /** Apply several settings in one state message, so the worker rebuilds at most once. */
  batch(apply) {
    const outer = !this.batching; this.batching = true;
    try {if (this.fallback) this.fallback.batch(apply); else apply();}
    finally {if (outer) {this.batching = false; this.sendState();}}
  }
  sendState() {
    if (this.batching || this.disposed || this.fallback || !this.channel || !this.visible) return;
    const bounds = this.canvas.getBoundingClientRect();
    this.camera.aspect = Math.max(1, bounds.width) / Math.max(1, bounds.height); this.camera.updateProjectionMatrix();
    this.channel.offer({snapshot: this.snapshot, receivedAt: this.receivedAt, lightingMode: this.lightingMode, viewport: {width: Math.max(1, bounds.width), height: Math.max(1, bounds.height), pixelRatio: devicePixelRatio || 1},
      generation: this.generation, paused: this.paused,
      reducedMotion: this.reducedMotion.matches, coarsePointer: this.coarsePointer.matches,
      quality: this.qualityChoice, lightBudget: this.lightBudgetChoice, displayHz: this.displayHz, film: this.filmSettings, fog: this.fogOverride, workLight: this.workLight,
      walkthroughView: this.walkthroughView ?? null,
      camera: {position: this.camera.position.toArray(), target: this.controls.target.toArray(), up: this.camera.up.toArray(), fov: this.camera.fov, name: this.cameraName,
        quaternion: this.navigation?.trackedQuaternion() ?? null},
      actions: this.actions.slice()});
  }
  receive(message) {
    if (message.type === 'observation-frame') {this.completeObservation(message); return;}
    if (message.type === 'look') {this.completeLook(message); return;}
    if (this.disposed || this.fallback) {message.bitmap?.close(); message.video?.bitmap?.close(); return;}
    if (message.type === 'ready') this.channel.open();
    else if (message.type === 'state-ack') {
      this.actions = this.actions.filter(action => action.id > message.actionThrough); this.channel.acknowledge(message.id);
    } else if (message.type === 'status') this.setStatus(message.text);
    else if (message.type === 'render-start') {this.rendering = true; this.startedRendering = true;}
    else if (message.type === 'render-retired') this.rendering = !!message.rendering;
    else if (message.type === 'error') this.fail(message.message);
    else if (message.type === 'frame') {
      this.rendering = !!message.rendering;
      if (!message.bitmap) {this.presentedByWorker(message); return;}
      let handed = false;
      try {
        if (!this.visible || message.generation !== this.generation) {
          message.bitmap.close(); this.discardedFrames++; return;
        }
        // The worker has produced an actual frame. From here the canvas can
        // belong to it; an earlier startup failure still finds it untouched.
        let canvas = null;
        if (!this.presenter && this.surfaceAllowed && surfaceSupported(this.canvas)) {
          // A canvas that already owns a context stays with the page.
          try {canvas = this.canvas.transferControlToOffscreen();} catch {this.surfaceAllowed = false;}
        }
        if (canvas) {
          const current = message.frameId > this.lastFrame && this.frameIdentity(message) === this.identity;
          this.surface = handed = true;
          this.lastFrame = Math.max(this.lastFrame, message.frameId);
          const bitmap = current ? message.bitmap : null;
          try {
            if (!current) {message.bitmap.close(); this.discardedFrames++; this.retryDraw();}
            this.requestVideo();
            // The worker shows this first image itself and reports it like every later one.
            this.worker.postMessage({type: 'surface', canvas, identity: this.identity, frameId: message.frameId, bitmap},
              bitmap ? [canvas, bitmap] : [canvas]);
          } catch (error) {
            bitmap?.close();
            throw error;
          }
          return;
        }
        const accepted = presentFrame(message, this.identity, this.lastFrame, bitmap => {
          // Do not claim the DOM canvas context before an actual worker frame.
          // Worker startup failure therefore leaves the same canvas available
          // for the shared renderer's WebGL capability fallback.
          if (!this.presenter) {
            this.presenter = this.canvas.getContext('bitmaprenderer'); this.bitmapPresenter = !!this.presenter;
            if (!this.presenter) this.presenter = this.canvas.getContext('2d', {alpha: false});
            if (!this.presenter) throw new Error('No canvas bitmap presentation context');
          }
          if (this.canvas.width !== bitmap.width || this.canvas.height !== bitmap.height) {
            this.canvas.width = bitmap.width; this.canvas.height = bitmap.height;
          }
          this.canvas.tolglowCaptureVideo?.(bitmap);
          if (this.bitmapPresenter) this.presenter.transferFromImageBitmap(bitmap);
          else this.presenter.drawImage(bitmap, 0, 0);
          this.presented = true;
          this.observedFrame?.(this.canvas, message.showId, message.epoch, message.showFrame);
        });
        this.lastFrame = Math.max(this.lastFrame, message.frameId);
        if (accepted) this.accepted(message);
        else {this.discardedFrames++; this.retryDraw();}
      } catch (error) {this.fail(error);}
      finally {if (this.worker && !handed) this.worker.postMessage({type: 'frame-ack', frameId: message.frameId});}
    }
  }
  frameIdentity(message) {
    return showIdentity({'runtime-id': message.runtimeId, 'show-id': message.showId, epoch: message.epoch});
  }
  accepted(message) {
    this.telemetry = message.telemetry; this._ready = true; clearTimeout(this.startupTimer); this.resolveReady(true);
    this.reportLightBudget(message.telemetry);
    if (this.drawRequest && message.actionThrough >= this.drawRequest.id) {this.drawRequest.resolve(true); this.drawRequest = null;}
  }
  // An explicit paused draw remains pending until the current show's
  // image arrives, even if its first attempt belonged to an old epoch.
  retryDraw() {
    if (!this.drawRequest) return;
    this.drawRequest.id = ++this.actionId;
    this.requestVideo();
    this.actions.push({id: this.actionId, type: 'draw'}); this.sendState();
  }
  // The worker already placed this frame on the canvas, or closed it. Record
  // the outcome here; nothing in this path can delay the next presentation.
  presentedByWorker(message) {
    const {video} = message;
    this.lastFrame = Math.max(this.lastFrame, message.frameId);
    try {
      if (!this.visible || message.generation !== this.generation) {this.discardedFrames++; return;}
      if (!message.presented || this.frameIdentity(message) !== this.identity) {
        this.discardedFrames++; this.retryDraw(); return;
      }
      this.presented = true; this.accepted(message);
      if (video && this.video?.requestId === video.requestId) {
        const {reader} = this.video;
        this.video = null;
        if (video.bitmap && reader === this.canvas.tolglowCaptureVideo) reader(video.bitmap);
      }
      this.requestVideo();
      if (this.observedFrame) {
        const {generation, runtimeId, showId, epoch, showFrame} = message;
        this.readers.add({generation, runtimeId, showId, epoch, showFrame});
      }
    } catch (error) {this.fail(error);}
    finally {video?.bitmap?.close();}
  }
  readCommitted(frames) {
    if (this.disposed || this.error || !this.visible) return;
    try {
      for (const frame of frames) {
        const identity = this.frameIdentity(frame);
        if (frame.generation === this.generation && identity === this.identity) {
          const capture = center => frame.generation === this.generation && identity === this.identity
            ? this.requestObservation(center) : Promise.resolve(null);
          this.observedFrame?.(null, frame.showId, frame.epoch, frame.showFrame, capture);
        }
      }
    } catch (error) {this.fail(error);}
  }
  // Keep one sample in flight for the reader. A draw upgrades the demand so
  // a frame already on the GPU cannot supply its first sample.
  requestVideo() {
    const reader = this.canvas.tolglowCaptureVideo;
    // An external video lease can keep presentation active in a hidden tab.
    if (!reader || !this.surface || !this.worker || !this.visible || this.disposed) {
      this.cancelVideo();
      return;
    }
    const actionThrough = this.drawRequest?.id ?? 0;
    if (this.video?.reader === reader && this.video.actionThrough >= actionThrough) return;
    const requestId = ++this.videoId;
    this.video = {requestId, actionThrough, reader};
    this.worker.postMessage({type: 'video-request', requestId, actionThrough, generation: this.generation, identity: this.identity});
  }
  cancelVideo() {
    if (!this.video) return;
    const {requestId} = this.video;
    this.video = null;
    this.worker?.postMessage({type: 'video-cancel', requestId});
  }
  canObserve() {
    return this.surface && this.worker && this.visible && !this.paused && !this.disposed &&
      !this.error && !this.canvas.ownerDocument?.hidden;
  }
  requestObservation(center) {
    if (!this.canObserve()) return Promise.resolve(null);
    if (this.observation) return this.observation.center && !center ? Promise.resolve(null) : this.observation.promise;
    const requestId = ++this.observationId;
    let resolve;
    const promise = new Promise(done => {resolve = done;});
    this.observation = {requestId, resolve, promise, center};
    try {this.worker.postMessage({type: 'observation-request', requestId, center, generation: this.generation, identity: this.identity});}
    catch {this.cancelObservation();}
    return promise;
  }
  /**
   * Host A look views (#851): the worker draws the room-look/1 cameras after a
   * completed Room frame. Resolves with the render result (views as RGBA
   * Uint8Arrays) or `{skipped}` when the Room was hidden, over budget, or
   * a newer request replaced this one. One request is in flight.
   */
  requestLook({size = [96, 54], timeoutMs = 5000} = {}) {
    if (!Array.isArray(size) || size.length !== 2 || !size.every(n => Number.isInteger(n) && n > 0))
      return Promise.reject(new RangeError('Look size must be [width, height] in whole pixels'));
    if (this.fallback || !this.worker || this.disposed || this.error) return Promise.resolve({skipped: this.fallback ? 'main-thread' : 'unavailable'});
    this.cancelLook('replaced');
    const requestId = ++this.lookId;
    let resolve;
    const promise = new Promise(done => {resolve = done;});
    // A Room that stops drawing for any other reason still answers.
    const timer = setTimeout(() => this.cancelLook('timeout'), timeoutMs);
    this.lookRequest = {requestId, resolve, timer, requestedAt: performance.now()};
    try {this.worker.postMessage({type: 'look-request', requestId, size});}
    catch {this.cancelLook('unavailable');}
    return promise;
  }
  cancelLook(skipped) {
    if (!this.lookRequest) return;
    const {requestId, resolve, timer} = this.lookRequest;
    this.lookRequest = null; clearTimeout(timer);
    try {this.worker?.postMessage({type: 'look-cancel', requestId});}
    catch {/* A retired worker has no request to cancel. */}
    resolve({skipped});
  }
  completeLook(message) {
    if (this.lookRequest?.requestId !== message.requestId) return;
    const {resolve, requestedAt, timer} = this.lookRequest;
    this.lookRequest = null; clearTimeout(timer);
    const {type, requestId, ...result} = message;
    if (result.views) result.views = Object.fromEntries(Object.entries(result.views).map(([name, buffer]) => [name, new Uint8Array(buffer)]));
    resolve({...result, waitedMs: performance.now() - requestedAt});
  }
  cancelObservation() {
    if (!this.observation) return;
    const {requestId, resolve} = this.observation;
    this.observation = null;
    try {this.worker?.postMessage({type: 'observation-cancel', requestId});}
    catch {/* A retired worker cannot deliver a sample. */}
    resolve(null);
  }
  completeObservation(message) {
    const {bitmap, requestId, showId, epoch, showFrame} = message;
    try {
      if (this.observation?.requestId !== requestId) return;
      const {resolve} = this.observation;
      this.observation = null;
      if (!bitmap || !this.canObserve() || message.generation !== this.generation ||
          this.frameIdentity(message) !== this.identity) {resolve(null); return;}
      try {
        const canvas = this.canvas.ownerDocument.createElement('canvas');
        canvas.width = bitmap.width; canvas.height = bitmap.height;
        const presenter = canvas.getContext('bitmaprenderer');
        if (presenter) presenter.transferFromImageBitmap(bitmap);
        else canvas.getContext('2d', {alpha: false}).drawImage(bitmap, 0, 0);
        resolve({canvas, showId, epoch, showFrame});
      } catch {resolve(null);}
    } finally {bitmap?.close();}
  }
  update(snapshot) {
    if (this.fallback) return this.fallback.update(snapshot);
    if (!snapshot || this.disposed) return;
    this.editorInput ||= new RigEditorInput(this); this.editorInput.update(snapshot);
    const nextIdentity = showIdentity(snapshot);
    if (this.identity !== nextIdentity) {
      this.cancelObservation();
      this.video = null;
      this.identity = nextIdentity; this._ready = false;
      if (this.surface) {
        this.worker?.postMessage({type: 'identity', identity: nextIdentity});
        // A paused draw may produce just one frame for the new identity.
        // Re-arm its video request before the worker receives that state.
        this.requestVideo();
      } else if (this.bitmapPresenter) this.presenter.transferFromImageBitmap(null);
      else this.presenter?.clearRect(0, 0, this.canvas.width, this.canvas.height);
    }
    // Explicit graphics projection: no chat, credentials or definitions cross
    // the render boundary, and only emitted output drives the scene.
    if (snapshot.rig !== this.snapshot?.rig)
      this.diffuserIds = new Set((snapshot.rig?.fixtures || []).filter(diffusedPixel).map(fixture => String(fixture.id)));
    this.receivedAt = performance.timeOrigin + performance.now();
    this.snapshot = {'runtime-id': snapshot['runtime-id'], 'time-ms': snapshot['time-ms'],
      'blackout?': snapshot['blackout?'], master: snapshot.master, 'cut?': snapshot['cut?'], editor: snapshot.editor ?? null, 'show-id': snapshot['show-id'], epoch: snapshot.epoch, revision: snapshot.revision,
      'frame-number': snapshot['frame-number'], rig: snapshot.rig, 'spatial-volumes': snapshot['spatial-volumes'],
      'glass-meshes': snapshot['glass-meshes'] ?? null, 'glass-volumes': snapshot['glass-volumes'] ?? null,
      'sculpt-guide': snapshot['sculpt-guide'] ?? null, 'volume-guides': snapshot['volume-guides'] ?? null,
      'video-surfaces': snapshot['video-surfaces'] ?? null, output: {values: snapshot.output?.values,
        atmosphere: snapshot.output?.atmosphere, pixels: snapshot.output?.pixels}};
    this.room = roomDimensions(snapshot.rig?.room);
    this.camera.far = Math.max(100, 3 * Math.hypot(...this.room)); this.camera.updateProjectionMatrix();
    this.sendState();
  }
  resize() {if (this.fallback) return this.fallback.resize(); this.sendState();}
  setLightingMode(mode) {
    if (!['hold', 'interpolate'].includes(mode)) throw new RangeError('Unknown preview lighting mode');
    this.lightingMode = mode; if (this.fallback) return this.fallback.setLightingMode(mode); this.sendState();
  }
  setQuality(value = 'auto') {
    if (!['auto', 'low', 'mobile', 'desktop', 'high'].includes(value)) throw new Error('Unknown preview quality');
    this.qualityChoice = value; if (this.fallback) return this.fallback.setQuality(value); this.sendState();
  }
  /** Full-light budget for the worker's renderer; null keeps the tier default. Hidden previews apply it on resume. */
  setLightBudget(value = null) {
    this.lightBudgetChoice = value == null ? null : Math.max(0, Math.min(MAX_FULL_LIGHTS, Math.floor(Number(value) || 0)));
    if (this.fallback) return this.fallback.setLightBudget(this.lightBudgetChoice);
    this.sendState();
  }
  /** Tell Studio the worker's effective full-light budget when it changes, as the main-thread renderer does. */
  reportLightBudget(telemetry) {
    const budget = telemetry?.lightBudget;
    if (!Number.isFinite(budget) || budget === this.reportedLightBudget) return;
    this.reportedLightBudget = budget;
    this.canvas.dispatchEvent(new CustomEvent('tolglow-preview-lights', {detail: {budget, quality: telemetry.quality}}));
  }
  get fogAmount() {return this.fogOverride ?? (this.snapshot?.output?.atmosphere ? 1 : .3);}
  setFog(value) {
    this.fogOverride = value == null ? null : clamp(Number(value) || 0, 0, 1);
    if (this.fallback) return this.fallback.setFog(this.fogOverride);
    this.sendState();
  }
  setFilm(settings) {
    Object.assign(this.filmSettings, settings);
    if (this.fallback) return this.fallback.setFilm(this.filmSettings);
    this.sendState();
  }
  setWorkLight(value) {this.workLight = clamp(Number(value) || 0, 0, 1); if (this.fallback) return this.fallback.setWorkLight(value); this.sendState();}
  burst(options) {
    if (this.fallback) return this.fallback.burst(options);
    if (!this.visible || this.snapshot?.output?.atmosphere || this.actions.length >= 32) return false;
    this.actions.push({id: ++this.actionId, type: 'burst', options}); this.sendState(); return true;
  }
  setCamera(name) {
    if (this.fallback) {this.fallback.setCamera(name); this.cameraName = name; return;}
    this.navigation.setMode('orbit');
    cameraPreset(this.camera, this.controls, this.room, name); this.cameraName = name; this.sendState();
  }
  resetCamera() {this.setCamera('audience');}
  setNavigationMode(mode) {if (this.fallback) return this.fallback.setNavigationMode(mode); this.navigation.setMode(mode);}
  setNavigationSpeed(speed) {if (this.fallback) return this.fallback.setNavigationSpeed(speed); this.navigation.setSpeed(speed);}
  setTrackedPose(pose) {if (this.fallback) return this.fallback.setTrackedPose(pose); this.navigation.setTrackedPose(pose);}
  setWalkthroughView(view = null) {
    if (![null, 'venue', 'field'].includes(view)) throw new Error('Walkthrough view must be venue, field or null');
    this.walkthroughView = view; if (this.fallback) return this.fallback.setWalkthroughView(view); this.sendState();
  }
  setInteractionActive(active) {if (this.fallback) return this.fallback.setInteractionActive(active); this.navigation.setInteractionActive(active);}
  moveCamera(direction, pressed) {if (this.fallback) return this.fallback.moveCamera(direction, pressed); this.navigation.move(direction, pressed);}
  getNavigationState() {return this.fallback ? this.fallback.getNavigationState() : this.navigation.state();}
  notifyNavigation(state) {for (const callback of this.navigationListeners) callback(state);}
  onNavigationChange(callback) {
    this.navigationListeners.add(callback); callback(this.getNavigationState());
    return () => this.navigationListeners.delete(callback);
  }
  focusFixture(id) {
    if (this.fallback) return this.fallback.focusFixture(id);
    const fixture = this.snapshot?.rig?.fixtures?.find(entry => String(entry.id) === String(id));
    if (!fixture?.position) return false;
    this.navigation.setMode('orbit');
    this.controls.target.fromArray(fixture.position); this.camera.position.fromArray(fixture.position).add(new THREE.Vector3(1.3, .5, 2));
    this.controls.update(); this.cameraName = 'fixture'; this.sendState(); return true;
  }
  pause() {
    this.paused = true; this.cancelObservation(); this.cancelLook('hidden'); this.refresh.setActive(false);
    if (this.fallback) return this.fallback.pause();
    this.navigation.refreshActivity(); this.sendState();
  }
  resume() {this.paused = false; if (!this.fallback) this.refresh.setActive(this.visible); if (this.fallback) return this.fallback.resume(); this.navigation.refreshActivity(); this.sendState();}
  draw() {
    if (this.disposed || this.error) return Promise.resolve(false);
    if (this.fallback) return Promise.resolve(this.fallback.draw() !== false);
    if (!this.visible) return Promise.resolve(false);
    if (this.drawRequest) {this.requestVideo(); return this.drawRequest.promise;}
    const id = ++this.actionId; let resolve; const promise = new Promise(done => {resolve = done;});
    this.drawRequest = {id, promise, resolve}; this.requestVideo();
    this.actions.push({id, type: 'draw'}); this.sendState(); return promise;
  }
  getTelemetry() {
    if (this.fallback) return {...this.fallback.getTelemetry(), thread: 'main', fallbackReason: this.fallbackReason};
    return {...this.telemetry, ready: this.ready, failed: this.error || null, thread: 'worker', rendering: this.rendering,
      pendingState: !!this.channel?.pending, inFlightState: this.channel?.inFlight, coalescedStates: this.channel?.coalesced || 0,
      discardedFrames: this.discardedFrames, visible: this.visible, hidden: document.hidden, paused: this.paused,
      navigation: this.getNavigationState(), camera: this.camera.position.toArray(), target: this.controls.target.toArray()};
  }
  stopProxy(clear = false) {
    this.cancelObservation();
    this.cancelLook('stopped');
    this.video = null;
    this.refresh?.setActive(false);
    this.editorInput?.dispose(); this.editorInput = null;
    clearTimeout(this.startupTimer); this.navigation?.dispose(); this.abort.abort();
    this.resizeObserver?.disconnect(); this.activity?.dispose(); this.controls.dispose(); this.channel?.close();
    this.readers.clear();
    const worker = this.worker; this.worker = null;
    if (!worker) return;
    // Only the worker can blank a canvas it presents. Let it retire its own
    // resources first, then end it regardless.
    if (clear && this.surface) {worker.postMessage({type: 'dispose'}); setTimeout(() => worker.terminate(), 250);}
    else worker.terminate();
  }
  fail(error) {
    if (this.disposed || this.fallback) return;
    const activity = this.activity;
    const navigation = this.navigation?.state(), pose = this.navigation?.pose; this.stopProxy(); this.rendering = false;
    const reason = String(error?.message || error);
    if (!this.presenter && !this.startedRendering) {
      this.fallbackReason = reason; this.fallback = new SceneRenderer(this.canvas, this.status); this.canvas.tolglowPreview = this;
      Object.defineProperty(this.fallback, 'observedFrame', {get: () => this.observedFrame});
      if (this.fallback.error) {this.resolveReady(false); this.drawRequest?.resolve(false); this.drawRequest = null; return;}
      this.fallback.setLightingMode(this.lightingMode); this.fallback.setQuality(this.qualityChoice); this.fallback.setLightBudget(this.lightBudgetChoice); this.fallback.setFilm(this.filmSettings); this.fallback.setWorkLight(this.workLight); this.fallback.setFog(this.fogOverride); this.fallback.setWalkthroughView(this.walkthroughView ?? null);
      if (this.snapshot) this.fallback.update(this.snapshot);
      this.fallback.camera.position.copy(this.camera.position); this.fallback.controls.target.copy(this.controls.target); this.fallback.controls.update();
      this.camera = this.fallback.camera; this.controls = this.fallback.controls;
      if (navigation) {
        if (navigation.mode === 'tracked') this.fallback.setTrackedPose(pose && {position: pose.position, orientation: pose.orientation, 'diagonal-fov': pose.diagonalFov});
        else this.fallback.setNavigationMode(navigation.mode);
        this.fallback.setNavigationSpeed(navigation.speed);
        this.fallback.setInteractionActive(navigation.interacting);
      }
      this.fallback.onNavigationChange(state => this.notifyNavigation(state));
      if (this.paused) this.fallback.pause();
      this.fallback.whenReady.then(ready => {
        // A working page-thread renderer is an expected outcome, not an error (#1444).
        if (ready) console.info('Tolglow preview: rendering on the page thread:', reason);
        this.resolveReady(ready);
      });
      this.fallback.activity.inheritLeases(activity);
    } else {
      this.error = reason; this._ready = false; this.resolveReady(false); this.setStatus(`Preview unavailable: ${reason}`);
    }
    this.drawRequest?.resolve(false); this.drawRequest = null;
  }
  dispose() {
    if (this.disposed) return; this.disposed = true; this._ready = false; this.stopProxy(true); this.fallback?.dispose();
    this.navigationListeners.clear();
    if (this.bitmapPresenter) this.presenter.transferFromImageBitmap(null);
    else this.presenter?.clearRect(0, 0, this.canvas.width, this.canvas.height);
    this.resolveReady(false); this.drawRequest?.resolve(false); this.drawRequest = null;
    if (this.canvas.tolglowPreview === this) delete this.canvas.tolglowPreview;
  }
}
