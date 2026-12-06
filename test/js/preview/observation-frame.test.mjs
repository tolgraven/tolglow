import test from 'node:test';
import assert from 'node:assert/strict';
import {WorkerRoomPreview, blinkEngine} from '../../../js/preview/worker-proxy.js';
import {CommittedFrames, showIdentity} from '../../../js/preview/presentation.js';

const identity = {'runtime-id': 'runtime-1', 'show-id': 'show-1', epoch: 7};
const colors = {41: [23, 3, 5], 42: [54, 6, 8], 43: [98, 9, 12]};
const report = showFrame => ({type: 'frame', generation: 1, frameId: showFrame + 100,
  runtimeId: 'runtime-1', showId: 'show-1', epoch: 7, showFrame, presented: true, telemetry: {}});

function previewProbe() {
  const messages = [], closed = [];
  const makeCanvas = () => ({width: 1, height: 1, rgb: null,
    getContext() {return {transferFromImageBitmap: bitmap => {this.rgb = bitmap.rgb;}};}});
  const canvas = makeCanvas();
  canvas.ownerDocument = {hidden: false, createElement: makeCanvas};
  const preview = Object.assign(Object.create(WorkerRoomPreview.prototype), {
    canvas, visible: true, generation: 1, identity: showIdentity(identity),
    disposed: false, lastFrame: 0, discardedFrames: 0, surfaceAllowed: false, observationId: 0,
    videoId: 0, actions: [], actionId: 0,
    resolveReady() {}, fail(error) {throw error;},
    worker: {postMessage(message) {messages.push(message);}},
    refresh: {setActive() {}}, navigation: {refreshActivity() {}}, sendState() {}
  });
  const bitmap = frame => ({width: 1, height: 1, rgb: colors[frame], close() {closed.push(frame);}});
  const observation = (frame, requestId, props) =>
    ({...report(frame), type: 'observation-frame', requestId, bitmap: bitmap(frame), ...props});
  return {preview, canvas, bitmap, observation, messages, closed};
}

function surfacePreview(t, send = () => {}, options = {surface: true}) {
  const document = Object.assign(new EventTarget(), {hidden: false, hasFocus: () => true});
  const window = Object.assign(new EventTarget(), {IntersectionObserver: class {observe() {} disconnect() {}}});
  const surface = {};
  const canvas = Object.assign(new EventTarget(), {ownerDocument: document, style: {},
    getBoundingClientRect: () => ({width: 640, height: 480}), transferControlToOffscreen: () => surface});
  const globals = {document, window, devicePixelRatio: 1,
    requestAnimationFrame: () => 1, cancelAnimationFrame() {},
    matchMedia: () => Object.assign(new EventTarget(), {matches: false}),
    ResizeObserver: class {observe() {} disconnect() {}},
    OffscreenCanvas: class {getContext() {return {};}}};
  const previous = Object.keys(globals).map(key => [key, Object.getOwnPropertyDescriptor(globalThis, key)]);
  for (const [key, value] of Object.entries(globals)) {
    Object.defineProperty(globalThis, key, {value, configurable: true, writable: true});
  }
  const messages = [], closed = [];
  let preview;
  t.after(() => {
    preview?.dispose();
    for (const [key, descriptor] of previous) {
      if (descriptor) Object.defineProperty(globalThis, key, descriptor);
      else delete globalThis[key];
    }
  });
  preview = new WorkerRoomPreview(canvas, null, {...options, workerFactory: () => ({
    postMessage(message, transfers) {messages.push(message); send(message, transfers);}, terminate() {}
  })});
  preview.identity = showIdentity(identity);
  const share = active => canvas.dispatchEvent(new CustomEvent('tolglow-preview-external', {detail: {owner: 'airplay', active}}));
  const bitmap = frame => ({width: 1, height: 1, rgb: colors[frame], close() {closed.push(frame);}});
  return {preview, canvas, document, surface, share, bitmap, messages, closed};
}

test('page-owned presentation pairs every bitmap with its own show frame', () => {
  const {preview, bitmap, messages, closed} = previewProbe();
  const pairs = [];
  preview.observedFrame = (canvas, _showId, _epoch, frame) => pairs.push([frame, canvas.rgb]);
  for (const frame of [41, 42, 43]) preview.receive({...report(frame), bitmap: bitmap(frame)});
  assert.deepEqual(pairs, [41, 42, 43].map(frame => [frame, colors[frame]]));
  assert.deepEqual(messages.map(x => x.frameId), [141, 142, 143]);
  assert.deepEqual(closed, [41, 42, 43]);
});

test('a hidden tab keeps video capture alive only while the external activity lease remains', async t => {
  const transfers = [];
  const {preview, canvas, document, surface, share, bitmap, messages, closed} = surfacePreview(t, (message, list) => {
    if (message.type === 'surface') transfers.push(...list);
  });
  const samples = [], first = bitmap(41);
  canvas.tolglowCaptureVideo = source => samples.push(source.rgb);
  share(true);
  preview.receive({type: 'render-start'});
  preview.receive({...report(41), bitmap: first});
  assert.deepEqual(transfers, [surface, first]);
  assert.deepEqual(closed, [], 'only the worker owns the successfully transferred image');

  const videoRequest = () => messages.findLast(message => message.type === 'video-request');
  preview.receive({...report(41), video: {requestId: videoRequest().requestId, bitmap: bitmap(41)}});
  const outstanding = videoRequest(), observation = preview.requestObservation(true);
  document.hidden = true;
  document.dispatchEvent(new Event('visibilitychange'));
  assert.equal(await observation, null, 'the hidden document still cancels observations');
  assert.equal(preview.visible, true, 'the external lease keeps the worker active');
  preview.receive({...report(42), video: {requestId: outstanding.requestId, bitmap: bitmap(42)}});
  assert.deepEqual(samples, [colors[41], colors[42]], 'hidden AirPlay still receives the current fenced image');
  assert.ok(videoRequest().requestId > outstanding.requestId);
  assert.ok(!messages.some(message => message.type === 'video-cancel'));

  const expired = videoRequest();
  share(false);
  assert.equal(preview.visible, false);
  assert.equal(await preview.draw(), false);
  preview.receive({...report(43), video: {requestId: expired.requestId, bitmap: bitmap(43)}});
  assert.deepEqual(samples, [colors[41], colors[42]]);
  assert.deepEqual(closed, [41, 42, 43], 'every video sample, including the retired generation, closes');
  assert.equal(videoRequest(), expired, 'a suspended preview asks for no further copies');
});

test('a failed first-frame handover closes the bitmap still owned by the proxy', async t => {
  for (const failing of ['video-request', 'surface']) await t.test(failing, t => {
    const {preview, canvas, share, bitmap, messages, closed} = surfacePreview(t, message => {
      if (message.type === failing) throw new DOMException('Could not send first frame', 'DataCloneError');
    });
    canvas.tolglowCaptureVideo = () => {};
    share(true);
    preview.receive({type: 'render-start'});
    preview.receive({...report(41), bitmap: bitmap(41)});
    assert.equal(preview.error, 'Could not send first frame');
    assert.equal(preview.worker, null);
    assert.deepEqual(closed, [41]);
    assert.ok(!messages.some(message => message.type === 'frame-ack'), 'the renderer already stopped');
  });
});

test('a paused draw replaces older video demand and reads the intended image while the DOM canvas is stale', async () => {
  const {preview, canvas, bitmap, messages, closed} = previewProbe();
  preview.surface = true;
  preview.paused = true;
  canvas.rgb = colors[41];
  const samples = [];
  canvas.tolglowCaptureVideo = source => {
    samples.push(source.rgb);
    delete canvas.tolglowCaptureVideo;
  };

  preview.receive(report(41));
  const older = messages.at(-1);
  const draw = preview.draw();
  const requested = messages.at(-1);
  assert.deepEqual(messages.map(x => [x.type, x.actionThrough]), [['video-request', 0], ['video-request', 1]]);

  preview.receive({...report(42), actionThrough: 0, video: {requestId: older.requestId, bitmap: bitmap(42)}});
  assert.deepEqual(samples, [], 'an earlier frame cannot reach the first reader');
  assert.deepEqual(closed, [42]);
  preview.receive({...report(43), actionThrough: 1, video: {requestId: requested.requestId, bitmap: bitmap(43)}});
  assert.equal(await draw, true);
  assert.deepEqual(canvas.rgb, colors[41]);
  assert.deepEqual(samples, [colors[43]]);
  assert.deepEqual(closed, [42, 43]);
  assert.equal(messages.length, 2, 'removing the reader ends demand');
});

test('a delayed worker report requests the exact source image independently of the compositor canvas', async () => {
  const {preview, canvas, observation, messages, closed} = previewProbe();
  let pending = null;
  const host = {requestAnimationFrame(callback) {assert.equal(pending, null); pending = callback; return 1;},
    cancelAnimationFrame() {pending = null;}};
  const nextPageFrame = () => {const callback = pending; pending = null; callback?.();};
  preview.readers = new CommittedFrames(frames => preview.readCommitted(frames), host);
  preview.surface = true;
  preview.receive(report(41));
  assert.equal(pending, null, 'no reader schedules a page callback or requests an image');
  assert.deepEqual(messages, []);

  const samples = [], reported = [];
  preview.observedFrame = (image, _showId, _epoch, frame, capture) => {
    assert.equal(image, null, 'the mutable compositor canvas cannot identify its pixels');
    reported.push(frame);
    samples.push(capture(true));
  };
  preview.receive(report(42));
  nextPageFrame();
  assert.deepEqual(reported, []);
  canvas.rgb = [255, 255, 0];
  preview.receive(report(43));
  nextPageFrame(); nextPageFrame();
  assert.deepEqual(reported, [42, 43]);
  assert.deepEqual(messages.map(message => message.type), ['observation-request']);
  assert.equal(samples[0], samples[1], 'only one frame sample can be in flight');
  preview.receive(observation(43, messages[0].requestId));
  const sampled = await samples[0];
  assert.deepEqual([sampled.showFrame, sampled.canvas.rgb], [43, colors[43]]);
  assert.deepEqual(canvas.rgb, [255, 255, 0]);
  assert.deepEqual(closed, [43]);
});

test('cancelling an observation releases the request and closes stale samples', async () => {
  const {preview, canvas, observation, messages, closed} = previewProbe();
  preview.surface = true;
  const withdrawn = preview.requestObservation(true);
  preview.cancelObservation();
  assert.equal(await withdrawn, null);
  const epoch = preview.requestObservation(true);
  assert.equal(await preview.requestObservation(false), null, 'an in-flight crop cannot supply a whole image');
  preview.receive(observation(41, messages[0].requestId));
  preview.receive(observation(42, messages[2].requestId, {epoch: 6}));
  assert.equal(await epoch, null);
  const paused = preview.requestObservation(true);
  preview.pause();
  assert.equal(await paused, null);
  preview.receive(observation(43, messages[3].requestId));
  assert.deepEqual(closed, [41, 42, 43]);
  assert.equal(await preview.requestObservation(true), null);
  preview.paused = false;
  canvas.ownerDocument.hidden = true;
  assert.equal(await preview.requestObservation(true), null);
  assert.deepEqual(messages.map(message => message.type), ['observation-request', 'observation-cancel',
    'observation-request', 'observation-request', 'observation-cancel']);
});

test('only Blink hands the visible canvas to the worker by default', t => {
  const chrome = 'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/158.0.0.0 Safari/537.36';
  const headless = chrome.replace('Chrome/', 'HeadlessChrome/');
  const safari = 'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/19.1 Safari/605.1.15';
  const wkwebview = 'Mozilla/5.0 (iPad; CPU OS 19_1 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Mobile/15E148';
  const iosChrome = 'Mozilla/5.0 (iPad; CPU OS 19_1 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) CriOS/158.0.0.0 Mobile/15E148 Safari/604.1';
  assert.deepEqual([chrome, headless, safari, wkwebview, iosChrome].map(ua => blinkEngine(ua)),
    [true, true, false, false, false]);
  // Node's own user agent is not Blink: without an explicit option the page presents.
  assert.equal(blinkEngine(globalThis.navigator?.userAgent ?? ''), false);
  assert.equal(surfacePreview(t, () => {}, {}).preview.surfaceAllowed, false);
});
