import test from 'node:test';
import assert from 'node:assert/strict';
import {PreviewActivity} from '../../../js/preview/preview-activity.js';
import {SceneRenderer} from '../../../js/preview/scene-renderer.js';
import {WorkerRoomPreview} from '../../../js/preview/worker-proxy.js';

test('intersection, document visibility, window focus and page lifecycle all gate the preview', () => {
  const doc = new EventTarget(), win = new EventTarget(), changes = [];
  let intersect, disconnected = 0, focused = true;
  doc.hasFocus = () => focused;
  win.IntersectionObserver = class {
    constructor(callback) {intersect = (ratio, isIntersecting = ratio > 0) => callback([{intersectionRatio: ratio, isIntersecting}]);}
    observe() {}
    disconnect() {disconnected++;}
  };
  const canvas = new EventTarget(), studioActivity = [];
  canvas.addEventListener('tolglow-preview-activity', event => studioActivity.push(event.detail));
  const gate = new PreviewActivity(canvas, active => changes.push(active), doc, win);
  assert.equal(gate.active, false, 'await the first intersection, including clipped ancestors');
  intersect(0, true); intersect(.5); intersect(.75);
  doc.hidden = true; doc.dispatchEvent(new Event('visibilitychange'));
  focused = false; win.dispatchEvent(new Event('blur'));
  doc.hidden = false; doc.dispatchEvent(new Event('visibilitychange'));
  assert.equal(gate.active, false, 'visible tab in a background window');
  intersect(0); focused = true; win.dispatchEvent(new Event('focus'));
  assert.equal(gate.active, false, 'focused window with canvas offscreen');
  intersect(1); win.dispatchEvent(new Event('pagehide'));
  win.dispatchEvent(new Event('focus')); intersect(.1);
  assert.equal(gate.active, false, 'page awaiting restoration');
  win.dispatchEvent(new Event('pageshow')); doc.dispatchEvent(new Event('fullscreenchange'));
  assert.deepEqual(changes, [true, false, true, false, true]);
  gate.dispose(); intersect(0); win.dispatchEvent(new Event('blur'));
  assert.deepEqual(changes, [true, false, true, false, true]);
  assert.equal(disconnected, 1);
  assert.deepEqual(studioActivity, [...changes, false]);
});

test('a detached Room needs a visible intersection but can render without focus', () => {
  const doc = Object.assign(new EventTarget(), {hidden: false, hasFocus: () => false});
  const win = new EventTarget(), canvas = new EventTarget(), changes = [];
  let intersect;
  win.IntersectionObserver = class {
    constructor(callback) {intersect = (ratio, isIntersecting = ratio > 0) => callback([{intersectionRatio: ratio, isIntersecting}]);}
    observe() {}
    disconnect() {}
  };
  const gate = new PreviewActivity(canvas, active => changes.push(active), doc, win);
  const lease = (active, owner = 'room-window') => canvas.dispatchEvent(new CustomEvent('tolglow-preview-external', {
    detail: {owner, active}
  }));
  lease(true);
  assert.equal(gate.active, false, 'a detached Room awaits its first intersection');
  intersect(0, true);
  assert.equal(gate.active, false, 'touching the viewport edge is insufficient');
  intersect(.25);
  assert.equal(gate.active, true, 'an unfocused popup still displays the Room');
  doc.hidden = true; doc.dispatchEvent(new Event('visibilitychange'));
  intersect(.5);
  assert.equal(gate.active, false, 'intersection cannot wake a hidden popup');
  doc.hidden = false; doc.dispatchEvent(new Event('visibilitychange'));
  intersect(0);
  assert.equal(gate.active, false, 'scrolling offscreen suspends the detached Room');
  doc.hidden = true; doc.dispatchEvent(new Event('visibilitychange'));
  lease(true, 'another-output');
  assert.equal(gate.active, true, 'another output owner can present from the hidden popup');
  lease(false, 'another-output');
  assert.equal(gate.active, false, 'the popup lease alone cannot present while hidden');
  doc.hidden = false; doc.dispatchEvent(new Event('visibilitychange'));
  intersect(1);
  lease(false);
  assert.equal(gate.active, false, 'releasing the window owner restores the focus requirement');
  assert.deepEqual(changes, [true, false, true, false, true, false, true, false]);
  gate.dispose();
});

test('a replacement activity preserves owners and waits for page restoration', () => {
  const doc = Object.assign(new EventTarget(), {hidden: true, hasFocus: () => false});
  const win = Object.assign(new EventTarget(), {IntersectionObserver: class {observe() {} disconnect() {}}});
  const canvas = new EventTarget(), changes = [];
  const original = new PreviewActivity(canvas, () => {}, doc, win);
  const lease = detail => canvas.dispatchEvent(new CustomEvent('tolglow-preview-external', {detail}));
  lease({owner: 'airplay', active: true}); lease(true);
  win.dispatchEvent(new Event('pagehide'));
  original.dispose();

  const replacement = new PreviewActivity(canvas, active => changes.push(active), doc, win);
  replacement.inheritLeases(original);
  assert.equal(replacement.active, false);
  lease({owner: 'airplay', active: false});
  win.dispatchEvent(new Event('pageshow'));
  assert.equal(replacement.active, true);
  assert.deepEqual([...original.externalOwners], ['airplay', 'pip']);
  lease(false);
  assert.equal(replacement.active, false);
  replacement.dispose();
  lease(true);
  replacement.inheritLeases(original);
  assert.equal(replacement.active, false);
  assert.deepEqual(changes, [true, false]);
});

for (const backend of ['worker', 'direct']) {
  test(`a terminal ${backend} failure releases active Studio queries before unmount`, t => {
    const canvas = new EventTarget();
    const doc = Object.assign(new EventTarget(), {hidden: true, hasFocus: () => false});
    const win = Object.assign(new EventTarget(), {IntersectionObserver: class {observe() {} disconnect() {}}});
    const activity = new PreviewActivity(canvas, () => {}, doc, win);
    const events = [];
    canvas.addEventListener('tolglow-preview-activity', event => events.push(event.detail));
    const external = active => canvas.dispatchEvent(new CustomEvent('tolglow-preview-external', {
      detail: {owner: 'airplay', active}
    }));
    external(true);

    t.mock.method(console, 'error', () => {});
    const renderer = backend === 'worker'
      ? Object.assign(Object.create(WorkerRoomPreview.prototype), {activity, startedRendering: true,
          abort: new AbortController(), controls: {dispose() {}}, readers: {clear() {}}, resolveReady() {}})
      : Object.assign(Object.create(SceneRenderer.prototype), {activity, lighting: {}, displayClock: {cancel() {}}});
    renderer.fail(new Error('test render failure'));
    external(false);
    external(true);
    activity.dispose();
    assert.deepEqual(events, [true, false]);
  });
}
