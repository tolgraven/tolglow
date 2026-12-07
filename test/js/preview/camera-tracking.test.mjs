import test from 'node:test';
import assert from 'node:assert/strict';
import * as THREE from 'three';
import {CameraNavigator, trackedPose, verticalFov} from '../../../js/preview/camera-navigation.js';

const near = (a, b, tolerance = 1e-9) => assert.ok(Math.abs(a - b) < tolerance, `${a} ≉ ${b}`);

test('diagonal glasses field of view becomes the vertical camera field at the display aspect', () => {
  // 58° diagonal (Viture Beast): 16:9 and 16:10 differ by ~2°, which misaligns a see-through overlay.
  near(verticalFov(58, 16 / 9), 30.41, .01);
  near(verticalFov(58, 16 / 10), 32.74, .01);
  // A square display splits the diagonal evenly.
  near(Math.tan(verticalFov(90, 1) * Math.PI / 360), 1 / Math.SQRT2);
});

test('tracked poses require metres and a unit quaternion; nil ends tracking', () => {
  assert.equal(trackedPose(null), null);
  assert.deepEqual(trackedPose({position: [1, 1.7, 3], orientation: [0, 0, 0, 1], 'diagonal-fov': 58}),
    {position: [1, 1.7, 3], orientation: [0, 0, 0, 1], diagonalFov: 58});
  assert.throws(() => trackedPose({position: [1, 2], orientation: [0, 0, 0, 1]}), /position/);
  assert.throws(() => trackedPose({position: [0, 0, 0], orientation: [0, 0, 0, 2]}), /quaternion/);
  assert.throws(() => trackedPose({position: [0, 0, 0], orientation: [0, 0, 0, 1], 'diagonal-fov': 300}), /field of view/);
});

function navigator() {
  const events = () => Object.assign(new EventTarget(), {});
  globalThis.window ??= events(); globalThis.document ??= events();
  globalThis.requestAnimationFrame ??= () => 1; globalThis.cancelAnimationFrame ??= () => {};
  const canvas = Object.assign(new EventTarget(), {clientHeight: 1080, focus() {}, hasPointerCapture: () => false});
  const camera = new THREE.PerspectiveCamera(49, 16 / 10, .08, 100);
  camera.position.set(1, 2, 8);
  const controls = {enabled: true, target: new THREE.Vector3(0, 1, 0), updates: 0, update() {this.updates++; camera.lookAt(this.target);}};
  let changes = 0;
  const nav = new CameraNavigator({camera, controls, canvas, room: () => [12, 5, 10], snapshot: () => null,
    active: () => true, reducedMotion: () => false, changed: () => changes++});
  return {nav, camera, controls, canvas, changes: () => changes};
}

test('a head pose drives the camera exactly, outside room bounds, and blocks manual input', () => {
  const {nav, camera, controls, canvas, changes} = navigator();
  const look = new THREE.Quaternion().setFromEuler(new THREE.Euler(.5, 1, .3, 'YXZ'));  // steep pitch with roll
  nav.setTrackedPose({position: [20, 1.7, -30], orientation: look.toArray(), 'diagonal-fov': 58});
  assert.equal(nav.state().mode, 'tracked');
  assert.equal(controls.enabled, false);
  assert.deepEqual(camera.position.toArray(), [20, 1.7, -30]);
  assert.ok(camera.quaternion.angleTo(look) < 1e-6);
  near(camera.fov, verticalFov(58, 16 / 10));
  assert.ok(changes() > 0);
  assert.deepEqual(nav.trackedQuaternion(), camera.quaternion.toArray());
  // Keys and touches belong to the head while tracking.
  canvas.dispatchEvent(Object.assign(new Event('keydown'), {code: 'KeyW', key: 'w'}));
  nav.move('forward', true);
  assert.equal(nav.state().mode, 'tracked');
  // A resized canvas re-derives the vertical field from the same diagonal.
  camera.aspect = 16 / 9; nav.tick(1000); nav.tick(1016);
  near(camera.fov, verticalFov(58, 16 / 9));
});

test('ending tracking restores the operator camera field and re-levels orbit', () => {
  const {nav, camera, controls} = navigator();
  nav.setTrackedPose({position: [0, 1.7, 2], orientation: new THREE.Quaternion().setFromEuler(new THREE.Euler(0, 0, .4)).toArray(), 'diagonal-fov': 58});
  nav.setTrackedPose(null);
  assert.equal(nav.state().mode, 'orbit');
  assert.equal(nav.trackedQuaternion(), null);
  near(camera.fov, 49);
  assert.deepEqual(camera.up.toArray(), [0, 1, 0]);
  assert.ok(controls.updates > 0);
  // Picking a Studio camera mode also ends tracking.
  nav.setTrackedPose({position: [0, 1.7, 2], orientation: [0, 0, 0, 1]});
  nav.setMode('walk');
  assert.equal(nav.state().mode, 'walk'); near(camera.fov, 49);
});
