import {strict as assert} from 'node:assert';
import {test} from 'node:test';
import {PushScene} from '../../../js/preview/push-scene.js';

function passiveScene() {
  let releases = 0;
  const engine = {
    visible: true,
    snapshot: {output: {values: {fixture: 1}}},
    changeActivity(active) {this.visible = active;},
    dispose() {releases++;},
  };
  const scene = Object.assign(Object.create(PushScene.prototype), {
    engine, lastFrame: 10, canvas: {isConnected: false},
  });
  return {scene, engine, releases: () => releases};
}

test('palette updates do not extend the first parking timer', t => {
  t.mock.timers.enable({apis: ['setTimeout']});
  const {scene, engine, releases} = passiveScene();
  assert.equal(scene.suspend(() => scene.dispose()), true);
  assert.equal(engine.visible, false);
  assert.equal(engine.snapshot, null);
  assert.equal(scene.lastFrame, undefined);
  assert.equal(scene.update({}), false);

  t.mock.timers.tick(15_000);
  assert.equal(scene.suspend(() => assert.fail('palette update replaced the timer')), true);
  assert.equal(releases(), 0);
  t.mock.timers.tick(15_000);
  assert.equal(releases(), 1);
  assert.equal(scene.engine, null);
});

test('returning Room cancels the timer and a late return cannot reuse the scene', t => {
  t.mock.timers.enable({apis: ['setTimeout']});
  let now = 0;
  t.mock.method(performance, 'now', () => now);

  const warm = passiveScene();
  warm.scene.suspend(() => warm.scene.dispose());
  now = 29_999;
  assert.equal(warm.scene.resume(), true);
  assert.equal(warm.engine.visible, false, 'resume waits for a fresh capture to wake the renderer');
  t.mock.timers.tick(30_000);
  assert.equal(warm.releases(), 0);

  const late = passiveScene();
  late.scene.suspend(() => late.scene.dispose());
  now += 30_000;
  assert.equal(late.scene.resume(), false);
  late.scene.dispose();
  t.mock.timers.tick(30_000);
  assert.equal(late.releases(), 1);
});
