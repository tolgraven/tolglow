import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync, readFileSync} from 'node:fs';
import {mkdir, writeFile} from 'node:fs/promises';
import {createServer} from 'node:http';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const target = 'fixture-1';
const origin = [0, 0, 0];
const placed = [1, 3, -2];
const media = process.env.ROOM_TEST_MEDIA;
const html = `<!doctype html><meta charset="utf-8"><link rel="icon" href="data:,">
<style>
body { margin: 12px; background: #10141d; color: #e0e6f4; font: 14px system-ui; }
button { margin-bottom: 8px; }
canvas { display: block; width: 432px; height: 243px; background: #090b10; }
output { display: block; margin-top: 6px; }
</style>
<button aria-controls="room">Toggle Room</button>
<section id="room" hidden><canvas aria-label="Room preview"></canvas><output></output></section>`;

function snapshot(frame, {level, count = 1, position, aimDown = false}) {
  const fixtures = Array.from({length: count}, (_, i) => ({
    id: 'fixture-' + (i + 1), universe: 1, address: 2 * i + 1,
    channels: {dimmer: {offset: 1, 'fine-offset': 2}},
    ...(i > 0 ? {position: [-5 + (i - 1) % 8 * 1.4, 3.8, -4 + Math.floor((i - 1) / 8) * 1.4]} :
      position === undefined ? {} : {position}),
  }));
  const values = Object.fromEntries(fixtures.map((fixture, i) => {
    const dimmer = i === 0 ? level : .6;
    return [fixture.id, {'emitted-color': [dimmer, dimmer, dimmer], intensity: dimmer,
      ...(i > 0 || aimDown ? {direction: [0, -1, 0]} : {})}];
  }));
  return {'show-id': 'room-regression', epoch: 1, revision: 1, 'frame-number': frame, 'time-ms': 25 * frame,
    rig: {room: {width: 12, height: 5, depth: 10}, fixtures}, output: {values}};
}

async function start(page, url, worker, quality) {
  await page.goto(url);
  await page.bringToFront();
  await page.evaluate(async ({worker, quality}) => {
    const {RoomPreview} = await import('/studio/preview.js');
    const room = document.querySelector('#room');
    const canvas = room.querySelector('canvas'), output = room.querySelector('output');
    const activity = [];
    canvas.addEventListener('tolglow-preview-activity', event => activity.push(event.detail));
    document.querySelector('button').onclick = () => {room.hidden = !room.hidden;};
    const engine = new RoomPreview(canvas, output, {worker});
    const probe = window.roomProbe = {engine, activity, canvas, output, frame: null};
    engine.observedFrame = (_canvas, show, epoch, frame) => {probe.frame = {show, epoch, frame};};
    engine.setQuality(quality);
    engine.setFog(.24);
    engine.setWorkLight(.05);
    engine.setFilm({grain: 0});
  }, {worker, quality});
}

async function toggleRoom(page, visible) {
  await page.getByRole('button', {name: 'Toggle Room'}).click();
  await page.waitForFunction(value => window.roomProbe.engine.visible === value, visible);
}

async function update(page, frame, fixture) {
  await page.evaluate(value => window.roomProbe.engine.update(value), snapshot(frame, fixture));
}

async function inspect(page, frame, stage) {
  await page.waitForFunction(frame => {
    const {engine, frame: presented} = window.roomProbe;
    const t = engine.getTelemetry();
    return t.failed || (t.ready && t.frameNumber === frame && presented?.frame === frame);
  }, frame, {timeout: 30000});
  const data = await page.evaluate(id => {
    const {engine, activity, canvas, output, frame} = window.roomProbe;
    const t = engine.getTelemetry(), entry = engine.fixtures?.find(fixture => fixture.id === id);
    return {
      frame, status: output.textContent, activity,
      thread: t.thread || 'main', failure: t.failed, renderer: t.renderer, device: t.deviceRenderer,
      quality: t.quality, frames: t.frames, activeLights: t.activeLights, lightIds: t.lightIds,
      meshes: t.visibleFixtures, fixtureCount: t.fixtureCount, lightCap: t.lightCap, lightLod: t.lightLod,
      raster: t.pixels, canvas: [canvas.width, canvas.height], builds: t.lightPoolBuilds,
      root: entry?.root.position.toArray() ?? null, optical: entry?.beam?.optics.optical.toArray() ?? null,
      meshless: engine.beamOnly?.some(fixture => fixture.id === id),
      originBeam: engine.fakedEntries?.some(beam => beam.position.every(v => v === 0) && beam.color.some(v => v > 0)),
    };
  }, target);
  if (media) {
    await writeFile(join(media, stage + '.json'), JSON.stringify(data, null, 2) + '\n');
    if (data.failure) await page.locator('#room').screenshot({path: join(media, stage + '.png')});
    else await page.locator('canvas').screenshot({path: join(media, stage + '.png')});
  }
  assert.equal(data.failure, null, `${stage}: ${data.status}`);
  assert.deepEqual(data.frame, {show: 'room-regression', epoch: 1, frame});
  assert.ok(data.frames > 0);
  assert.deepEqual(data.canvas, [432, 243]);
  assert.ok(data.raster.every((axis, i) => axis > 0 && axis <= data.canvas[i]));
  return data;
}

async function updateWhileHidden(page, expectedFrame, nextFrame, fixture) {
  await toggleRoom(page, false);
  await update(page, nextFrame, fixture);
  const hidden = await page.evaluate(async () => {
    const {engine, frame} = window.roomProbe;
    return {visible: engine.visible, frame: frame?.frame, drew: await engine.draw()};
  });
  assert.equal(hidden.visible, false);
  assert.equal(hidden.frame, expectedFrame);
  assert.equal(hidden.drew, false);
  await toggleRoom(page, true);
}

test('Room resumes committed dimmer output from the production preview bundles', {timeout: 150000}, async t => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Set CHROMIUM_PATH for the WebGL scene test');
  if (media) await mkdir(media, {recursive: true});
  const assets = new Map(['preview.js', 'preview-worker.js'].map(asset => [
    '/studio/' + asset, readFileSync(new URL('../../../resources/studio/' + asset, import.meta.url)),
  ]));
  const server = createServer((request, response) => {
    if (request.url === '/') response.writeHead(200, {'Content-Type': 'text/html'}).end(html);
    else if (assets.has(request.url)) response.writeHead(200, {'Content-Type': 'text/javascript'}).end(assets.get(request.url));
    else response.writeHead(404).end();
  });
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  const url = 'http://127.0.0.1:' + server.address().port;
  let browser;
  try {
    browser = await chromium.launch({executablePath, args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
    async function run(worker, quality, scenario) {
      const page = await browser.newPage({viewport: {width: 480, height: 330}, reducedMotion: 'reduce', deviceScaleFactor: 1});
      const errors = [];
      page.on('pageerror', error => errors.push(error.message));
      page.on('console', message => {if (message.type() === 'error') errors.push(message.text());});
      try {
        await start(page, url, worker, quality);
        await scenario(page);
        assert.deepEqual(errors, []);
      } finally {
        await page.evaluate(() => window.roomProbe?.engine.dispose()).catch(() => {});
        await page.close();
      }
    }

    await t.test('Desktop worker presents a lit unplaced dimmer after Room becomes visible again', async () => {
      await run(true, 'desktop', async page => {
        await update(page, 1, {level: 0});
        await toggleRoom(page, true);
        const dark = await inspect(page, 1, 'desktop-dark');
        assert.equal(dark.thread, 'worker');
        assert.equal(dark.quality, 'desktop');
        assert.equal(dark.activeLights, 0);

        await updateWhileHidden(page, 1, 2, {level: .25});
        const lit = await inspect(page, 2, 'desktop-unplaced');
        assert.equal(lit.thread, 'worker');
        assert.equal(lit.meshes, 1);
        assert.deepEqual(lit.lightIds, [target]);
        assert.deepEqual(lit.activity, [true, false, true]);
        assert.ok(lit.frames > dark.frames);

        await update(page, 3, {level: .25, position: placed, aimDown: true});
        const explicit = await inspect(page, 3, 'desktop-placed');
        assert.equal(explicit.activeLights, 1);
        assert.equal(explicit.builds, lit.builds);

        await updateWhileHidden(page, 3, 4, {level: .25, position: null});
        const resumed = await inspect(page, 4, 'desktop-null');
        assert.deepEqual(resumed.activity, [true, false, true, false, true]);
        assert.deepEqual(resumed.lightIds, [target]);
        assert.ok(resumed.frames > explicit.frames);

        await update(page, 5, {level: 0});
        const blackout = await inspect(page, 5, 'desktop-blackout');
        assert.equal(blackout.activeLights, 0);
        assert.equal(blackout.lightLod.fakedBeams, 0);
      });
    });

    await t.test('Low renders the dimmer with and without a mesh at the 32-fixture cap', async () => {
      await run(false, 'low', async page => {
        await update(page, 1, {level: .25, count: 33});
        await toggleRoom(page, true);
        const meshless = await inspect(page, 1, 'low-meshless');
        assert.equal(meshless.quality, 'low');
        assert.equal(meshless.meshes, 32);
        assert.equal(meshless.fixtureCount, 33);
        assert.equal(meshless.lightCap, 4);
        assert.equal(meshless.activeLights, 33);
        assert.ok(meshless.lightIds.includes(target));
        assert.equal(meshless.meshless, true);
        assert.equal(meshless.root, null);
        assert.equal(meshless.originBeam, true);

        await updateWhileHidden(page, 1, 2, {level: .25, count: 32});
        const meshed = await inspect(page, 2, 'low-meshed');
        assert.equal(meshed.meshes, 32);
        assert.equal(meshed.fixtureCount, 32);
        assert.equal(meshed.activeLights, 32);
        assert.equal(meshed.meshless, false);
        assert.deepEqual(meshed.root, origin);
        assert.deepEqual(meshed.optical, origin);

        await update(page, 3, {level: .25, count: 32, position: placed, aimDown: true});
        const explicit = await inspect(page, 3, 'low-placed');
        assert.deepEqual(explicit.root, placed);
        assert.deepEqual(explicit.optical, placed);
        assert.equal(explicit.activeLights, 32);
        assert.equal(explicit.builds, meshed.builds);
      });
    });
  } finally {
    await browser?.close();
    await new Promise(resolve => server.close(resolve));
  }
});
