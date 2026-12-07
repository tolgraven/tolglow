import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync} from 'node:fs';
import {createServer} from 'node:http';
import {build} from 'esbuild';
import {chromium} from 'playwright-core';

// Host A (#851): the Room worker draws room-look/1 after a completed Room frame.
test('the Room worker returns look views, replaces stale requests and skips while hidden', {timeout: 180000}, async t => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Set CHROMIUM_PATH to exercise the actual worker');
  const bundle = await build({entryPoints: {preview: new URL('../../../js/preview/index.js', import.meta.url).pathname,
    'preview-worker': new URL('../../../js/preview/worker.js', import.meta.url).pathname}, outdir: '/virtual', bundle: true,
    format: 'esm', platform: 'browser', write: false});
  const files = new Map(bundle.outputFiles.map(file => [file.path.split('/').at(-1), file.text]));
  const server = createServer((request, response) => {
    const file = files.get(request.url.slice(1)); response.setHeader('Content-Type', file ? 'text/javascript' : 'text/html');
    response.end(file || `<!doctype html><canvas style="width:360px;height:240px"></canvas><p id="status"></p>
      <script type="module">import {RoomPreview, LookRenderer, lookDigest} from '/preview.js'; Object.assign(window, {RoomPreview, LookRenderer, lookDigest});</script>`);
  });
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  let browser;
  try {
    browser = await chromium.launch({executablePath, headless: true,
      args: ['--no-sandbox', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
    const page = await browser.newPage(), errors = [];
    page.on('pageerror', error => errors.push(error.message));
    page.on('console', message => {if (message.type() === 'error') errors.push(message.text());});
    await page.goto(`http://127.0.0.1:${server.address().port}/`);
    await page.waitForFunction(() => window.RoomPreview);
    const r = await page.evaluate(async () => {
      const fixtures = Array.from({length: 12}, (_, i) => ({id: `head-${i}`, position: [-5 + i * .9, 3.6, -2], channels: {pan: 1, tilt: 2}}));
      const snapshot = {'show-id': 'look-host', epoch: 1, revision: 1, 'frame-number': 5,
        rig: {room: {width: 12, height: 5, depth: 10}, fixtures, trusses: []},
        output: {values: Object.fromEntries(fixtures.map((f, i) => [f.id, {'emitted-color': [.8, .2 + i * .05, .4], direction: [(i - 6) * .1, -1, .3]}]))}};
      const engine = new RoomPreview(document.querySelector('canvas'), document.querySelector('#status'));
      engine.update(snapshot); await engine.whenReady;
      const withTimeout = promise => Promise.race([promise, new Promise(resolve => setTimeout(() => resolve({skipped: 'test-timeout'}), 60000))]);
      // A second request replaces the first.
      const stale = engine.requestLook(), fresh = engine.requestLook({size: [96, 54]});
      const [replaced, views] = await Promise.all([withTimeout(stale), withTimeout(fresh)]);
      // The same frame through host B (a separate renderer on this page).
      const local = new LookRenderer(); const reference = local.render(snapshot); local.dispose();
      const digest = async result => result.views ? Promise.all(result.cameras.map(name => lookDigest(result.views[name]))) : null;
      engine.pause(); await new Promise(resolve => setTimeout(resolve, 500));
      const hidden = await withTimeout(engine.requestLook());
      // Pausing settles a pending request at once.
      engine.resume(); await new Promise(resolve => setTimeout(resolve, 300));
      const pending = engine.requestLook(); engine.pause();
      const pausedWhilePending = (await withTimeout(pending)).skipped;
      let badSize = null; try { await engine.requestLook({size: 96}); } catch (error) { badSize = error.name; }
      const main = await (await import('/preview.js')).SceneRenderer.prototype.requestLook();
      const thread = engine.getTelemetry().thread;
      engine.dispose();
      return {thread, replaced, hidden: hidden.skipped, pausedWhilePending, badSize, main: main.skipped, skipped: views.skipped ?? null, cameras: views.cameras, size: views.size,
        bytes: views.views && Object.values(views.views).map(v => v.length), frame: views.frame,
        roomReadyMs: views.roomReadyMs, roomBudgetMs: views.roomBudgetMs, timing: views.timing,
        hostA: await digest(views), hostB: await digest(reference)};
    });
    t.diagnostic(JSON.stringify({timing: r.timing, roomReadyMs: r.roomReadyMs, roomBudgetMs: r.roomBudgetMs}));
    assert.deepEqual(errors, []);
    assert.equal(r.thread, 'worker');
    assert.deepEqual(r.replaced, {skipped: 'replaced'});
    assert.equal(r.skipped, null);
    assert.deepEqual(r.cameras, ['foh', 'top', 'side']); assert.deepEqual(r.size, [96, 54]);
    assert.deepEqual(r.bytes, [96 * 54 * 4, 96 * 54 * 4, 96 * 54 * 4]); assert.equal(r.frame, 5);
    assert.ok(r.roomReadyMs <= r.roomBudgetMs * 2);
    // Hosts A and B render the same committed frame to the same bytes here.
    assert.deepEqual(r.hostA, r.hostB);
    assert.equal(r.hidden, 'hidden'); assert.equal(r.pausedWhilePending, 'hidden');
    assert.equal(r.badSize, 'RangeError'); assert.equal(r.main, 'main-thread');
  } finally { await browser?.close(); server.close(); }
});
