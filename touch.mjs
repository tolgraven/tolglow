import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { createRequire } from 'node:module';
import { existsSync } from 'node:fs';
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { join, resolve } from 'node:path';
import { setTimeout as pause } from 'node:timers/promises';
import { pathToFileURL } from 'node:url';

const [origin, output] = process.argv.slice(2);
const requireFromApp = createRequire(resolve('package.json'));
const playwrightModule = process.env.PLAYWRIGHT_MODULE || requireFromApp.resolve('playwright-core');
const playwright = await import(pathToFileURL(playwrightModule));
const { chromium } = playwright.default || playwright;
const steps = [['1 bar', 4], ['2 bars', 8], ['4 bars', 16], ['8 bars', 32],
  ['16 bars', 64], ['32 bars', 128], ['16 phrases', 256], ['32 phrases', 512],
  ['64 phrases', 1024], ['128 phrases', 2048], ['256 phrases', 4096]];
const initial = 3;
const snapshot = await (await fetch(`${origin}/api/state`, { headers: { Accept: 'application/json' } })).json();
assert.equal(snapshot.status.output.type, 'preview');
await mkdir(output, { recursive: true });
const executablePath = process.env.CHROMIUM_PATH ||
  (existsSync('/usr/bin/chromium') ? '/usr/bin/chromium' : chromium.executablePath());
const browser = await chromium.launch({ executablePath,
  args: ['--disable-dev-shm-usage', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
const results = { assets: {} };
for (const asset of ['js/main.js', 'timeline.css']) {
  const expected = createHash('sha256').update(await readFile(`resources/studio/${asset}`)).digest('hex');
  const response = await fetch(`${origin}/studio/${asset}`);
  assert.equal(response.status, 200);
  const served = createHash('sha256').update(Buffer.from(await response.arrayBuffer())).digest('hex');
  assert.equal(served, expected);
  results.assets[asset] = served;
}

async function until(predicate, description) {
  const deadline = Date.now() + 15000;
  while (Date.now() < deadline) {
    if (await predicate()) return;
    await pause(40);
  }
  throw new Error(description);
}

async function narrow(width) {
  const page = await browser.newPage({ viewport: { width, height: 844 }, isMobile: true, hasTouch: true });
  const record = {steps:[], errors:[], websocket:[]};
  const wire = record.websocket;
  results[width] = record;
  let connection = null;
  let blocked = false;
  let socketId = 0;
  page.on('pageerror', error => record.errors.push(error.message));
  await page.routeWebSocket(/\/api\/state\/stream(?:\?|$)/, socket => {
    const id = ++socketId;
    if (blocked) {
      wire.push({ id, event: 'reconnect withheld' });
      socket.close({ code: 1001, reason: 'exercise offline re-entry' });
      return;
    }
    const server = socket.connectToServer();
    connection = { id, socket, server };
    wire.push({ id, event: 'connected' });
    socket.onMessage(message => {
      if (typeof message === 'string' && message.includes('~:queries')) {
        wire.push({ id, event: 'query', timeline: message.includes('timeline/view'), request: message });
      }
      server.send(message);
    });
    server.onMessage(message => socket.send(message));
  });
  try {
    await page.goto(origin + '/perform', { waitUntil: 'domcontentloaded' });
    await page.locator('#connection-dot.connected').waitFor({ state: 'attached' });
    const panel = page.getByRole('region', {name:'Musical timeline'});
    await panel.scrollIntoViewIfNeeded();
    const closer = panel.getByRole('button', {name:/^Zoom in/});
    const wider = panel.getByRole('button', {name:/^Zoom out/});
    record.names = [await closer.getAttribute('aria-label'), await wider.getAttribute('aria-label')];
    const scale = async (index, log = true) => {
      const [label, beats] = steps[index];
      await page.waitForFunction(({label, beats}) => {
        const panel = document.getElementById('timeline-panel');
        const viewport = panel?.querySelector('.timeline-viewport');
        const layer = panel?.querySelector('.timeline-grid .timeline-layer');
        return viewport && layer && panel.querySelector('.timeline-zoom').textContent === '±' + label &&
          Math.abs(Number(layer.dataset.ppb) * 2 * beats - viewport.clientWidth) <= 1;
      }, {label, beats}, {timeout: 15000});
      const measured = await panel.evaluate(panel => {
        const viewport = panel.querySelector('.timeline-viewport').getBoundingClientRect();
        const now = panel.querySelector('.timeline-now').getBoundingClientRect();
        const label = panel.querySelector('.timeline-zoom');
        const bounds = node => {
          const box = node.getBoundingClientRect();
          const seen = document.elementFromPoint(box.x + box.width / 2, box.y + box.height / 2);
          return { width: box.width, height: box.height,
            within: box.left >= 0 && box.right <= document.documentElement.clientWidth,
            hittable: node.contains(seen), disabled: node.disabled };
        };
        return { width: document.documentElement.clientWidth, panelOverflow: panel.scrollWidth - panel.clientWidth,
          pageOverflow: document.documentElement.scrollWidth - document.documentElement.clientWidth,
          label: label.textContent, labelOverflow: label.scrollWidth - label.clientWidth,
          end: viewport.x + viewport.width,
          centered: Math.abs(now.x - (viewport.x + viewport.width / 2)),
          controls: [...panel.querySelectorAll('.timeline-tools .icon-button')].map(bounds),
          ruler: panel.querySelectorAll('.timeline-grid .timeline-tick').length };
      });
      if (log) record.steps.push(measured);
      assert.equal(measured.width, width);
      assert.ok(measured.panelOverflow <= 0 && measured.pageOverflow <= 0 && measured.labelOverflow <= 0,
        JSON.stringify(measured));
      assert.ok(measured.centered <= 1.5 && measured.ruler > 0);
      assert.ok(measured.controls.every(control => control.width >= 44 && control.height >= 44 && control.within),
        JSON.stringify(measured));
      assert.equal(measured.controls[0].disabled, index === 0);
      assert.equal(measured.controls[1].disabled, index === steps.length - 1);
      return measured;
    };
    const sample = () => panel.evaluate(panel => {
      const layer = panel.querySelector('.timeline-grid .timeline-layer');
      const matrix = layer?.style.transform;
      const view = panel.querySelector('.timeline-viewport');
      return { readout: panel.querySelector('.timeline-readout')?.textContent,
        label: panel.querySelector('.timeline-zoom')?.textContent,
        status: panel.querySelector('.timeline-status-full')?.textContent,
        playing: /\bstopped\b/.test(panel.querySelector('.timeline-readout')?.textContent || '') === false,
        rulerX: matrix ? new DOMMatrix(matrix).m41 : null,
        span: view && layer ? view.clientWidth / (2 * Number(layer.dataset.ppb)) : null };
    });
    await scale(initial);
    await until(async () => (await sample()).playing, 'owner timeline must play');
    if (!process.env.TIMELINE_TOUCH_FOLLOW_ONLY) {
      for (let i = initial + 1; i < steps.length; i++) {
        await wider.tap();
        await scale(i);
      }
      await panel.screenshot({path:join(output, `${width}-widest.png`), animations:'disabled'});
      for (let i = steps.length - 2; i >= 0; i--) {
        await closer.tap();
        await scale(i);
      }
      await panel.screenshot({path:join(output, `${width}-closest.png`), animations:'disabled'});
      for (let i = 1; i <= initial; i++) {
        await wider.tap();
        await scale(i);
      }
    }

    if (width === 320) {
      const selected = 9;
      for (let i = initial + 1; i <= selected; i++) {
        await wider.tap();
        await scale(i, false);
      }
      await page.setViewportSize({width, height:568});
      const before = await sample();
      await page.getByRole('button', {name:'All 64 slots', exact:true}).tap();
      await page.getByRole('button', {name:'Compact grid', exact:true}).waitFor();
      await page.waitForFunction(() => {
        window.scrollTo({top:document.scrollingElement.scrollHeight, behavior:'instant'});
        return document.getElementById('timeline-panel').getBoundingClientRect().bottom <= 0;
      }, null, {timeout:10000});
      record.suspendGeometry = await panel.evaluate(panel => ({bottom:panel.getBoundingClientRect().bottom,
        windowHeight:innerHeight, scrollY, documentHeight:document.scrollingElement.scrollHeight}));
      await until(() => wire.filter(item => item.event === 'query').at(-1)?.timeline === false,
        'the offscreen timeline releases its query');
      const hidden = await sample();
      const old = connection;
      blocked = true;
      old.socket.close({code:1001, reason:'force a captured reconnect'});
      old.server.close({code:1001, reason:'force a captured reconnect'});
      await until(() => wire.some(item => item.event === 'reconnect withheld'), 'the client must attempt to reconnect');
      await panel.scrollIntoViewIfNeeded();
      await until(async () => /(previous sample|behind|disconnected)/.test((await sample()).status || ''),
        'the earlier projection must be identified when the operator returns before reconnect');
      const earlier = await sample();
      await pause(350);
      const held = await sample();
      await pause(350);
      const settled = await sample();
      assert.equal(earlier.label, before.label, 'keep the chosen phrase zoom while disconnected');
      assert.equal(held.span, earlier.span, 'retain the previous scale while disconnected');
      assert.equal(settled.rulerX, held.rulerX, 'the playhead stops after its last committed interpolation');
      await panel.screenshot({path:join(output, `${width}-earlier-sample.png`), animations:'disabled'});
      blocked = false;
      await until(() => wire.some(item => item.id > old.id && item.event === 'query' && item.timeline && item.request.includes('128')),
        'the reconnected stream should request the selected phrase zoom');
      await until(async () => { const current = await sample(); return !current.status && current.readout !== held.readout; },
        'fresh owner data must advance the retained timeline after reconnection');
      const returned = await sample();
      await scale(selected, false);
      assert.equal(returned.label, before.label);
      assert.notEqual(returned.rulerX, hidden.rulerX);
      await panel.screenshot({path:join(output, `${width}-reconnected.png`), animations:'disabled'});
      record.follow = {before, hidden, earlier, held, settled, returned};
    }
    if (width === 390) {
      await panel.scrollIntoViewIfNeeded();
      await panel.screenshot({path:join(output, `${width}-visible-connected.png`), animations:'disabled'});
      const before = await sample();
      const old = connection;
      blocked = true;
      old.socket.close({code:1001, reason:'visible timeline disconnect'});
      old.server.close({code:1001, reason:'visible timeline disconnect'});
      await page.locator('#connection-dot.connected').waitFor({state:'detached', timeout:10000});
      await until(() => wire.some(item => item.event === 'reconnect withheld'), 'the visible client attempts to reconnect');
      if (process.env.TIMELINE_EXPECT_RECONNECT_STATUS)
        await until(async () => /previous sample/.test((await sample()).status || ''),
          'the disconnected timeline labels its retained sample');
      await pause(350);
      // The final committed interpolation can finish while Chromium is repainting.
      await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
      const offline = await sample();
      await pause(350);
      const held = await sample();
      assert.equal(offline.label, before.label);
      assert.equal(held.rulerX, offline.rulerX);
      if (process.env.TIMELINE_EXPECT_RECONNECT_STATUS)
        assert.match(held.status || '', /previous sample/, 'the disconnected timeline labels its retained sample');
      await panel.screenshot({path:join(output, `${width}-visible-offline.png`), animations:'disabled'});
      blocked = false;
      await until(() => wire.some(item => item.id > old.id && item.event === 'query' && item.timeline),
        'the visible reconnected stream should request the selected timeline');
      await until(async () => { const current = await sample(); return !current.status && current.readout !== held.readout; },
        'the visible timeline resumes from fresh owner data');
      const returned = await sample();
      await scale(initial, false);
      await panel.screenshot({path:join(output, `${width}-visible-reconnected.png`), animations:'disabled'});
      record.visibleReconnect = {before, offline, held, returned};
    }
    assert.deepEqual(record.errors, []);
  } catch (error) {
    record.error = error.stack;
    await page.screenshot({path:join(output, `${width}-failed.png`), timeout:5000}).catch(() => undefined);
    throw error;
  } finally {
    await writeFile(join(output, 'results.json'), JSON.stringify(results, null, 2));
    await page.close();
  }
}

try {
  const failures = [];
  const widths = process.env.TIMELINE_TOUCH_WIDTH ? [Number(process.env.TIMELINE_TOUCH_WIDTH)] : [320, 390];
  for (const width of widths) {
    try { await narrow(width); }
    catch (error) { failures.push(error); }
  }
  console.log(JSON.stringify(Object.fromEntries(Object.entries(results).filter(([field]) => field !== 'assets').map(([width, row]) => [width,
    {names:row.names, steps:row.steps.length, distinctZooms:new Set(row.steps.map(step => step.label)).size,
      closest:row.steps.find(step => step.label === '±1 bar'), widest:row.steps.find(step => step.label === '±256 phrases'),
      follow:row.follow, visibleReconnect:row.visibleReconnect, errors:row.errors}])), null, 2));
  if (failures.length) throw new AggregateError(failures, 'Timeline touch qualification failed');
} finally {
  await browser.close();
}
