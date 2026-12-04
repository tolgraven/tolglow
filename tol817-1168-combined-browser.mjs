import assert from 'node:assert/strict';
import { existsSync } from 'node:fs';
import { copyFile, mkdir, readFile, writeFile } from 'node:fs/promises';
import { createRequire } from 'node:module';
import { join } from 'node:path';
import { setTimeout as pause } from 'node:timers/promises';

const require = createRequire(join(process.cwd(), 'package.json'));
const { chromium } = require('playwright-core');
const transit = require('transit-js');
const reader = transit.reader('json');
const [control, output] = process.argv.slice(2);
assert(control && output, 'Pass the rehearsal control directory and artifact directory');
await mkdir(output, { recursive: true });
await copyFile(join(process.cwd(), 'resources/studio/js/main.js'), join(output, 'release-main.js'));

async function waitFor(check, label, timeout = 15000) {
  const deadline = Date.now() + timeout;
  while (Date.now() < deadline) {
    const result = await check();
    if (result) return result;
    await pause(50);
  }
  throw new Error(`Timed out waiting for ${label}`);
}

async function controlFile(name) {
  return waitFor(async () => {
    const data = await readFile(join(control, name), 'utf8').catch(error => {
      if (error.code === 'ENOENT') return null;
      throw error;
    });
    return data?.trim();
  }, name);
}

async function controlJSON(name) {
  return JSON.parse(await controlFile(name));
}

async function mark(name) {
  await writeFile(join(control, name), '');
}

async function audit(name) {
  await mark('audit-' + name);
  return controlJSON('bridge-' + name + '.json');
}

function plainTransit(value) {
  if (transit.isMap(value)) {
    return Object.fromEntries(Array.from(value.entries(), ([key, entry]) =>
      [transit.isKeyword(key) ? key.name() : String(key), plainTransit(entry)]));
  }
  if (transit.isKeyword(value)) return value.name();
  if (Array.isArray(value)) return value.map(plainTransit);
  return value;
}

function decode(raw, type) {
  return type?.includes('transit') ? plainTransit(reader.read(raw)) : JSON.parse(raw);
}

async function action(page, button, path, status) {
  const requestAndReply = page.waitForResponse(response =>
    new URL(response.url()).pathname === path && response.request().method() === 'POST');
  await button.click();
  const reply = await requestAndReply;
  const request = reply.request();
  const body = decode(await reply.text(), reply.headers()['content-type']);
  assert.equal(reply.status(), status, JSON.stringify(body));
  return { status: reply.status(), body, input: decode(request.postData(), request.headers()['content-type']) };
}

async function captureStatus(page, base) {
  const result = await page.request.get(base + '/api/capture', { headers: { Accept: 'application/json' } });
  assert.equal(result.status(), 200);
  return result.json();
}

function locatorFor(page) {
  return page.locator('section[aria-label="Capture"]');
}

async function displayedTake(panel, base) {
  const href = await panel.locator('#capture-download').getAttribute('href');
  return { href, id: new URL(href, base).searchParams.get('take') };
}

async function awaitDisplayedTake(page, id) {
  await page.waitForFunction(expected =>
    new URL(document.querySelector('#capture-download')?.href ?? location.href).searchParams.get('take') === expected,
  id);
}

const port = await controlFile('port');
assert(/^\d+$/.test(port), 'Expected a loopback port number');
const base = 'http://127.0.0.1:' + port;
const executablePath = process.env.CHROME_BIN ?? process.env.CHROMIUM_PATH ??
  (existsSync('/usr/bin/chromium') ? '/usr/bin/chromium' : '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome');
const report = { pageErrors: [] };
let browser;
let page;

try {
  browser = await chromium.launch({ executablePath, args: ['--disable-dev-shm-usage'] });
  page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
  page.on('pageerror', error => report.pageErrors.push(error.message));

  // Delay only state delivery to this tab. Keep HTTP and the JVM owner running.
  let hold = false;
  let streams = 0;
  const withheld = [];
  await page.routeWebSocket(url => url.pathname === '/api/state/stream', client => {
    streams++;
    const server = client.connectToServer();
    server.onMessage(message => {
      if (hold) withheld.push({ client, message });
      else client.send(message);
    });
  });

  await page.goto(base + '/connections', { waitUntil: 'domcontentloaded' });
  const panel = locatorFor(page);
  const send = panel.locator('#capture-send-take');
  const setup = panel.locator('#capture-setup');
  const status = panel.locator('#capture-live-status');
  await waitFor(() => setup.isEnabled(), 'capture track setup button');
  await action(page, setup, '/api/capture/setup', 200);
  await status.filter({ hasText: /playback returns to the show/ }).waitFor();
  await waitFor(() => send.isEnabled(), 'saved take Send button');
  await waitFor(() => streams > 0, 'state stream');
  const first = await controlJSON('first.json');
  await awaitDisplayedTake(page, first.downloadId);
  const firstSummary = await panel.getByText(/^Capture 1 ·/).innerText();
  assert.match(firstSummary, /1 activation of red/);
  const firstLink = await displayedTake(panel, base);
  assert.equal(firstLink.id, first.downloadId);
  report.first = { ...first, summary: firstSummary };
  const baseline = await audit('before');
  assert(baseline.operations.includes('inspect-set'));
  assert.deepEqual(baseline.clips, []);
  assert.equal(baseline.selected, null);

  hold = true;
  await mark('another');
  const second = await controlJSON('second.json');
  assert.equal(second.captureId, first.captureId + 1);
  assert.notEqual(first.downloadId, second.downloadId);
  assert.notDeepEqual(first.notes, second.notes);
  assert.equal((await captureStatus(page, base)).last['download-id'], second.downloadId);
  await waitFor(() => withheld.length > 0, 'a withheld live state-stream frame');
  assert.equal((await displayedTake(panel, base)).id, first.downloadId);
  assert.equal(await panel.getByText(/^Capture 1 ·/).count(), 1);

  const stale = await action(page, send, '/api/capture/send', 409);
  assert.equal(stale.input['capture?'], false);
  assert.equal(stale.input['download-id'], first.downloadId);
  assert.equal(stale.body.details.code, 'capture-superseded');
  assert.equal(stale.body.message, 'The displayed capture is no longer available');
  await panel.getByText('The displayed capture is no longer available', { exact: true }).waitFor();
  assert.equal((await displayedTake(panel, base)).id, first.downloadId);
  const staleBridge = await audit('stale');
  assert.deepEqual(staleBridge, baseline, 'Stale send must leave the fake Live bridge untouched');
  const staleDownload = await page.request.get(base + firstLink.href);
  assert.equal(staleDownload.status(), 409);
  assert.match(await staleDownload.text(), /no longer available/);
  await panel.screenshot({ path: join(output, 'capture-stale-visible-take.png') });
  report.stale = { ...stale, downloadStatus: staleDownload.status(), bridge: staleBridge, withheldFrames: withheld.length };

  hold = false;
  for (const { client, message } of withheld) client.send(message);
  withheld.length = 0;
  await awaitDisplayedTake(page, second.downloadId);
  const currentSummary = await panel.getByText(/^Capture 2 ·/).innerText();
  assert.match(currentSummary, /1 activation of blue/);
  const downloadEvent = page.waitForEvent('download');
  await panel.locator('#capture-download').click();
  const download = await downloadEvent;
  assert.equal(download.suggestedFilename(), 'tolglow-capture-2.mid');
  const bytes = await readFile(await download.path());
  assert.deepEqual(bytes, await readFile(join(control, 'repl.mid')));

  const current = await action(page, send, '/api/capture/send', 200);
  assert.equal(current.input['capture?'], false);
  assert.equal(current.input['download-id'], second.downloadId);
  assert.equal(current.input['runtime-id'], stale.input['runtime-id']);
  assert.equal(current.input['expected-epoch'], stale.input['expected-epoch']);
  assert.equal(current.body['capture-id'], second.captureId);
  assert.equal(current.body['download-id'], second.downloadId);
  await status.filter({ hasText: /last send wrote 1 clip · clip open in Live/ }).waitFor();
  assert.equal(await panel.getByText('The displayed capture is no longer available', { exact: true }).count(), 0);
  const after = await captureStatus(page, base);
  assert.equal(after.last['capture-id'], second.captureId);
  assert.equal(after.last['download-id'], second.downloadId);
  assert.equal(after.live.sent['capture-id'], second.captureId);
  assert.equal(after.live.sent.clips.length, 1);
  const currentBridge = await audit('current');
  assert.equal(currentBridge.clips.length, 1);
  const written = currentBridge.clips[0];
  assert.equal(written.id, after.live.sent.clips[0]['clip-id']);
  assert.deepEqual(written.notes, second.notes);
  assert.notDeepEqual(written.notes, first.notes);
  const sendOps = currentBridge.operations.slice(baseline.operations.length);
  assert.equal(sendOps.filter(op => op === 'write-clip').length, 1);
  assert.equal(sendOps.filter(op => op === 'show-clip').length, 1);
  assert(!sendOps.includes('extend-clip'));
  const focus = panel.locator('#capture-focus');
  await action(page, focus, '/api/capture/focus', 200);
  const focusBridge = await audit('focus');
  assert.deepEqual(focusBridge.clips, currentBridge.clips);
  assert.deepEqual(focusBridge.selected, currentBridge.selected);
  const focusOps = focusBridge.operations.slice(currentBridge.operations.length);
  assert.equal(focusOps.filter(op => op === 'show-clip').length, 1);
  assert(!focusOps.includes('write-clip'));
  assert.equal(currentBridge.selected, written.id, 'Sending the saved take should focus the new clip in Live');
  await panel.screenshot({ path: join(output, 'capture-current-saved-take.png') });
  report.current = { ...current, fixture: second, summary: currentSummary, status: after, bridge: currentBridge, sendOps, focusOps,
    download: { filename: download.suggestedFilename(), bytes: bytes.length, matchesRepl: true } };

  const phone = await browser.newPage({ viewport: { width: 390, height: 844 }, isMobile: true, deviceScaleFactor: 1, hasTouch: true });
  phone.on('pageerror', error => report.pageErrors.push(error.message));
  await phone.goto(base + '/connections', { waitUntil: 'domcontentloaded' });
  await awaitDisplayedTake(phone, second.downloadId);
  const phonePanel = locatorFor(phone);
  await phonePanel.locator('#capture-live-status').filter({ hasText: /last send wrote 1 clip · clip open in Live/ }).waitFor();
  const layout = await phone.evaluate(() => {
    const panel = document.querySelector('section[aria-label="Capture"]');
    const rect = panel.getBoundingClientRect();
    return { viewport: document.documentElement.clientWidth, document: document.documentElement.scrollWidth,
      panelRight: rect.right, panelWidth: panel.clientWidth, panelContentWidth: panel.scrollWidth };
  });
  assert.equal(layout.viewport, 390);
  assert(layout.panelRight <= layout.viewport + 1);
  assert(layout.panelContentWidth <= layout.panelWidth + 1);
  assert(layout.document <= layout.viewport + 1);
  await phonePanel.screenshot({ path: join(output, 'capture-reload-phone-390.png') });
  report.phone = layout;
  assert.deepEqual(report.pageErrors, []);
  report.passed = true;
} catch (error) {
  report.passed = false;
  report.error = error.stack;
  if (page) await page.screenshot({ path: join(output, 'capture-browser-error.png'), timeout: 2000 }).catch(() => {});
  process.exitCode = 1;
} finally {
  await writeFile(join(output, 'combined-browser.json'), JSON.stringify(report, null, 2) + '\n');
  console.log(JSON.stringify(report));
  await browser?.close();
}
