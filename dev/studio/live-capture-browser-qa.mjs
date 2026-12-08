// Browser check for capture to Live (#671, #680) against tolglow.qa.live-capture-studio.
//
//   $W/bin/repl run tolglow.qa.live-capture-studio 19680 target/live-capture-qa
//   CHROMIUM_PATH=... node dev/studio/live-capture-browser-qa.mjs http://127.0.0.1:19680 target/live-capture-qa
//
// Uses the production Studio build in headless Chrome with the real GPU. It
// opens Connections, requests setup and a send through the host's REPL
// functions and follows both over the state socket. It also checks Send to
// Live and Open clip in Live through the simulated Set, detects a lost
// playback binding, exercises a guarded Capture POST, and writes stills at desktop and phone
// widths plus report.json. Headless desktop Chrome is not evidence for a
// foreground display or iPad Safari.
import assert from 'node:assert/strict';
import {mkdirSync, readFileSync, writeFileSync} from 'node:fs';
import {join, resolve} from 'node:path';
import {chromium} from 'playwright-core';
import transit from 'transit-js';

const [origin = 'http://127.0.0.1:19680', work = 'target/live-capture-qa'] = process.argv.slice(2);
const output = join(work, 'out');
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
mkdirSync(output, {recursive: true});
const report = {origin, startedAt: new Date().toISOString(), checks: {}};
const open = [];
const pass = (name, detail = true) => { report.checks[name] = detail; console.log('ok', name); };
const selected = () => readFileSync(join(work, 'selected.edn'), 'utf8');

async function json(path) {
  const response = await fetch(origin + path, {headers: {Accept: 'application/json'}});
  assert.equal(response.status, 200, path);
  return response.json();
}

async function launch(name, {width, height, scale = 1, touch = false}) {
  const context = await chromium.launchPersistentContext(resolve(work, 'chrome-profile-' + name), {
    executablePath, headless: true,
    args: ['--headless=new', '--use-angle=metal', '--enable-gpu', '--ignore-gpu-blocklist', '--hide-scrollbars'],
    viewport: {width, height}, deviceScaleFactor: scale, hasTouch: touch,
  });
  open.push(context);
  const page = context.pages()[0] || await context.newPage();
  const problems = [];
  page.on('pageerror', error => problems.push(error.message));
  page.on('console', message => { if (message.type() === 'error') problems.push('console: ' + message.text()); });
  return {page, problems};
}

async function capturePanel(page) {
  // Connections rows start closed; open them all for the checks below (ui/row.cljs).
  await page.addInitScript(() => localStorage.setItem('tolglow.rows-open', '{"*":true}'));
  await page.goto(origin + '/connections', {waitUntil: 'domcontentloaded'});
  const panel = page.locator('section[aria-label="Capture"]');
  await panel.waitFor({timeout: 20000});
  await panel.scrollIntoViewIfNeeded();
  return panel;
}

try {
  const before = await json('/api/capture');
  assert.equal(before.live.setup ?? null, null, 'nothing is set up before the browser asks');
  const desktop = await launch('desktop', {width: 1440, height: 1000});
  const captureRequests = [];
  desktop.page.on('request', request => {
    const path = new URL(request.url()).pathname;
    if (path.startsWith('/api/capture')) captureRequests.push([request.method(), path]);
  });
  const panel = await capturePanel(desktop.page);
  await panel.locator('#capture-send:not([disabled])').waitFor({timeout: 15000});
  assert.ok(await panel.locator('#capture-focus').isDisabled());
  await panel.screenshot({path: join(output, 'capture-before-send.png')});

  writeFileSync(join(work, 'repl-setup'), '');
  await panel.locator('#capture-live-status', {hasText: 'playback returns to the show'}).waitFor({timeout: 30000});
  assert.ok(await panel.locator('#capture-focus').isDisabled(), 'setup has not sent a clip');
  writeFileSync(join(work, 'repl-send'), '');
  await panel.locator('#capture-focus:not([disabled])').waitFor({timeout: 30000});
  await panel.locator('#capture-live-status', {hasText: 'clip open in Live'}).waitFor({timeout: 30000});
  const replStatus = await json('/api/capture');
  const replCapture = replStatus.last['capture-id'];
  const replClip = replStatus.live.sent.clips[0]['clip-id'];
  assert.equal(replStatus.live.focus['clip-id'], replClip);
  assert.match(await panel.locator('p[role=status]').first().textContent(), new RegExp(`^Capture ${replCapture} · `));
  assert.ok(await panel.locator('#capture-download').isVisible());
  assert.deepEqual(captureRequests, [], 'the open page followed the state socket without capture HTTP requests');
  pass('The open Capture panel follows REPL setup and send', {capture: replCapture, clip: replClip});
  await panel.screenshot({path: join(output, 'capture-after-repl-send.png')});

  const sendResponse = desktop.page.waitForResponse(response => new URL(response.url()).pathname === '/api/capture/send');
  await panel.locator('#capture-send').click();
  const sentResponse = await sendResponse;
  assert.equal(sentResponse.status(), 200);
  await panel.locator('p[role=status]', {hasText: `Capture ${replCapture + 1} · `}).waitFor({timeout: 30000});
  await panel.locator('#capture-focus:not([disabled])').waitFor({timeout: 15000});
  const status = await json('/api/capture');
  const clip = status.live.sent.clips[0]['clip-id'];
  assert.equal(status.live.setup['ready?'], true);
  assert.equal(status.live.focus.status, 'executed');
  assert.equal(status.live.playback['bound?'], true);
  // The host writes the simulated Set's state every 200 ms.
  for (let i = 0; i < 20 && !selected().includes(`:selected "${clip}"`); i++) await new Promise(r => setTimeout(r, 100));
  assert.match(selected(), new RegExp(`:selected "${clip}"`), 'the simulated Set selected the sent clip');
  const line = await panel.locator('#capture-live-status').textContent();
  const tracks = status.live.setup.tracks.map(t => `${t.name} (ch ${t.channel})`).join(', ');
  assert.equal(line, `Capture tracks ready in Live: ${tracks} · playback returns to the show · last send wrote ${status.live.sent.clips.length} clip${status.live.sent.clips.length === 1 ? '' : 's'} · clip open in Live`);
  const summary = await panel.locator('p[role=status]').first().textContent();
  assert.match(summary, /^Capture \d+ · /, 'the send also shows the capture summary');
  assert.ok(await panel.locator('#capture-download').isVisible(), 'the MIDI download is offered');
  pass('Send to Live ran the host command through the bridge and the panel shows its status', {line, summary, clip,
    setup: status.live.setup, tracks: selected()});
  await panel.screenshot({path: join(output, 'capture-desktop.png')});

  await panel.locator('#capture-focus').click();
  await desktop.page.waitForTimeout(500);
  await panel.locator('#capture-focus:not([disabled])').waitFor({timeout: 15000});
  const refocused = await json('/api/capture');
  assert.equal(refocused.live.focus.status, 'executed');
  assert.equal(refocused.live.focus['clip-id'], clip);
  assert.deepEqual(desktop.problems, []);
  pass('Open clip in Live focuses the sent clip', refocused.live.focus);
  await panel.screenshot({path: join(output, 'capture-after-focus.png')});

  const returnStatus = panel.locator('#capture-live-status', {hasText: 'playback returns to the show'});
  writeFileSync(join(work, 'repl-disconnect'), '');
  await returnStatus.waitFor({state: 'hidden', timeout: 30000});
  assert.equal((await json('/api/capture')).live.playback['bound?'], false);
  writeFileSync(join(work, 'repl-reconnect'), '');
  await returnStatus.waitFor({timeout: 30000});
  assert.equal((await json('/api/capture')).live.playback['bound?'], true);
  assert.deepEqual(captureRequests, [['POST', '/api/capture/send'], ['POST', '/api/capture/focus']]);
  pass('The open panel follows a Live disconnect and reconnect');

  writeFileSync(join(work, 'repl-drop-binding'), '');
  await panel.locator('#capture-live-status', {hasText: '1 playback event dropped'}).waitFor({timeout: 30000});
  const dropped = await json('/api/capture');
  assert.equal(dropped.live.playback['bound?'], false);
  assert.equal(dropped.live.playback['unbound-dropped'], 1);
  assert.match(await panel.locator('#capture-live-status').textContent(), /Live's tracks changed/);
  assert.deepEqual(captureRequests, [['POST', '/api/capture/send'], ['POST', '/api/capture/focus']]);
  pass('The open panel follows a lost playback binding and a dropped event', dropped.live.playback);
  writeFileSync(join(work, 'repl-setup'), '');
  await panel.locator('#capture-live-status', {hasText: 'playback returns to the show'}).waitFor({timeout: 30000});

  const phone = await launch('phone', {width: 390, height: 844, scale: 3, touch: true});
  const small = await capturePanel(phone.page);
  await small.locator('#capture-live-status', {hasText: 'last send wrote'}).waitFor({timeout: 15000});
  const overflow = await small.evaluate(section => section.scrollWidth - section.clientWidth);
  const pageOverflow = await phone.page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
  assert.equal(overflow, 0);
  assert.ok(await small.locator('#capture-download').isVisible(), 'the last capture is visible on fresh open');
  assert.ok(pageOverflow <= 0, 'no horizontal page scroll at phone width: ' + pageOverflow);
  assert.deepEqual(phone.problems, []);
  pass('the panel fits a 390 px wide phone viewport and reads the saved status on open', {pageOverflow, panelOverflow: overflow});
  await small.screenshot({path: join(output, 'capture-phone.png')});

  const capturePath = '/api/capture/capture';
  const captureResponse = () => desktop.page.waitForResponse(response => new URL(response.url()).pathname === capturePath);
  const captureButton = panel.locator('#capture-phrase');
  const reader = transit.reader('json');
  const kw = transit.keyword;
  const accepted = captureResponse();
  await captureButton.click();
  const capture = await accepted;
  assert.equal(capture.status(), 200);
  const identity = reader.read(capture.request().postData());
  const runtime = identity.get(kw('runtime-id'));
  const epoch = identity.get(kw('expected-epoch'));
  assert.ok(typeof runtime === 'string' && runtime.length);
  assert.ok(Number.isSafeInteger(epoch));
  // Send also carries :capture? (capture the phrase first); both name the same show.
  const sent = reader.read(sentResponse.request().postData());
  for (const key of ['runtime-id', 'expected-epoch'])
    assert.ok(transit.equals(sent.get(kw(key)), identity.get(kw(key))), 'send and capture name one show: ' + key);
  assert.equal(sent.get(kw('capture?')), true, 'Send asks the show to capture the phrase first');
  const take = reader.read(await capture.text());
  const takeId = take.get(kw('capture-id'));
  assert.ok(transit.equals(take.get(kw('status')), kw('captured')));
  assert.equal(takeId, status.last['capture-id'] + 1);
  await panel.locator('p[role=status]', {hasText: `Capture ${takeId} · `}).waitFor();
  assert.deepEqual((await json('/api/capture')).live.sent, status.live.sent);
  pass('Capture last bars posted the observed session and updated the streamed summary', takeId);

  const staleRequest = transit.writer('json').write(transit.map([kw('runtime-id'), runtime, kw('expected-epoch'), epoch + 1]));
  await desktop.page.route('**' + capturePath, route => route.continue({postData: staleRequest}), {times: 1});
  const rejected = captureResponse();
  await captureButton.click();
  const stale = await rejected;
  assert.equal(stale.status(), 409);
  const details = reader.read(await stale.text()).get(kw('details'));
  assert.ok(transit.equals(details.get(kw('code')), kw('stale-show-session')));
  await desktop.page.getByText('Capture belongs to a previous show session', {exact: true}).waitFor();
  assert.equal((await json('/api/capture')).last['capture-id'], takeId);
  pass('Capture rejected a different show epoch and kept the existing take');

  const sendPath = '/api/capture/send';
  await desktop.page.route('**' + sendPath, route => route.continue({postData: staleRequest}), {times: 1});
  const staleSend = desktop.page.waitForResponse(response => new URL(response.url()).pathname === sendPath);
  await panel.locator('#capture-send').click();
  const refused = await staleSend;
  assert.equal(refused.status(), 409);
  const sendDetails = reader.read(await refused.text()).get(kw('details'));
  assert.ok(transit.equals(sendDetails.get(kw('code')), kw('stale-show-session')));
  await panel.getByText('Capture belongs to a previous show session', {exact: true}).waitFor();
  const afterStaleSend = await json('/api/capture');
  assert.equal(afterStaleSend.last['capture-id'], takeId);
  assert.deepEqual(afterStaleSend.live.sent, status.live.sent);
  pass('Send to Live rejected a different show epoch and kept the previous write receipt');
  report.result = 'pass';
} catch (error) {
  report.result = 'fail';
  report.error = String(error.stack || error);
  console.error(error);
  process.exitCode = 1;
} finally {
  for (const context of open) await context.close();
  report.finishedAt = new Date().toISOString();
  writeFileSync(join(output, 'report.json'), JSON.stringify(report, null, 2));
}
