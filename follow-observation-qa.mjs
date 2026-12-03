import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {createInterface} from 'node:readline';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright-core';

const [output] = process.argv.slice(2);
const streamPath = '/api/agent/observation/stream';
const readPath = '/api/agent/observation';
const host = spawn('java', ['-Xmx736m', '-Djava.awt.headless=true', `-Djava.io.tmpdir=${process.env.TMPDIR}`,
  '-cp', process.env.TOL1116_JAVA_CLASSPATH, 'clojure.main', '--report', 'stderr', '-m',
  'tolglow.qa.follow-observation'], {stdio: ['pipe', 'pipe', 'inherit']});
host.stdin.on('error', error => { if (error.code !== 'EPIPE') throw error; });
const lines = createInterface({input: host.stdout})[Symbol.asyncIterator]();
async function command(request) {
  if (request) host.stdin.write(JSON.stringify(request) + '\n');
  for (;;) {
    const {done, value} = await lines.next();
    if (done) throw new Error('The preview host exited');
    if (value.startsWith('FOLLOW-QA ')) return JSON.parse(value.slice('FOLLOW-QA '.length));
  }
}

async function waitFor(fn, label) {
  const deadline = Date.now() + 8000;
  for (;;) {
    const value = await fn();
    if (value) return value;
    assert.ok(Date.now() < deadline, 'Timed out waiting for ' + label);
    await delay(40);
  }
}

async function leases(count) {
  return waitFor(async () => {
    const status = await command({op: 'stats'});
    return status.leases === count && status;
  }, count + ' server leases');
}

function label(page, name) {
  return page.getByRole('button', {name, exact: true});
}

const capture = (page, filename) => page.screenshot({path: join(output, filename), animations: 'disabled'});
const receipt = (page, panel, value) => page.getByRole('region', {name: panel, exact: true})
  .locator('dl > div').filter({has: page.locator('dt').filter({hasText: /^Token$/})})
  .getByText(value, {exact: true});
const status = (page, text) => page.locator('.debug-observation-status [role="status"]').filter({hasText: text});
const latestAck = socket => socket.acks.at(-1)?.token;
const waitSocket = (client, i) => waitFor(() => client.sockets[i], `socket ${i} at ${client.name}`);
const waitSnapshot = socket => waitFor(() => socket.received.find(frame => frame.kind === 'snapshot'), 'snapshot');
const enabled = button => waitFor(() => button.isEnabled(), 'an enabled control');

async function openPanel(browser, origin, name, size, holdAck = false) {
  const page = await browser.newPage({viewport: size, hasTouch: name !== 'desktop'});
  const client = {name, page, sockets: [], reads: [], stateReads: [], pageErrors: []};
  page.on('pageerror', err => client.pageErrors.push(err.message));
  page.on('request', req => {
    const path = new URL(req.url()).pathname;
    if (path === readPath || path.startsWith(readPath + '/')) client.reads.push(req.method());
    if (path === '/api/state') client.stateReads.push(req.method());
  });
  page.on('websocket', socket => {
    const url = new URL(socket.url());
    if (url.pathname !== streamPath) return;
    const record = {url, received: [], acks: [], closed: false};
    client.sockets.push(record);
    socket.on('framereceived', ({payload}) => record.received.push(JSON.parse(payload)));
    socket.on('framesent', ({payload}) => record.acks.push(JSON.parse(payload)));
    socket.on('close', () => { record.closed = true; });
  });
  await page.addInitScript(({path, hold}) => {
    const nativeSend = WebSocket.prototype.send;
    window.observationCapture = {hold};
    WebSocket.prototype.send = function (payload) {
      if (new URL(this.url).pathname === path) {
        window.observationCapture.socket = this;
        if (window.observationCapture.hold) {
          window.observationCapture.deferred = () => nativeSend.call(this, payload);
          return;
        }
      }
      nativeSend.call(this, payload);
    };
  }, {path: streamPath, hold: holdAck});
  await page.goto(origin + '/debug');
  await label(page, 'Agent observation').press('Enter');
  await enabled(label(page, 'Follow live'));
  await status(page, 'Manual reads').waitFor();
  assert.equal(client.sockets.length, 0);
  assert.equal(client.reads.length, 0);
  return client;
}

async function follow(client, index) {
  await label(client.page, 'Follow live').press('Enter');
  return waitSocket(client, index);
}

async function launch(cue) {
  const reply = await command({op: 'launch', cue});
  assert.equal(reply.status, 'accepted', JSON.stringify(reply));
}

let browser;
try {
  const {port} = await command();
  const origin = 'http://127.0.0.1:' + port;
  const digest = bytes => createHash('sha256').update(bytes).digest('hex');
  for (const path of ['/studio/js/main.js', '/studio/compute/runtime/transport.js']) {
    const response = await fetch(origin + path);
    assert.ok(response.ok);
    assert.equal(digest(Buffer.from(await response.arrayBuffer())), digest(await readFile('resources' + path)));
  }
  browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium'});
  const desktop = await openPanel(browser, origin, 'desktop', {width: 1440, height: 900});
  const phone = await openPanel(browser, origin, 'phone', {width: 390, height: 844}, true);
  await capture(desktop.page, '01-manual.png');
  const fast = await follow(desktop, 0);
  const slow = await follow(phone, 0);
  const fastStart = await waitSnapshot(fast);
  const slowStart = await waitSnapshot(slow);
  await receipt(desktop.page, 'Snapshot', fastStart.token).waitFor();
  await receipt(phone.page, 'Snapshot', slowStart.token).waitFor();
  await status(desktop.page, 'Following live').waitFor();
  await status(phone.page, 'Following live').waitFor();
  assert.equal(fast.url.searchParams.get('base'), null);
  assert.equal(slow.url.searchParams.get('base'), null);
  assert.notEqual(fast.url.searchParams.get('session'), slow.url.searchParams.get('session'));
  assert.ok(await label(desktop.page, 'Read snapshot').isDisabled());
  await leases(2);
  await capture(desktop.page, '02-following.png');

  await launch('sweep');
  const fastDelta = await waitFor(() => fast.received.find(frame => frame.kind === 'delta' &&
    frame.wake.includes('run') && frame.changes.some(([, path]) => path[0] === 'run')), 'committed run delta');
  await waitFor(() => fast.acks.some(ack => ack.token === fastDelta.token), 'acknowledged run delta');
  await launch('breathe');
  const fastNext = await waitFor(() => fast.received.find(frame => frame.kind === 'delta' &&
    frame.id.frame > fastDelta.id.frame && frame.wake.includes('run')), 'second committed run delta');
  assert.ok(fastNext.id.frame > fastDelta.id.frame);
  assert.equal(slow.received.length, 1);
  assert.equal(slow.acks.length, 0);
  await receipt(desktop.page, 'Latest delta', fastNext.token).waitFor();
  await capture(desktop.page, '03-cue-updates.png');
  const grid = await waitFor(() => fast.received.find(frame => frame.kind === 'delta' &&
    frame.id.frame > fastNext.id.frame && frame.wake.includes('grid:bar')), 'musical bar delta with the other ACK held');
  assert.equal(slow.received.length, 1);

  await phone.page.evaluate(() => {
    window.observationCapture.hold = false;
    window.observationCapture.deferred();
  });
  const caughtUp = await waitFor(() => slow.received[1], 'slow subscriber catch-up');
  assert.equal(caughtUp.kind, 'delta');
  assert.equal(caughtUp.base, slowStart.token);
  assert.ok(caughtUp.id.frame >= fastNext.id.frame);
  await waitFor(() => slow.acks.some(ack => ack.token === caughtUp.token), 'catch-up ACK');
  assert.ok(caughtUp.changes.some(([, path]) => path[0] === 'run'));
  await receipt(phone.page, 'Latest delta', caughtUp.token).waitFor();
  await phone.page.screenshot({path: join(output, 'follow-live-phone.png'), fullPage: true, animations: 'disabled'});
  for (const {page} of [desktop, phone]) assert.equal(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth), 0);

  await label(desktop.page, 'Pause').click();
  await status(desktop.page, 'Paused').waitFor();
  await waitFor(() => fast.closed, 'paused socket to close');
  const desktopBase = latestAck(fast);
  const frozen = await desktop.page.locator('[aria-label="Delta JSON"]').innerText();
  await capture(desktop.page, '04-paused.png');
  await leases(1);
  await label(phone.page, 'Event feed').click();
  await waitFor(() => slow.closed, 'departed tab socket to close');
  await leases(0);
  await label(phone.page, 'Agent observation').click();
  await status(phone.page, 'Manual reads').waitFor();
  assert.equal(phone.sockets.length, 1);
  const idle = await command({op: 'stats'});
  await launch('spot');
  const afterIdle = await waitFor(async () => {
    const next = await command({op: 'stats'});
    return next.frame > idle.frame + 90 && next;
  }, 'frames committing with no leases');
  assert.equal(afterIdle.projections, idle.projections);
  assert.equal(await desktop.page.locator('[aria-label="Delta JSON"]').innerText(), frozen);
  const session = fast.url.searchParams.get('session');
  const repl = await command({op: 'read', session, profile: 'compact', base: desktopBase});
  assert.equal(repl.base, desktopBase);
  assert.equal(repl.kind, 'delta');
  assert.ok(repl.id.frame > fastNext.id.frame);

  const resumed = await follow(desktop, 1);
  assert.equal(resumed.url.searchParams.get('session'), session);
  assert.equal(resumed.url.searchParams.get('base'), desktopBase);
  const resumeFirst = await waitFor(() => resumed.received[0], 'resumed delta');
  assert.equal(resumeFirst.base, desktopBase);
  await waitFor(() => latestAck(resumed), 'resumed stream acknowledgement');
  await status(desktop.page, 'Following live').waitFor();
  await capture(desktop.page, '05-resumed.png');
  await desktop.page.evaluate(() => window.observationCapture.socket.close(4001, 'Capture disconnect'));
  const recovered = await waitSocket(desktop, 2);
  assert.equal(recovered.url.searchParams.get('base'), latestAck(resumed));
  const recoveryFirst = await waitFor(() => recovered.received[0], 'reconnect delta');
  assert.equal(recoveryFirst.base, latestAck(resumed));
  await waitFor(() => latestAck(recovered), 'reconnect acknowledgement');

  await desktop.page.evaluate(() => {
    Object.defineProperty(document, 'hidden', {configurable: true, value: true});
    document.dispatchEvent(new Event('visibilitychange'));
  });
  await waitFor(() => recovered.closed, 'hidden tab socket to close');
  await leases(0);
  assert.equal(desktop.sockets.length, 3);
  await status(desktop.page, 'Live observations suspended while hidden').waitFor();
  await desktop.page.evaluate(() => {
    delete document.hidden;
    document.dispatchEvent(new Event('visibilitychange'));
  });
  const visible = await waitSocket(desktop, 3);
  assert.equal(visible.url.searchParams.get('base'), latestAck(recovered));
  await waitFor(() => latestAck(visible), 'restored visibility acknowledgement');
  await desktop.page.getByRole('combobox', {name: 'Profile'}).selectOption('tick');
  const tick = await waitSocket(desktop, 4);
  await waitFor(() => visible.closed, 'old profile socket to close');
  assert.equal(tick.url.searchParams.get('profile'), 'tick');
  assert.equal(tick.url.searchParams.get('base'), null);
  const tickStart = await waitSnapshot(tick);
  assert.equal(tickStart.profile, 'tick');
  await receipt(desktop.page, 'Snapshot', tickStart.token).waitFor();
  await desktop.page.evaluate(() => window.dispatchEvent(new PageTransitionEvent('pagehide')));
  await waitFor(() => tick.closed, 'pagehide socket to close');
  await leases(0);
  await desktop.page.evaluate(() => window.dispatchEvent(new PageTransitionEvent('pageshow', {persisted: true})));
  const restored = await waitSocket(desktop, 5);
  assert.equal(restored.url.searchParams.get('base'), latestAck(tick));
  await waitFor(() => latestAck(restored), 'restored page acknowledgement');

  assert.deepEqual(desktop.reads, []);
  assert.deepEqual(phone.reads, []);
  assert.deepEqual(desktop.pageErrors, []);
  assert.deepEqual(phone.pageErrors, []);
  await label(desktop.page, 'Pause').click();
  await leases(0);
  const manualResponse = desktop.page.waitForResponse(response => new URL(response.url()).pathname === readPath);
  await label(desktop.page, 'Read snapshot').click();
  const manual = await manualResponse;
  const manualSnapshot = await manual.json();
  assert.equal(manual.request().method(), 'GET');
  assert.equal(manualSnapshot.kind, 'snapshot');
  await receipt(desktop.page, 'Snapshot', manualSnapshot.token).waitFor();
  assert.deepEqual(desktop.reads, ['GET']);
  const fromManual = await follow(desktop, 6);
  assert.equal(fromManual.url.searchParams.get('base'), manualSnapshot.token);
  const firstFromManual = await waitFor(() => fromManual.received[0], 'manual capture continuation');
  assert.equal(firstFromManual.kind, 'delta');
  assert.equal(firstFromManual.base, manualSnapshot.token);
  await waitFor(() => latestAck(fromManual), 'manual continuation acknowledgement');
  assert.deepEqual(desktop.reads, ['GET']);
  await label(desktop.page, 'Pause').click();
  await leases(0);

  const tablet = await openPanel(browser, origin, 'tablet', {width: 820, height: 1180});
  const tabletSocket = await follow(tablet, 0);
  const tabletStart = await waitSnapshot(tabletSocket);
  await receipt(tablet.page, 'Snapshot', tabletStart.token).waitFor();
  await status(tablet.page, 'Following live').waitFor();
  assert.equal(await tablet.page.evaluate(() => document.documentElement.scrollWidth - innerWidth), 0);
  await capture(tablet.page, 'follow-live-tablet.png');
  assert.equal((await command({op: 'restart'})).status, 'accepted');
  const newEpoch = await waitFor(() => {
    for (const socket of tablet.sockets) {
      const replacement = socket.received.find(frame => frame.kind === 'snapshot' &&
        frame.id.epoch !== tabletStart.id.epoch && socket.acks.some(ack => ack.token === frame.token));
      if (replacement) return replacement;
    }
  }, 'replacement show snapshot accepted by Studio');
  await receipt(tablet.page, 'Snapshot', newEpoch.token).waitFor();
  await tablet.page.close();
  await leases(0);
  assert.deepEqual(tablet.reads, []);
  assert.deepEqual(tablet.pageErrors, []);

  const report = {
    optimizedAssetsMatched: true,
    viewportWidths: [1440, 820, 390],
    fast: {initialFrame: fastStart.id.frame, committedCueFrames: [fastDelta.id.frame, fastNext.id.frame], barWakeFrame: grid.id.frame},
    delayedAck: {beforeAckEnvelopes: 1, beforeAckSentAcks: 0, base: slowStart.token, catchUpFrame: caughtUp.id.frame},
    independentSessions: true,
    httpObservationReadsDuringFollow: desktop.reads.length - 1 + phone.reads.length + tablet.reads.length,
    explicitManualGetsAfterPause: desktop.reads.length,
    manualReadContinuedAsDelta: firstFromManual.base === manualSnapshot.token,
    idle: {leases: afterIdle.leases, projectionsDuringIdle: afterIdle.projections - idle.projections,
      committedFramesWhileIdle: afterIdle.frame - idle.frame},
    replContinuation: {base: repl.base, frame: repl.id.frame},
    resumeToken: resumed.url.searchParams.get('base'),
    reconnectToken: recovered.url.searchParams.get('base'),
    profileSwitchSnapshot: tickStart.profile,
    replacementShowEpochs: [tabletStart.id.epoch, newEpoch.id.epoch],
    visibilitySuspended: true,
    pagehideReleased: true,
    browserExitReleased: true,
    finalLeases: 0
  };
  await writeFile(join(output, 'browser-report.json'), JSON.stringify(report, null, 2) + '\n');
  console.log(JSON.stringify(report, null, 2));
} finally {
  if (browser) await browser.close();
  host.stdin.end();
}
