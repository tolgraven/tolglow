import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {createHash} from 'node:crypto';
import {once} from 'node:events';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {createInterface} from 'node:readline';
import {chromium} from 'playwright-core';
import transit from 'transit-js';

const [output, ownerSource, scratch] = process.argv.slice(2);
const {TOLGLOW_JVM_CLASSPATH, CHROMIUM_PATH} = process.env;
assert.ok(output && ownerSource && scratch && TOLGLOW_JVM_CLASSPATH);
const frames = join(output, 'frames');
await mkdir(frames, {recursive: true});
const host = spawn('java', ['-Xmx640m', '-Djava.awt.headless=true', `-Djava.io.tmpdir=${scratch}`, '-cp',
  TOLGLOW_JVM_CLASSPATH, 'clojure.main', '--report', 'stderr', ownerSource, join(scratch, 'credentials.edn')],
{stdio: ['pipe', 'pipe', 'inherit']});
const hostExit = once(host, 'exit');
host.stdin.on('error', error => { if (error.code !== 'EPIPE') throw error; });
const records = createInterface({input: host.stdout})[Symbol.asyncIterator]();
const prefix = 'RETARGET-QA ';
const ownerChecks = [];

async function owner(request) {
  if (request) host.stdin.write(`${JSON.stringify(request)}\n`);
  for (;;) {
    const {done, value} = await records.next();
    assert.ok(!done, 'Capture owner stopped before it sent a reply');
    if (value.startsWith(prefix)) {
      const reply = JSON.parse(value.slice(prefix.length));
      if (request) ownerChecks.push({request, reply});
      return reply;
    }
  }
}

const hash = bytes => createHash('sha256').update(bytes).digest('hex');
async function checkAssets(origin) {
  const assets = ['/studio/js/main.js', '/studio/compute/runtime/transport.js', '/studio/agent-goals.css'];
  return Object.fromEntries(await Promise.all(assets.map(async path => {
    const response = await fetch(origin + path);
    assert.ok(response.ok, `Studio must serve ${path}`);
    const served = hash(Buffer.from(await response.arrayBuffer()));
    assert.equal(served, hash(await readFile('resources' + path)), path);
    return [path, served];
  })));
}

const settingsPath = '/api/settings';
const settingsWrite = request => request.method() === 'POST' && new URL(request.url()).pathname === settingsPath;
const transitReader = transit.reader('json');
const formLabel = 'Agent retargets';
const inputLabel = 'Retargets per bar';

async function openLive(browser, origin, name, viewport, touch) {
  const page = await browser.newPage({viewport, hasTouch: touch, isMobile: touch});
  const errors = [];
  const writes = [];
  const sockets = [];
  const rejectedWrites = [];
  page.on('pageerror', error => errors.push(error.message));
  page.on('console', message => {
    if (message.type() !== 'error') return;
    if (new URL(message.location().url || origin, origin).pathname === settingsPath &&
        /server responded with a status of 422/.test(message.text())) {
      rejectedWrites.push(message.text());
    } else {
      errors.push(message.text());
    }
  });
  page.on('request', request => { if (settingsWrite(request)) writes.push(request); });
  page.on('websocket', socket => sockets.push(new URL(socket.url()).pathname));
  page.setDefaultTimeout(15000);
  try {
    const response = await page.goto(origin + '/perform');
    assert.ok(response.ok());
    const perform = page.locator('#view-perform');
    await perform.waitFor();
    if (touch) {
      const live = perform.getByRole('group', {name: 'Performance sections'}).getByRole('button', {name: /^Live · /});
      await live.tap();
      await perform.and(page.locator('[data-section="live"]')).waitFor();
    }
    const panel = perform.locator('.performance-live .agent-retarget-settings');
    const form = panel.getByRole('form', {name: formLabel});
    const input = form.getByRole('spinbutton', {name: inputLabel});
    const save = form.getByRole('button', {name: 'Save limit', exact: true});
    await input.waitFor();
    return {name, page, panel, form, input, save, errors, writes, sockets, rejectedWrites, touch};
  } catch (error) {
    console.error(`${name} ${page.url()}:`, errors, sockets);
    console.error((await page.locator('body').innerText()).slice(0, 1500));
    throw error;
  }
}

async function status(client, current, configured) {
  const message = `This bar: ${current} · Configured: ${configured}` +
    (current === configured ? '' : ' · New bars use the configured limit.');
  await client.form.getByText(message, {exact: true}).waitFor();
  assert.equal(await client.form.getByRole('status').innerText(), message);
  return message;
}

const summary = client => client.panel.locator('.agent-retarget-refusals summary');
const refusalRows = client => client.panel.getByRole('list', {name: 'Rate-limited retargets by source'});
const row = (client, source, count) => refusalRows(client).getByRole('listitem')
  .filter({has: client.page.getByText(source, {exact: true})}).getByText(String(count), {exact: true});

async function openRefusals(client, count) {
  await summary(client).filter({hasText: `Rate-limited retargets · ${count}`}).waitFor();
  assert.equal(await summary(client).innerText(), `Rate-limited retargets · ${count}`);
  assert.equal(await refusalRows(client).isVisible(), false, 'Refusal rows start collapsed');
  if (client.touch) await summary(client).tap();
  else await summary(client).press('Enter');
  await refusalRows(client).waitFor();
}

async function saveLimit(client, origin, value) {
  const reply = client.page.waitForResponse(response => settingsWrite(response.request()));
  await client.input.fill('');
  await client.input.pressSequentially(String(value));
  assert.equal(await client.input.inputValue(), String(value));
  if (client.touch) await client.save.tap();
  else {
    await client.form.getByRole('button', {name: 'Save limit', exact: true, disabled: false}).waitFor();
    await client.input.press('Enter');
  }
  const response = await reply;
  assert.equal(response.status(), 200);
  const request = response.request();
  assert.match(request.headers()['content-type'], /^application\/transit\+json/);
  const payload = transitReader.read(request.postData());
  assert.equal(payload.get(transit.keyword('scope')).toString(), ':agent-rate-limits');
  assert.equal(payload.get(transit.keyword('values')).get(transit.keyword('retargets-per-bar')), value);
  assert.ok(payload.get(transit.keyword('runtime-id')));
  assert.equal(typeof payload.get(transit.keyword('expected-epoch')), 'number');
  const replyBody = transitReader.read(await response.text());
  assert.equal(replyBody.get(transit.keyword('status')).toString(), ':accepted');
  const readback = await fetch(origin + settingsPath, {headers: {accept: 'application/json'}});
  assert.ok(readback.ok);
  const settings = await readback.json();
  assert.equal(settings['agent-rate-limits']['retargets-per-bar'], value);
  return {request: 'POST /api/settings', status: response.status(), configured: value,
    revision: replyBody.get(transit.keyword('revision'))};
}

async function center(client) {
  await client.panel.evaluate(panel => panel.scrollIntoView({block: 'center'}));
}

async function capture(client, path) {
  await center(client);
  await client.page.screenshot({path, animations: 'disabled'});
}

async function geometry(client) {
  await center(client);
  const panel = await client.panel.boundingBox();
  const {width, height} = client.page.viewportSize();
  assert.ok(panel);
  assert.ok(panel.x >= 0 && panel.x + panel.width <= width + 1, JSON.stringify(panel));
  assert.ok(panel.y >= 0 && panel.y + panel.height <= height + 1, JSON.stringify(panel));
  const sizes = {};
  const controls = {input: client.input, save: client.save, refusals: summary(client), rows: refusalRows(client)};
  for (const [name, locator] of Object.entries(controls)) {
    const bounds = await locator.boundingBox();
    assert.ok(bounds && bounds.width > 0 && bounds.height > 0, name);
    assert.ok(bounds.x >= panel.x && bounds.x + bounds.width <= panel.x + panel.width + 1, name);
    assert.ok(bounds.y >= panel.y && bounds.y + bounds.height <= panel.y + panel.height + 1, name);
    sizes[name] = bounds;
  }
  const {input, save} = sizes;
  if (client.touch) {
    assert.ok(input.height >= 44 && input.width >= 44, 'Phone input must fit a touch target');
    assert.ok(save.height >= 44 && save.width >= 44, 'Phone save must fit a touch target');
  }
  const intersects = input.x < save.x + save.width && save.x < input.x + input.width &&
    input.y < save.y + save.height && save.y < input.y + input.height;
  assert.ok(!intersects, 'Input and Save limit must not overlap');
  const widths = await client.page.evaluate(() => ({viewport: innerWidth, document: document.documentElement.scrollWidth}));
  assert.equal(widths.viewport, width);
  assert.equal(widths.document, width);
  return {width, height, panel, controls: sizes, documentWidth: widths.document};
}

const agents = {lighting: 'lighting-assistant', cues: 'cue-assistant'};
const retarget = (command, source, value) => owner({op: 'retarget', command, source, value});
function checkRefusal(reply, instanceId, bar, limit) {
  assert.equal(reply.status, 'rejected');
  assert.equal(reply.code, 'rate-limited');
  assert.equal(reply.details.bar, bar);
  assert.equal(reply.details.limit, limit);
  assert.deepEqual(reply.details.destination, {target: 'param', 'instance-id': instanceId, param: 'level'});
}

let browser;
const clients = [];
try {
  const {port, 'instance-id': instanceId} = await owner();
  const origin = 'http://127.0.0.1:' + port;
  const assets = await checkAssets(origin);
  browser = await chromium.launch(CHROMIUM_PATH ? {executablePath: CHROMIUM_PATH} : {});
  const desktop = await openLive(browser, origin, 'desktop', {width: 1440, height: 900}, false);
  clients.push(desktop);
  const phone = await openLive(browser, origin, 'phone', {width: 390, height: 844}, true);
  clients.push(phone);
  const barStart = await owner({op: 'advance', ms: 250});
  assert.equal(barStart.beat, 0.5);
  await Promise.all(clients.map(client => status(client, 2, 2)));
  await capture(desktop, join(frames, '01-current.png'));

  // The invalid edit stays in the real form and never issues a write.
  await desktop.input.fill('-1');
  await desktop.form.getByRole('button', {name: 'Save limit', exact: true, disabled: false}).waitFor();
  await desktop.input.press('Enter');
  await desktop.form.getByRole('alert').filter({hasText: 'Enter a whole number of retargets, zero or higher.'}).waitFor();
  assert.equal(desktop.writes.length, 0);
  await desktop.form.getByRole('button', {name: 'Use configured limit'}).press('Enter');
  await desktop.form.getByRole('alert').waitFor({state: 'hidden'});
  assert.equal(await desktop.input.inputValue(), '2');

  // Hold the phone's request on the network while the desktop commits its edit.
  // This exercises the server's stale-write guard even if both pages share a live projection.
  let releaseStaleWrite;
  const releaseStale = new Promise(resolve => { releaseStaleWrite = resolve; });
  const phonePost = phone.page.waitForRequest(settingsWrite);
  const staleResponse = phone.page.waitForResponse(response => settingsWrite(response.request()));
  await phone.page.route('**/api/settings', async route => {
    if (!settingsWrite(route.request())) return route.continue();
    await releaseStale;
    await route.continue();
  });
  await phone.input.fill('7');
  await phone.save.tap();
  await phonePost;
  let desktopSave;
  try {
    desktopSave = await saveLimit(desktop, origin, 1);
  } finally {
    releaseStaleWrite();
  }
  const stale = await staleResponse;
  await phone.page.unroute('**/api/settings');
  assert.equal(stale.status(), 422);
  const stalePayload = transitReader.read(stale.request().postData());
  assert.equal(stalePayload.get(transit.keyword('expected-retargets-per-bar')), 2);
  const staleDetails = transitReader.read(await stale.text()).get(transit.keyword('details'));
  assert.equal(staleDetails.get(transit.keyword('code')).toString(), ':stale-retarget-limit');
  assert.equal(staleDetails.get(transit.keyword('current')), 1);
  const staleReceipt = {status: stale.status(), expectedLimit: 2, attemptedLimit: 7, configuredLimit: 1};
  await phone.form.getByRole('alert').waitFor();
  assert.equal(await phone.input.inputValue(), '7');
  await phone.form.getByRole('button', {name: 'Save limit', disabled: true}).waitFor();
  await phone.form.getByRole('button', {name: 'Use configured limit'}).tap();
  await phone.form.getByRole('alert').waitFor({state: 'hidden'});
  assert.equal(await phone.input.inputValue(), '1');
  await Promise.all(clients.map(client => status(client, 2, 1)));
  await capture(desktop, join(frames, '02-configured.png'));
  assert.equal((await retarget('bar-0-first', agents.lighting, 0.2)).status, 'accepted');
  assert.equal((await retarget('bar-0-second', agents.cues, 0.4)).status, 'accepted');
  checkRefusal(await retarget('bar-0-third', agents.lighting, 0.6), instanceId, 0, 2);
  assert.equal((await owner({op: 'readback'})).level, 0.4);
  await openRefusals(desktop, 1);
  await row(desktop, agents.lighting, 1).waitFor();
  await capture(desktop, join(frames, '03-refused.png'));

  const nextBar = await owner({op: 'advance', ms: 2000});
  assert.equal(nextBar.beat, 4);
  await Promise.all(clients.map(client => status(client, 1, 1)));
  assert.equal((await retarget('bar-1-first', agents.lighting, 0.6)).status, 'accepted');
  checkRefusal(await retarget('bar-1-second', agents.cues, 0.8), instanceId, 1, 1);
  assert.equal((await owner({op: 'readback'})).level, 0.6);
  await openRefusals(phone, 2);
  for (const client of clients) {
    await row(client, agents.lighting, 1).waitFor();
    await row(client, agents.cues, 1).waitFor();
  }
  await capture(desktop, join(frames, '04-next-bar.png'));
  await capture(desktop, join(output, 'agent-retarget-desktop.png'));

  const repl = await owner({op: 'repl-limit', value: 3});
  assert.equal(repl.status, 'accepted');
  await Promise.all(clients.map(client => status(client, 1, 3)));
  const phoneSave = await saveLimit(phone, origin, 4);
  await Promise.all(clients.map(client => status(client, 1, 4)));
  await capture(phone, join(output, 'agent-retarget-phone.png'));

  const final = await owner({op: 'readback'});
  assert.equal(final['fixture-count'], 0);
  assert.equal(final.capture['nonempty-packets'], 0);
  assert.equal(final['configured-limit'], 4);
  assert.equal(final.level, 0.6);
  assert.deepEqual(final['agent-rate-limits'], {'bar': 1, 'current-retargets-per-bar': 1, 'next-retargets-per-bar': 4,
    refusals: [agents.lighting, agents.cues].map(source => ({source: {adapter: 'agent', 'session-id': source}, count: 1})),
    'other-refusals': 0});

  const screens = {};
  for (const client of clients) {
    assert.equal(client.writes.length, client.touch ? 2 : 1);
    assert.ok(client.rejectedWrites.length <= (client.touch ? 1 : 0));
    assert.ok(client.sockets.length > 0, `${client.name} connected to the show socket`);
    assert.deepEqual(client.errors, [], `${client.name} browser error`);
    assert.equal(new URL(client.page.url()).pathname, '/perform');
    screens[client.name] = {geometry: await geometry(client), socketPaths: client.sockets, consoleErrors: client.errors};
  }
  const report = {route: '/perform', section: 'Live', browser: `Chromium ${browser.version()}`, assets,
    initial: {current: 2, configured: 2}, desktopSave, phoneSave, staleReceipt, repl, instanceId, confirmedOwnerCommands: ownerChecks,
    screens, hardware: 'Fixtureless show using an in-memory sink and an exact logical bar boundary'};
  await writeFile(join(output, 'browser-report.json'), JSON.stringify(report, null, 2) + '\n');
  console.log(`Verified optimized Studio ${report.route} · ${report.section} on desktop and phone`);
} catch (error) {
  for (const client of clients) {
    console.error(`${client.name} form:`, await client.panel.innerText(), client.errors);
  }
  throw error;
} finally {
  try { if (browser) await browser.close(); }
  finally { host.stdin.end(); await hostExit; }
}
