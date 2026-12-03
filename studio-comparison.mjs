import assert from 'node:assert/strict';
import {spawn, spawnSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {createRequire} from 'node:module';
import {createInterface} from 'node:readline';
import {chromium} from 'playwright-core';

const [output, hostScript, original] = process.argv.slice(2);
const transit = createRequire(import.meta.url)(process.env.TOL1138_TRANSIT_JS ?? 'transit-js');
function fromTransit(value) {
  if (transit.isMap(value)) {
    const entries = [];
    value.forEach((item, key) => entries.push([key, fromTransit(item)]));
    return Object.fromEntries(entries);
  }
  if (Array.isArray(value)) return value.map(fromTransit);
  return value;
}
async function transitResponse(response) {
  assert.match(response.headers()['content-type'], /application\/transit\+json/);
  return fromTransit(transit.reader('json').read(await response.text()));
}
const published = JSON.parse(await readFile(join(original, 'browser-and-dmx.json')));
const host = spawn('java', ['-Djava.awt.headless=true', '-cp', process.env.TOL1138_CLASSPATH,
  'clojure.main', hostScript], {stdio: ['pipe', 'pipe', 'inherit']});
const lines = createInterface({input: host.stdout})[Symbol.asyncIterator]();
async function command(op) {
  if (op) host.stdin.write(op + '\n');
  for (;;) {
    const {done, value} = await lines.next();
    assert.ok(!done, 'The capture host exited');
    if (value.startsWith('LOOK-PREVIEW-QA ')) return JSON.parse(value.slice('LOOK-PREVIEW-QA '.length));
  }
}
const browser = await chromium.launch({executablePath: '/usr/bin/chromium'});
const errors = [];
const rows = [
  ['Weighted brightness', '3.7%', '4%'],
  ['Mean local level', '1%', '1.1%'],
  ['Lit fraction', '1.4%', '2.1%'],
  ['Lit fraction', '0%', '100%'],
  ['Mean local level', '0%', '16.1%'],
  ['Visible color (RGB)', '(0, 0, 0)', '(0, 0.251, 1)'],
  ['Mean global level', '0%', '8.1%'],
];
const sha = bytes => createHash('sha256').update(bytes).digest('hex');
const previewPath = '/api/agent/observation/preview';
const assets = ['/studio/js/main.js', '/studio/debug.css'];

function screenshot(page, name) {
  return page.screenshot({path: join(output, name + '.png'), animations: 'disabled'});
}

async function layoutFits(page, controls) {
  assert.equal(await page.evaluate(() => innerWidth), page.viewportSize().width);
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth), 0);
  const aligned = await controls.locator('form').evaluate(form => {
    const bottoms = [...form.querySelectorAll('input, button')].map(control => control.getBoundingClientRect().bottom);
    return Math.max(...bottoms) - Math.min(...bottoms) <= 1;
  });
  assert.ok(aligned, 'Cue inputs and the Preview cue button share a baseline');
  for (const selector of ['table', '.debug-look-form', '.debug-look-details']) {
    assert.ok(await controls.locator(selector).evaluate(el => el.scrollWidth <= el.clientWidth + 1), selector);
  }
}

async function showControls(page, origin) {
  page.on('pageerror', error => errors.push(error.message));
  page.on('console', message => { if (message.type() === 'error') errors.push(message.text()); });
  await page.goto(origin + '/debug');
  await page.getByRole('button', {name: 'Agent observation', exact: true}).click();
  const controls = page.getByRole('region', {name: 'Candidate look', exact: true});
  await controls.getByLabel('Cue ID').fill('wash');
  await controls.getByLabel('Bars ahead').fill('1');
  return controls;
}

async function readPreview(page, controls, useTouch) {
  await controls.locator('button[type=submit]:enabled').waitFor();
  const response = page.waitForResponse(r => new URL(r.url()).pathname === previewPath);
  const submit = controls.getByRole('button', {name: 'Preview cue', exact: true});
  if (useTouch) await submit.tap();
  else await submit.press('Enter');
  return response;
}

async function checkComparison(page, controls) {
  const table = controls.getByRole('table', {name: 'Changed lighting measurements'});
  await table.waitFor();
  assert.deepEqual(await table.getByRole('columnheader').allTextContents(), ['Measurement', 'Baseline', 'Candidate']);
  assert.deepEqual(await table.locator('.debug-look-group th').allTextContents(), ['Rig-wide meters', 'Fixture group wash']);
  const measured = await table.locator('.debug-look-row').evaluateAll(elements => elements.map(row => [...row.cells].map(cell => cell.innerText)));
  assert.deepEqual(measured, rows);
  assert.equal(await table.locator('.debug-look-swatch').count(), 2);
  assert.equal(await table.locator('.debug-look-swatch').last().evaluate(el => getComputedStyle(el).backgroundColor), 'rgb(0, 64, 255)');
  assert.equal(await controls.getByLabel('Candidate look changes').count(), 0);
  assert.equal(await controls.getByLabel('Measured looks JSON').count(), 0);
  const buttons = controls.locator('button, summary');
  assert.ok(await buttons.evaluateAll(elements => elements.every(el => el.getBoundingClientRect().height >= 44)));
  await layoutFits(page, controls);
  return table;
}

async function checkDisclosures(page, controls, forecast, useTouch) {
  const raw = controls.locator('summary').filter({hasText: 'Raw changes'});
  const measurements = controls.locator('summary').filter({hasText: 'Measured looks'});
  const open = useTouch ? async locator => locator.tap() : async locator => locator.press('Enter');
  await open(raw);
  const rawJson = controls.getByLabel('Candidate look changes');
  await rawJson.waitFor();
  assert.deepEqual(JSON.parse(await rawJson.innerText()), forecast.changes);
  if (useTouch) {
    await page.waitForTimeout(350);
    await screenshot(page, 'phone-raw');
  }
  if (!useTouch) {
    await raw.press('Tab');
    assert.ok(await rawJson.evaluate(el => document.activeElement === el));
  }
  await open(raw);
  await rawJson.waitFor({state: 'detached'});
  await open(measurements);
  const fullJson = controls.getByLabel('Measured looks JSON');
  await fullJson.waitFor();
  assert.deepEqual(JSON.parse(await fullJson.innerText()), {baseline: forecast.baseline, candidate: forecast.candidate});
  await open(measurements);
  await fullJson.waitFor({state: 'detached'});
}

try {
  const start = await command();
  const origin = 'http://127.0.0.1:' + start.port;
  for (const key of ['v', 'baseline', 'candidate', 'changes']) assert.deepEqual(start.forecast[key], published.forecast[key]);
  const desktop = await browser.newPage({viewport: {width: 1440, height: 1024}});
  const assetHashes = Object.fromEntries(await Promise.all(assets.map(async asset => {
    const hash = sha(await (await desktop.request.get(origin + asset)).body());
    assert.equal(hash, sha(await readFile('resources' + asset)));
    return [asset, hash];
  })));
  const desktopControls = await showControls(desktop, origin);
  const http = await readPreview(desktop, desktopControls, false);
  assert.equal(http.status(), 200);
  assert.equal(http.headers()['cache-control'], 'no-store');
  assert.deepEqual(await transitResponse(http), start.forecast);
  await checkComparison(desktop, desktopControls);
  await screenshot(desktop, 'studio-candidate-desktop');
  await checkDisclosures(desktop, desktopControls, start.forecast, false);

  const phone = await browser.newPage({viewport: {width: 390, height: 844}, isMobile: true, hasTouch: true, deviceScaleFactor: 1});
  const phoneControls = await showControls(phone, origin);
  const alignPanel = () => phoneControls.evaluate(el => el.scrollIntoView({block: 'start'}));
  await alignPanel();
  await screenshot(phone, 'phone-ready');
  assert.deepEqual(await transitResponse(await readPreview(phone, phoneControls, true)), start.forecast);
  const phoneTable = await checkComparison(phone, phoneControls);
  await alignPanel();
  const visible = await phoneTable.evaluate(el => {
    const {top, bottom} = el.getBoundingClientRect();
    return top >= 0 && bottom <= innerHeight;
  });
  assert.ok(visible, 'All seven measurements fit vertically after bringing the candidate panel into view');
  await screenshot(phone, 'studio-candidate-phone');
  await checkDisclosures(phone, phoneControls, start.forecast, true);
  await phone.setViewportSize({width: 320, height: 740});
  await layoutFits(phone, phoneControls);
  await phone.setViewportSize({width: 768, height: 1024});
  await layoutFits(phone, phoneControls);
  await phone.setViewportSize({width: 390, height: 844});

  const committed = await command('launch');
  assert.equal(committed.previewPackets, 0);
  assert.deepEqual(committed.actualPacket, start.candidatePacket);
  assert.notDeepEqual(committed.actualPacket, start.baselinePacket);
  const paused = await command('pause');
  assert.equal(paused.refusal.reason, 'forecast-transport-stopped');
  await readPreview(phone, phoneControls, true);
  await phoneControls.getByText('Preview unavailable · forecast-transport-stopped', {exact: true}).waitFor();
  assert.equal(await phoneTable.count(), 0);

  const shared = {schema: start.forecast.schema, id: start.forecast.id, v: 2, status: 'ok'};
  const edge = {
    ...shared,
    baseline: {meters: {budget_use_w: 125.327, old_reading: 0}, groups: {
      legend: ['zoom', 'level', 'gobo_index'], rows: {wash: [0.2, 0.6, 3, 'old']},
    }},
    candidate: {meters: {budget_use_w: 160, new_reading: 2}, groups: {
      legend: ['level', 'gobo_index', 'zoom'], rows: {wash: [0.6, 5, null, 'new']},
    }},
  };
  edge.changes = [['set', ['look'], edge.candidate]];
  const large = Object.fromEntries(Array.from({length: 1017}, (_, i) => ['group-' + String(i).padStart(4, '0'), [1]]));
  const largeBaseline = {groups: {legend: ['level'], rows: Object.fromEntries(Object.keys(large).map(group => [group, [0]]))}};
  const largeCandidate = {groups: {legend: ['level'], rows: large}};
  let reply = {...shared, baseline: largeBaseline, candidate: largeCandidate, changes: [['set', ['look'], largeCandidate]]};
  await phone.route('**' + previewPath, route => route.fulfill({
    status: 200, contentType: 'application/transit+json', body: transit.writer('json').write(reply),
  }));
  await readPreview(phone, phoneControls, true);
  await phoneControls.getByText('1–10 of 1017', {exact: true}).waitFor();
  assert.equal(await phoneTable.locator('.debug-look-row').count(), 10);
  const previous = phoneControls.getByRole('button', {name: 'Previous changes'});
  const next = phoneControls.getByRole('button', {name: 'Next changes'});
  assert.equal(await previous.getAttribute('aria-disabled'), 'true');
  await next.tap();
  await phoneControls.getByText('11–20 of 1017', {exact: true}).waitFor();
  assert.equal(await phoneTable.locator('.debug-look-row').count(), 10);
  assert.equal(await phoneTable.locator('.debug-look-group th').first().textContent(), 'Fixture group group-0010');
  await previous.press('Enter');
  await phoneControls.getByText('1–10 of 1017', {exact: true}).waitFor();
  await next.press('Enter');
  await phoneControls.getByText('11–20 of 1017', {exact: true}).waitFor();
  await layoutFits(phone, phoneControls);

  reply = edge;
  await readPreview(phone, phoneControls, true);
  await phoneControls.getByText('6 changed measurements', {exact: true}).waitFor();
  assert.equal(await next.count(), 0);
  assert.deepEqual(await phoneTable.locator('.debug-look-row').evaluateAll(elements => elements.map(row => [...row.cells].map(cell => cell.textContent))),
    [['Estimated power', '125.327 W', '160 W'], ['New reading Added', 'Absent', '2'], ['Old reading Removed', '0', 'Absent'],
     ['Zoom control', '20%', 'Unavailable'], ['Gobo index', '3', '5'], ['Column 4', 'old', 'new']]);
  reply = {...shared, baseline: edge.baseline, candidate: edge.baseline, changes: []};
  await readPreview(phone, phoneControls, true);
  await phoneControls.getByText('No changed measurements', {exact: true}).waitFor();
  assert.equal(await phoneTable.count(), 0);
  assert.deepEqual(errors, []);
  await writeFile(join(output, 'browser-and-dmx.json'), JSON.stringify({
    assets: assetHashes, fixture: start.forecast, rows,
    desktop: {width: 1440, height: 1024, keyboard: true},
    phone: {width: 390, height: 844, touch: true, allRowsVisible: visible, fitWidths: [320, 390, 768]},
    previewPackets: committed.previewPackets, forecastPacket: start.candidatePacket, committedPacket: committed.actualPacket,
    unavailable: paused.refusal, largeFixture: {measurements: 1017, mounted: 10}, pageErrors: errors,
  }, null, 2) + '\n');
  console.log('Checked real #1135 forecast and Ring output, keyboard and touch disclosures, phone fits at 320/390/768 CSS px, 1,017 paginated measurements, live launch packet equality and paused refusal');
} catch (error) {
  for (const page of browser.contexts().flatMap(context => context.pages())) {
    await screenshot(page, 'browser-failed-' + page.viewportSize().width).catch(() => {});
  }
  const saved = spawnSync('tar', ['-czf', join(output, '.studio-release-retry.tgz'), '-C', 'resources/studio',
    'js', 'compute/runtime', 'preview.js', 'preview-worker.js', 'airplay.js']);
  if (saved.status !== 0) console.error(saved.stderr?.toString());
  throw error;
} finally {
  await browser.close();
  host.stdin.end();
}
