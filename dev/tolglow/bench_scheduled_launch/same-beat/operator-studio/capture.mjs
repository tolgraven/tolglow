import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {access, mkdir, readFile, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join, resolve} from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
const {chromium} = createRequire(resolve('package.json'))('playwright-core');

const [origin, output, mode] = process.argv.slice(2);
const useOperatorForm = mode === 'operator-form';
const observationPath = '/api/agent/observation';
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--disk-cache-size=1048576', '--disable-gpu-shader-disk-cache'],
});
const page = await browser.newPage({viewport: {width: 1200, height: 820}, colorScheme: 'dark',
  locale: 'en-US', timezoneId: 'UTC', reducedMotion: 'reduce'});
const errors = [];
page.on('pageerror', error => errors.push(error.message));
await mkdir(output, {recursive: true});

const snapshot = page.getByRole('region', {name: 'Snapshot', exact: true});
const snapshotText = snapshot.getByLabel('Snapshot JSON');
const section = snapshot.getByRole('combobox', {name: 'Snapshot section'});
const readback = {};

async function save(name, data) {
  await writeFile(join(output, name), JSON.stringify(data, null, 2) + '\n');
}

async function frame(name, locator = page) {
  await locator.screenshot({path: join(output, name + '.png'), animations: 'disabled', caret: 'hide'});
}

async function read(button) {
  const reply = page.waitForResponse(response => new URL(response.url()).pathname === observationPath);
  await page.getByRole('button', {name: button, exact: true}).click();
  const response = await reply;
  assert.ok(response.ok());
  assert.equal(response.request().method(), 'GET');
  const document = await response.json();
  const region = button === 'Read snapshot' ? snapshot : page.getByRole('region', {name: 'Latest delta'});
  await region.getByText(document.token, {exact: true}).waitFor();
  assert.equal(document.profile, 'compact');
  assert.equal(document.schema, 'tolglow-agent-obs/1');
  return document;
}

async function choose(document, sectionName) {
  await section.selectOption(sectionName);
  const expected = document[sectionName];
  await page.waitForFunction(({expected}) => {
    const content = document.querySelector('[aria-label="Snapshot JSON"]');
    try { return JSON.stringify(JSON.parse(content.textContent)) === JSON.stringify(expected); }
    catch { return false; }
  }, {expected});
  assert.deepEqual(JSON.parse(await snapshotText.innerText()), expected);
}

// Scroll within the app's JSON pane and verify the requested lines have room to render.
async function revealLines(...texts) {
  const visible = await snapshotText.evaluate((pre, strings) => {
    const text = pre.firstChild;
    const range = document.createRange();
    const bounds = needle => {
      const offset = text.textContent.indexOf(needle);
      if (offset < 0) throw Error(`Requested JSON line is absent: ${needle}`);
      range.setStart(text, offset);
      range.setEnd(text, offset + needle.length);
      return range.getBoundingClientRect();
    };
    const pane = pre.getBoundingClientRect();
    pre.scrollTop += Math.min(...strings.map(needle => bounds(needle).top)) - pane.top - 45;
    return strings.every(needle => {
      const line = bounds(needle);
      return line.top >= pane.top && line.bottom <= pane.bottom;
    });
  }, texts);
  assert.ok(visible, `Expected visible JSON lines ${texts.join(', ')}`);
}

async function waitForPost() {
  await writeFile(join(output, 'configured.ready'), 'ready\n');
  for (let attempt = 0; attempt < 100; attempt += 1) {
    try { await access(join(output, 'posted.ready')); return; }
    catch { await delay(100); }
  }
  throw Error('Timed out waiting for the committed agent post');
}

async function configure(limit) {
  const repl = page.getByRole('region', {name: 'Clojure REPL'});
  await page.getByRole('button', {name: 'Open Clojure REPL'}).click();
  await repl.getByLabel('Clojure source').fill(mode === 'baseline' ? '(+ 1 2)' :
    `(let [ack @(tolglow.show/configure-agent-launch-budget! runtime ${limit})]\n` +
    '  {:status (:status ack) :launches-per-beat (tolglow.show/agent-launch-limit runtime)})');
  await repl.getByRole('button', {name: 'Evaluate buffer'}).click();
  const result = mode === 'baseline' ? '3' : `{:status :accepted :launches-per-beat ${limit}}`;
  const receipt = repl.locator('.repl-value').filter({hasText: result});
  await receipt.waitFor();
  assert.equal(await receipt.innerText(), result);
  if (mode !== 'baseline') {
    await frame('02-operator-command');
    await writeFile(join(output, 'studio-repl-result.edn'), result + '\n');
  }
  await repl.getByRole('button', {name: 'Close REPL'}).click();
}

async function saveOperatorLimit(limit) {
  const liveTab = page.getByRole('button', {name: /^Live · /});
  if (await liveTab.isVisible()) await liveTab.click();
  const goals = page.getByRole('region', {name: 'Agent goals', exact: true});
  const input = goals.getByLabel('Launches per beat', {exact: true});
  const form = goals.getByRole('form', {name: 'Scheduled agent launches', exact: true});
  await input.waitFor();
  assert.equal(await input.inputValue(), '8');
  await form.scrollIntoViewIfNeeded();
  await input.fill(String(limit));
  await frame('01-operator-limit-edit');
  const reply = page.waitForResponse(response => new URL(response.url()).pathname === '/api/agent/launch-budget'
    && response.request().method() === 'POST');
  await form.getByRole('button', {name: 'Save limit', exact: true}).click();
  const settingsResponse = await reply;
  assert.ok(settingsResponse.ok());
  await writeFile(join(output, 'studio-limit-save-response.txt'), await settingsResponse.text());
  await form.getByText(`Configured: ${limit}`, {exact: true}).waitFor();
  assert.equal(await input.inputValue(), String(limit));
  await frame('02-operator-limit-saved');
  await frame('studio-operator-cap-detail', goals);
}

try {
  const state = await (await fetch(`${origin}/api/state`, {headers: {accept: 'application/json'}})).json();
  assert.equal(state.status.output.type, 'preview');
  const digest = bytes => createHash('sha256').update(bytes).digest('hex');
  const assetHashes = {};
  for (const path of ['/studio/js/main.js', '/studio/compute/runtime/transport.js', '/studio/agent-goals.css']) {
    const response = await fetch(origin + path);
    assert.ok(response.ok);
    assetHashes[path] = digest(Buffer.from(await response.arrayBuffer()));
    assert.equal(assetHashes[path], digest(await readFile('resources' + path)));
  }
  await page.goto(`${origin}/perform`);
  if (useOperatorForm) await saveOperatorLimit(3);
  await page.getByRole('link', {name: /Debug/}).first().click();
  await page.getByRole('button', {name: 'Agent observation'}).click();
  await page.getByText('Manual reads', {exact: true}).waitFor();
  await frame('00-agent-observation');
  const before = await read('Read snapshot');
  await choose(before, 'budgets');
  if (mode === 'baseline') {
    await configure(3);
    await frame('baseline-budgets');
  } else {
    assert.equal(before.budgets.sched.agent_launches_per_beat, useOperatorForm ? 3 : 8);
    if (useOperatorForm) {
      await waitForPost();
    } else {
      await revealLines('"agent_launches_per_beat": 8');
      await frame('01-default-cap');
      await configure(3);
    }
    const delta = await read('Read delta');
    assert.equal(delta.base, before.token);
    assert.ok(delta.wake.includes('sched'));
    assert.ok(JSON.stringify(delta.changes).includes(useOperatorForm ? 'over-budget' : 'agent_launches_per_beat'));
    if (!useOperatorForm) await waitForPost();
    const after = await read('Read snapshot');
    assert.equal(after.budgets.sched.agent_launches_per_beat, 3);
    assert.deepEqual(after.budgets.forecast.beats, [[240.5, 3, 0, null]]);
    await choose(after, 'budgets');
    await revealLines('"agent_launches_per_beat": 3');
    await frame('03-configured-cap');
    await choose(after, 'sched');
    assert.deepEqual(after.sched.upcoming.map(([beat, id, op]) => [id, beat, op]).sort(),
      [['back-light', 240.5, 'cue/launch'], ['beam-sweep', 240.5, 'cue/launch'], ['north-wash', 240.5, 'cue/launch']]);
    assert.deepEqual(after.sched.recent, [['low-fill', 'rejected', 'over-budget'], ['edge-light', 'rejected', 'over-budget']]);
    await revealLines('"low-fill"', '"edge-light"');
    await frame('04-scheduled-refusals');
    await frame('studio-over-budget-detail', snapshot);
    const apiState = await (await fetch(`${origin}/api/state`, {headers: {accept: 'application/json'}})).json();
    assert.deepEqual(apiState.schedule.upcoming.map(row => row['event-id']).sort(), ['back-light', 'beam-sweep', 'north-wash']);
    await save('studio-state-schedule.json', apiState.schedule);
    Object.assign(readback, {beforeToken: before.token, deltaToken: delta.token, afterToken: after.token});
    await save('observation-cap-delta.json', delta);
    await save('observation-after.json', {budgets: after.budgets, sched: after.sched});
    await page.getByRole('link', {name: /Perform/}).first().click();
    const cuesTab = page.getByRole('button', {name: 'Cues', exact: true});
    if (await cuesTab.isVisible()) await cuesTab.click();
    const scheduled = page.getByRole('region', {name: 'Scheduled events'});
    await scheduled.getByText('North wash · beat 240.5', {exact: true}).waitFor();
    assert.equal(await scheduled.locator('[data-event-id]').count(), 3);
    for (const title of ['Back light', 'Beam sweep']) {
      assert.ok(await scheduled.getByText(`${title} · beat 240.5`, {exact: true}).isVisible());
    }
    await frame('05-retained-scheduled', scheduled);
  }
  assert.deepEqual(errors, []);
  await save('browser-report.json', {chromium: browser.version(), view: '1200 × 820', output: state.status.output.type,
    assetHashes, ...readback});
} catch (error) {
  await frame('browser-failure').catch(() => {});
  throw error;
} finally { await browser.close(); }
