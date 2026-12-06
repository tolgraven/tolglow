// Run against the disposable preview host via lein run -m tolglow.qa.studio-browser agent-observation.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, output] = process.argv.slice(2);
const observationPath = '/api/agent/observation';
const observationURL = url => new URL(url).pathname === observationPath;
await mkdir(output, {recursive: true});
const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium'});
const results = {};

async function launchCue(cue) {
  const headers = {accept: 'application/json'};
  const state = await (await fetch(origin + '/api/state', {headers})).json();
  assert.equal(state.status.output.type, 'preview');
  const response = await fetch(origin + '/api/command', {
    method: 'POST',
    headers: {...headers, 'content-type': 'application/json'},
    body: JSON.stringify({
      op: 'cue/launch', 'cue-id': cue, 'command-id': crypto.randomUUID(),
      'runtime-id': state['runtime-id'], 'show-id': state['show-id'], epoch: state.epoch,
      source: {adapter: 'web', 'session-id': 'agent-observation-qa'}
    })
  });
  assert.ok(response.ok);
  assert.equal((await response.json()).status, 'accepted');
}

async function read(page, button) {
  const reply = page.waitForResponse(response => observationURL(response.url()));
  await page.getByRole('button', {name: button, exact: true}).click();
  const response = await reply;
  assert.ok(response.ok());
  assert.equal(response.request().method(), 'GET');
  const document = await response.json();
  const region = document.kind === 'snapshot' ? 'Snapshot' : 'Latest delta';
  const token = page.getByRole('region', {name: region, exact: true}).locator('dl > div')
    .filter({has: page.locator('dt').filter({hasText: /^Token$/})});
  await token.getByText(document.token, {exact: true}).waitFor();
  return {document, params: new URL(response.url()).searchParams};
}

async function verifySize(name, width, height, profile, cue) {
  const page = await browser.newPage({viewport: {width, height}, hasTouch: name !== 'desktop'});
  const errors = [];
  const requests = [];
  page.on('pageerror', error => errors.push(error.message));
  page.on('request', request => { if (observationURL(request.url())) requests.push(request.url()); });
  try {
    await page.goto(origin + '/debug');
    await page.getByRole('button', {name: 'Agent observation'}).press('Enter');
    const profileSelect = page.getByRole('combobox', {name: 'Profile'});
    await profileSelect.selectOption(profile);
    assert.ok(await page.getByText('Manual reads', {exact: true}).isVisible());
    assert.ok(await page.getByRole('button', {name: 'Read delta'}).isDisabled());
    assert.equal(requests.length, 0);
    if (name === 'desktop') {
      await page.locator('.debug-observation-tools').evaluate(node => node.scrollIntoView());
      await page.screenshot({path: join(output, 'forecast-00-ready.png')});
    }

    const snapshot = await read(page, 'Read snapshot');
    const snapshotRegion = page.getByRole('region', {name: 'Snapshot', exact: true});
    const snapshotText = page.locator('[aria-label="Snapshot JSON"]');
    const section = page.getByRole('combobox', {name: 'Snapshot section'});
    assert.equal(snapshot.document.schema, 'tolglow-agent-obs/1');
    assert.equal(snapshot.document.kind, 'snapshot');
    assert.equal(snapshot.document.profile, profile);
    assert.deepEqual(JSON.parse(await snapshotText.innerText()), snapshot.document.clock);
    await section.selectOption('');
    await snapshotText.filter({hasText: '"schema"'}).waitFor();
    assert.deepEqual(JSON.parse(await snapshotText.innerText()), snapshot.document);
    await section.selectOption('clock');
    await snapshotText.filter({hasNotText: '"schema"'}).waitFor();
    if (name === 'desktop') await page.screenshot({path: join(output, 'forecast-01-snapshot.png')});
    if (profile === 'tick') {
      assert.equal(snapshot.document.budgets?.forecast, undefined);
    } else {
      await section.selectOption('budgets');
      await snapshotText.filter({hasText: '"forecast"'}).waitFor();
      const budgets = JSON.parse(await snapshotText.innerText());
      assert.deepEqual(budgets, snapshot.document.budgets);
      assert.deepEqual(budgets.forecast.beats, [[200.5, 1, 1, null]]);
      assert.equal(budgets.forecast.calibration, null);
      await writeFile(join(output, `forecast-${name}.json`), JSON.stringify(budgets.forecast, null, 2) + '\n');
      if (name === 'desktop') {
        await snapshotRegion.screenshot({path: join(output, 'forecast-desktop.png')});
        await page.screenshot({path: join(output, 'forecast-02-budgets.png')});
      }
      await section.selectOption('clock');
    }
    for (const reason of snapshot.document.wake) assert.ok(await snapshotRegion.getByText(reason, {exact: true}).isVisible());
    assert.ok(await page.getByText(snapshot.params.get('session'), {exact: true}).isVisible());
    assert.equal(snapshot.params.get('base'), null);
    if (name === 'desktop') await page.screenshot({path: join(output, 'snapshot-desktop.png')});

    await launchCue(cue);
    const delta = await read(page, 'Read delta');
    const deltaRegion = page.getByRole('region', {name: 'Latest delta'});
    assert.equal(delta.document.kind, 'delta');
    assert.equal(delta.params.get('session'), snapshot.params.get('session'));
    assert.equal(delta.params.get('base'), snapshot.document.token);
    assert.equal(delta.document.base, snapshot.document.token);
    assert.ok(delta.document.wake.includes('run'));
    assert.ok(delta.document.changes.some(([, path]) => path[0] === 'run'));
    for (const reason of delta.document.wake) assert.ok(await deltaRegion.getByText(reason, {exact: true}).isVisible());
    assert.deepEqual(JSON.parse(await page.locator('[aria-label="Delta JSON"]').innerText()), delta.document);
    assert.equal(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth), 0);
    await page.screenshot({path: join(output, `delta-${name}.png`), fullPage: true});

    const next = await read(page, 'Read delta');
    assert.equal(next.params.get('base'), delta.document.token);
    const otherProfile = profile === 'compact' ? 'tick' : 'compact';
    await profileSelect.selectOption(otherProfile);
    await page.getByRole('button', {name: 'Read delta', disabled: true}).waitFor();
    assert.equal(requests.length, 3);
    assert.ok(await page.getByRole('button', {name: 'Read delta'}).isDisabled());
    await page.getByRole('button', {name: 'Event feed'}).click();
    await page.getByRole('button', {name: 'Agent observation'}).click();
    const fresh = await read(page, 'Read snapshot');
    assert.equal(fresh.params.get('profile'), 'compact');
    assert.notEqual(fresh.params.get('session'), snapshot.params.get('session'));
    assert.equal(fresh.params.get('base'), null);
    assert.equal(requests.length, 4);
    assert.deepEqual(errors, []);

    results[name] = {width, height, profile, requests: requests.length,
      snapshot: snapshot.document.token, delta: delta.document.token, wake: delta.document.wake,
      changes: delta.document.changes.length};
  } finally { await page.close(); }
}

try {
  const digest = bytes => createHash('sha256').update(bytes).digest('hex');
  for (const path of ['/studio/js/main.js', '/studio/compute/runtime/transport.js']) {
    const response = await fetch(origin + path);
    assert.ok(response.ok);
    assert.equal(digest(Buffer.from(await response.arrayBuffer())), digest(await readFile('resources' + path)));
  }
  await verifySize('desktop', 1440, 960, 'compact', 'sweep');
  await verifySize('tablet', 820, 1180, 'full', 'breathe');
  await verifySize('phone', 390, 844, 'tick', 'spot');
  await writeFile(join(output, 'browser-report.json'), JSON.stringify(results, null, 2) + '\n');
  console.log(JSON.stringify(results, null, 2));
} finally { await browser.close(); }
