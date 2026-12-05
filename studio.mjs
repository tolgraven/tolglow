import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile, rename, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright-core';

const [control, output] = process.argv.slice(2);
const origin = 'http://127.0.0.1:' + (await readFile(join(control, 'port'), 'utf8')).trim();
const observationPath = '/api/agent/observation';
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--disable-dev-shm-usage', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']
});
const page = await browser.newPage({viewport: {width: 1360, height: 950}});
page.setDefaultTimeout(15000);
const errors = [];
page.on('pageerror', error => errors.push(error.message));

const writeJson = (file, value) => writeFile(file, JSON.stringify(value, null, 2) + '\n');

async function signal(name, payload) {
  const file = join(control, `browser-${name}.json`);
  await writeJson(file + '.tmp', payload);
  await rename(file + '.tmp', file);
}

async function awaitStage(name) {
  for (let attempt = 0; attempt < 300; ++attempt) {
    try {
      return JSON.parse(await readFile(join(control, `${name}.json`), 'utf8'));
    } catch (error) {
      if (error.code !== 'ENOENT') throw error;
      await delay(50);
    }
  }
  throw new Error(`Timed out waiting on ${name}`);
}

async function read(button) {
  const pending = page.waitForResponse(response => new URL(response.url()).pathname === observationPath);
  await page.getByRole('button', {name: button, exact: true}).click();
  const response = await pending;
  assert.equal(response.status(), 200);
  assert.equal(response.request().method(), 'GET');
  const document = await response.json();
  const region = document.kind === 'snapshot' ? 'Snapshot' : 'Latest delta';
  const token = page.getByRole('region', {name: region, exact: true}).locator('dl > div')
    .filter({has: page.locator('dt').filter({hasText: /^Token$/})});
  await token.getByText(document.token, {exact: true}).waitFor();
  return {document, params: new URL(response.url()).searchParams};
}

const panel = page.getByRole('region', {name: 'Agent observation', exact: true});
const section = page.getByRole('combobox', {name: 'Snapshot section'});
const snapshotText = page.locator('[aria-label="Snapshot JSON"]');
const deltaText = page.locator('[aria-label="Delta JSON"]');

async function snap(stage, expected) {
  const {document, params} = await read('Read snapshot');
  assert.equal(document.schema, 'tolglow-agent-obs/1');
  assert.equal(document.kind, 'snapshot');
  assert.equal(document.profile, 'full');
  assert.equal(document.digest, expected.digest);
  assert.equal(document.id.frame, expected.id.frame);
  assert.deepEqual(document.humans, expected.humans);
  await section.selectOption('humans');
  await snapshotText.filter({hasText: '"blackout"'}).waitFor();
  assert.deepEqual(JSON.parse(await snapshotText.innerText()), document.humans);
  await writeJson(join(output, `studio-${stage}.json`), document);
  await panel.screenshot({path: join(output, `${stage}.png`), animations: 'disabled'});
  return {session: params.get('session'), token: document.token, holds: document.humans.holds};
}

async function delta(stage, base, expected) {
  const {document, params} = await read('Read delta');
  assert.equal(document.kind, 'delta');
  assert.equal(document.base, base.token);
  assert.equal(params.get('base'), base.token);
  assert.equal(params.get('session'), base.session);
  assert.equal(document.digest, expected.digest);
  assert.ok(document.wake.includes('human'), JSON.stringify(document.wake));
  assert.ok(document.changes.some(([, path]) => path[0] === 'humans' && (path.length === 1 || path[1] === 'holds')),
    JSON.stringify(document.changes));
  assert.deepEqual(JSON.parse(await deltaText.innerText()), document);
  await writeJson(join(output, `studio-${stage}-delta.json`), document);
}

try {
  const digest = bytes => createHash('sha256').update(bytes).digest('hex');
  const script = await (await fetch(origin + '/studio/js/main.js')).arrayBuffer();
  assert.equal(digest(Buffer.from(script)), digest(await readFile('resources/studio/js/main.js')));
  await page.goto(origin + '/debug');
  await page.getByRole('button', {name: 'Agent observation', exact: true}).click();
  await page.getByRole('combobox', {name: 'Profile', exact: true}).selectOption('full');
  const expectedActive = JSON.parse(await readFile(join(output, 'repl-active.json'), 'utf8'));
  const active = await snap('active', expectedActive);
  assert.deepEqual(active.holds.map(row => ({...row, dest: row.dest.substring(row.dest.lastIndexOf('/') + 1)})), [
    {dest: 'accent', target: 'param', by: 'push-3', since_beat: 1},
    {dest: 'level', target: 'param', by: 'repl', since_beat: 2, released_beat: 2, until_beat: 8}
  ]);
  await signal('active', active);

  const expectedReleased = await awaitStage('released');
  await delta('released', active, expectedReleased);
  const released = await snap('released', expectedReleased);
  assert.deepEqual(released.holds, [{...active.holds[0], released_beat: 4, until_beat: 8}, active.holds[1]]);
  await signal('released', released);

  const expectedExpired = await awaitStage('expired');
  await delta('expired', released, expectedExpired);
  await deltaText.evaluate(element => {
    const lines = element.textContent.split('\n');
    const holdsLine = lines.findIndex(line => line.trim() === '"humans",');
    if (holdsLine > 4) element.scrollTop = (holdsLine - 4) * element.scrollHeight / lines.length;
  });
  await panel.screenshot({path: join(output, 'expiry-delta.png'), animations: 'disabled'});
  const expired = await snap('expired', expectedExpired);
  assert.deepEqual(expired.holds, []);
  assert.deepEqual(errors, []);
  await signal('expired', expired);
  console.log('Chromium rendered committed holds at touch, release and expiry. Studio and REPL digests matched at all three stages. Studio rendered release and expiry deltas from the prior snapshots.');
} finally {
  await browser.close();
}
