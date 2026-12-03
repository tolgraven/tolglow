import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {createInterface} from 'node:readline';
import {chromium} from 'playwright-core';

const [output] = process.argv.slice(2);
const host = spawn('java', ['-Djava.awt.headless=true', '-cp', process.env.TOL850_CLASSPATH,
  'clojure.main', join(output, 'studio-capture.clj')], {stdio: ['pipe', 'pipe', 'inherit']});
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
try {
  const start = await command();
  const origin = 'http://127.0.0.1:' + start.port;
  const page = await browser.newPage({viewport: {width: 1440, height: 1090}});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  const asset = '/studio/js/main.js';
  const sha = bytes => createHash('sha256').update(bytes).digest('hex');
  const bundle = Buffer.from(await (await page.request.get(origin + asset)).body());
  assert.equal(sha(bundle), sha(await readFile('resources' + asset)));
  await page.goto(origin + '/debug');
  await page.getByRole('button', {name: 'Agent observation'}).click();
  const controls = page.getByRole('region', {name: 'Candidate look', exact: true});
  const preview = controls.getByRole('button', {name: 'Preview cue'});
  await controls.getByLabel('Cue ID').fill('wash');
  await controls.getByLabel('Bars ahead').fill('1');
  await preview.click();
  const changeOutput = controls.getByLabel('Candidate look changes');
  await changeOutput.waitFor();
  const uiChanges = JSON.parse(await changeOutput.innerText());
  assert.deepEqual(uiChanges, start.forecast.changes);
  const response = await page.request.post(origin + '/api/agent/observation/preview', {
    data: {'cue-id': 'wash', offsets: [{bars: 1}]},
  });
  assert.equal(response.status(), 200);
  assert.equal(response.headers()['cache-control'], 'no-store');
  assert.deepEqual(await response.json(), start.forecast);
  await controls.getByText('Measured looks', {exact: true}).click();
  const uiLooks = JSON.parse(await controls.getByLabel('Measured looks JSON').innerText());
  assert.deepEqual(uiLooks, {baseline: start.forecast.baseline, candidate: start.forecast.candidate});
  await controls.getByText('Measured looks', {exact: true}).click();
  const wash = uiChanges.find(([, path]) => path[1] === 'groups' && path[3] === 'wash');
  assert.ok(wash, 'The candidate changes the patched wash group');
  await controls.scrollIntoViewIfNeeded();
  await changeOutput.evaluate(el => {
    const lines = el.innerText.split('\n');
    const row = lines.findIndex(line => line.includes('"wash"'));
    el.scrollTop = Math.max(0, (row - 7) * Number.parseFloat(getComputedStyle(el).lineHeight));
  });
  await page.screenshot({path: join(output, 'studio-candidate-look.png'), animations: 'disabled'});
  const after = await command('launch');
  assert.equal(after.previewPackets, 0);
  assert.deepEqual(after.actualPacket, start.candidatePacket);
  assert.notDeepEqual(start.baselinePacket, after.actualPacket);
  const liveResponse = page.waitForResponse(r => new URL(r.url()).pathname === '/api/agent/observation');
  await page.getByRole('button', {name: 'Read snapshot', exact: true}).click();
  assert.deepEqual((await (await liveResponse).json()).look, after.committed);
  await page.getByRole('combobox', {name: 'Snapshot section'}).selectOption('look');
  const snapshot = page.getByLabel('Snapshot JSON');
  await snapshot.filter({hasText: '"wash"'}).waitFor();
  assert.deepEqual(JSON.parse(await snapshot.innerText()), after.committed);
  await snapshot.scrollIntoViewIfNeeded();
  await page.screenshot({path: join(output, 'studio-committed-candidate.png'), animations: 'disabled'});
  await controls.getByLabel('Cue ID').fill('~0123456789ab');
  await preview.click();
  await controls.getByText('~0123456789ab names no cue in the committed show', {exact: false}).waitFor();
  await controls.getByLabel('Cue ID').fill('wash');
  const stopped = await command('pause');
  assert.equal(stopped.refusal.reason, 'forecast-transport-stopped');
  await preview.click();
  await controls.getByText('Preview unavailable · forecast-transport-stopped', {exact: true}).waitFor();
  await controls.scrollIntoViewIfNeeded();
  await page.screenshot({path: join(output, 'studio-candidate-paused.png'), animations: 'disabled'});
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth), 0);
  assert.deepEqual(errors, []);
  const receipt = {asset: sha(bundle), forecast: start.forecast, uiChanges, uiLooks,
    committed: after.committed, baselinePacket: start.baselinePacket,
    forecastPacket: start.candidatePacket, committedPacket: after.actualPacket,
    previewPackets: after.previewPackets, paused: stopped.refusal};
  await writeFile(join(output, 'browser-and-dmx.json'), JSON.stringify(receipt, null, 2) + '\n');
  console.log(JSON.stringify({frames: [start.forecast.id.frame, after.committed.frame],
    changes: uiChanges.length, fullPacketBytes: after.actualPacket.length,
    previewPackets: after.previewPackets, observedRefusal: stopped.refusal.reason}));
} finally {
  await browser.close();
  host.stdin.end();
}
