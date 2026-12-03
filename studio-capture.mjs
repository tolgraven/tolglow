import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {createInterface} from 'node:readline';
import {chromium} from 'playwright-core';

const [output] = process.argv.slice(2);
const host = spawn('java', ['-Djava.awt.headless=true', '-cp', process.env.TOL850_CLASSPATH,
  'clojure.main', 'studio-capture.clj'], {stdio: ['pipe', 'pipe', 'inherit']});
const lines = createInterface({input: host.stdout})[Symbol.asyncIterator]();
async function command(time) {
  if (time) host.stdin.write(String(time) + '\n');
  for (;;) {
    const {done, value} = await lines.next();
    assert.ok(!done, 'The preview host exited');
    if (value.startsWith('LOOK-QA ')) return JSON.parse(value.slice('LOOK-QA '.length));
  }
}

const browser = await chromium.launch({executablePath: '/usr/bin/chromium'});
try {
  const first = await command();
  const origin = 'http://127.0.0.1:' + first.port;
  const browserPage = await browser.newPage({viewport: {width: 1440, height: 1050}});
  const pageErrors = [];
  browserPage.on('pageerror', error => pageErrors.push(error.message));
  const sha = bytes => createHash('sha256').update(bytes).digest('hex');
  const assets = {};
  for (const asset of ['/studio/js/main.js', '/studio/compute/runtime/transport.js']) {
    const response = await fetch(origin + asset);
    assert.ok(response.ok);
    assets[asset] = sha(Buffer.from(await response.arrayBuffer()));
    assert.equal(assets[asset], sha(await readFile('resources' + asset)));
  }
  await browserPage.goto(origin + '/debug');
  await browserPage.getByRole('button', {name: 'Agent observation'}).click();
  const reports = [];
  async function readLook(expected, screenshot) {
    const response = browserPage.waitForResponse(r => new URL(r.url()).pathname === '/api/agent/observation');
    await browserPage.getByRole('button', {name: 'Read snapshot', exact: true}).click();
    const envelope = await (await response).json();
    assert.deepEqual(envelope.look, expected.look);
    const pre = browserPage.locator('[aria-label="Snapshot JSON"]');
    await browserPage.getByRole('combobox', {name: 'Snapshot section'}).selectOption('look');
    await pre.filter({hasText: '"budget_use_w"'}).waitFor();
    assert.deepEqual(JSON.parse(await pre.innerText()), expected.look);
    assert.equal(await browserPage.evaluate(() => document.documentElement.scrollWidth - innerWidth), 0);
    const group = screenshot.includes('after-edit') ? 'spatial-right-3' : 'spatial-left-1';
    await pre.evaluate((el, id) => {
      const row = el.innerText.split('\n').findIndex(line => line.includes('"' + id + '"'));
      const lineHeight = Number.parseFloat(getComputedStyle(el).lineHeight);
      el.scrollTop = Math.max(0, (row - 1) * lineHeight);
    }, group);
    await browserPage.screenshot({path: join(output, screenshot), animations: 'disabled'});
    reports.push({frame: expected.look.frame, token: envelope.token, look: expected.look});
  }
  const counts = look => Object.fromEntries(
    Object.entries(look.groups.rows).map(([id, row]) => [id, row[0]]));
  assert.equal(first.look.v, 3);
  assert.deepEqual(counts(first.look), {
    'spatial-left-1': 69, 'spatial-left-3': 1, 'spatial-left-5': 2, 'spatial-right-1': 70, 'spatial-unpositioned': 1,
  });
  assert.ok(first.look.groups.rows['spatial-left-5'][8] > 0);
  await readLook(first, 'studio-spatial-look.png');
  const next = await command(625);
  assert.deepEqual(counts(next.look), {
    'spatial-left-1': 69, 'spatial-left-5': 2, 'spatial-right-1': 70, 'spatial-right-3': 1, 'spatial-unpositioned': 1,
  });
  assert.equal(next.look.groups.rows['spatial-left-5'][8], 0);
  await readLook(next, 'studio-spatial-look-after-edit.png');
  console.log(JSON.stringify({before: counts(first.look), after: counts(next.look)}));
  assert.deepEqual(pageErrors, []);
  await writeFile(join(output, 'browser-look.json'), JSON.stringify({assets, reads: reports}, null, 2) + '\n');
} finally {
  await browser.close();
  host.stdin.end();
}
