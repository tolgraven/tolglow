import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {createInterface} from 'node:readline';
import {chromium} from 'playwright-core';

const [output] = process.argv.slice(2);
const host = spawn('java', ['-Djava.awt.headless=true', '-cp', process.env.TOL850_CLASSPATH,
  'clojure.main', 'dev/studio/look-browser.clj'], {stdio: ['pipe', 'pipe', 'inherit']});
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
    if (screenshot === 'look-frame-next.png') {
      await pre.evaluate(el => { el.scrollTop = el.scrollHeight; });
    }
    await browserPage.screenshot({path: join(output, screenshot), animations: 'disabled'});
    reports.push({frame: expected.look.frame, token: envelope.token, look: expected.look});
  }
  await readLook(first, 'look-frame-first.png');
  const firstAim = first.look.groups.rows.moving[4].join();
  let next;
  for (let t = 625; t <= 1500; t += 125) {
    next = await command(t);
    if (next.look.groups.rows.moving[4].join() !== firstAim) break;
  }
  assert.notEqual(next.look.groups.rows.moving[4].join(), firstAim);
  await readLook(next, 'look-frame-next.png');
  assert.deepEqual(pageErrors, []);
  await writeFile(join(output, 'browser-look.json'), JSON.stringify({assets, reads: reports}, null, 2) + '\n');
} finally {
  await browser.close();
  host.stdin.end();
}
