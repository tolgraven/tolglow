const assert = require('node:assert/strict');
const {createHash} = require('node:crypto');
const {readFile, writeFile, mkdtemp, rm} = require('node:fs/promises');
const {tmpdir} = require('node:os');
const {execFile} = require('node:child_process');
const {promisify} = require('node:util');
const {join} = require('node:path');
const {chromium} = require('playwright-core');

async function writeRecording(frames, output) {
  assert(frames.length >= 8, 'Chromium did not record the restore interaction');
  const directory = await mkdtemp(join(tmpdir(), 'tolglow-timeline-recording-'));
  try {
    const clip = [];
    for (const [index, frame] of frames.entries()) {
      const name = `frame-${index}.jpg`;
      await writeFile(join(directory, name), Buffer.from(frame.data, 'base64'));
      const next = frames[index + 1];
      const duration = next ? Math.max(0.03, Math.min(1.2, next.time - frame.time)) : 0.8;
      clip.push(`file '${name}'`, `duration ${duration.toFixed(3)}`);
    }
    clip.push(`file 'frame-${frames.length - 1}.jpg'`);
    const source = join(directory, 'frames.ffconcat');
    await writeFile(source, ['ffconcat version 1.0', ...clip].join('\n') + '\n');
    await promisify(execFile)('ffmpeg', ['-v', 'error', '-y', '-f', 'concat', '-safe', '1', '-i', source,
      '-filter_complex_threads', '1', '-filter_complex',
      'fps=10,split[a][b];[a]palettegen=stats_mode=diff[p];[b][p]paletteuse=dither=bayer:bayer_scale=5',
      '-loop', '0', join(output, 'checkpoint-timeline.gif')]);
  } finally {
    await rm(directory, {recursive: true, force: true});
  }
}

async function main() {
  const [, , readyPath, output, bundleHash] = process.argv;
  const {origin} = JSON.parse(await readFile(readyPath, 'utf8'));
  const browser = await chromium.launch({executablePath: '/usr/bin/chromium', args: ['--no-sandbox', '--enable-unsafe-swiftshader']});
  const errors = [];
  const restoreRequests = [];
  const pause = ms => new Promise(resolve => setTimeout(resolve, ms));

  async function api(path) {
    const response = await fetch(`${origin}/api/${path}`);
    assert.equal(response.status, 200, await response.clone().text());
    return response.json();
  }

  async function waitForCatalog() {
    for (let index = 0; index < 90; index++) {
      const status = await api('show/checkpoints');
      if (status.timeline.entries.length >= 2) return status;
      await pause(100);
    }
    throw Error('Expected at least two scheduled captures');
  }

  function stateValues(state) {
    const ice = Object.values(state.instances).find(instance => instance['cue-id'] === 'ice');
    return [state.master, ice?.params?.level, state['operator-history']['current-id'],
      state['operator-history'].nodes.map(node => [node.id, node['parent-id']])];
  }

  try {
    const page = await browser.newPage({viewport: {width: 1040, height: 740}});
    page.setDefaultTimeout(15000);
    page.on('pageerror', error => errors.push(error.message));
    page.on('request', request => {
      if (request.method() === 'POST' && new URL(request.url()).pathname === '/api/show/checkpoints/restore') {
        restoreRequests.push(request.postData());
      }
    });
    const asset = page.waitForResponse(response => new URL(response.url()).pathname === '/studio/js/main.js');
    await page.goto(`${origin}/perform`, {waitUntil: 'domcontentloaded'});
    assert.equal(createHash('sha256').update(await (await asset).body()).digest('hex'), bundleHash);
    await page.locator('#connection-dot.connected').waitFor({state: 'attached'});
    const initial = await waitForCatalog();
    const [newer] = initial.timeline.entries;
    const older = initial.timeline.entries.at(-1);
    const before = stateValues(await api('state'));
    assert.deepEqual(before.slice(0, 3), [0.76, 0.78, 1]);

    const dialog = page.getByRole('dialog', {name: 'Show checkpoints'});
    const timeline = dialog.getByRole('region', {name: 'Checkpoint timeline'});
    const restoreRow = entry => timeline.getByRole('listitem').filter({has: page.locator(`time[datetime="${new Date(entry['captured-at-ms']).toISOString()}"]`)});
    const choose = entry => restoreRow(entry).getByRole('button').click();
    const frame = name => page.screenshot({path: join(output, `${name}.png`), animations: 'disabled'});
    const postRestore = async entry => {
      await choose(entry);
      const response = page.waitForResponse(result => result.request().method() === 'POST' &&
        new URL(result.url()).pathname === '/api/show/checkpoints/restore');
      await dialog.getByRole('button', {name: 'Restore checkpoint', exact: true}).click();
      const http = await response;
      assert.equal(http.status(), 200, await http.text());
      await dialog.getByText('Restored timeline checkpoint.', {exact: true}).waitFor();
    };

    const cdp = await page.context().newCDPSession(page);
    const frames = [];
    cdp.on('Page.screencastFrame', frame => {
      frames.push({data: frame.data, time: frame.metadata.timestamp});
      void cdp.send('Page.screencastFrameAck', {sessionId: frame.sessionId}).catch(() => {});
    });
    await cdp.send('Page.startScreencast', {format: 'jpeg', quality: 82, maxWidth: 960, maxHeight: 680, everyNthFrame: 2});
    await page.locator('#restore-show').click();
    await timeline.waitFor();
    await restoreRow(older).waitFor();
    await frame('01-checkpoint-timeline');
    await pause(800);
    await choose(older);
    await dialog.getByText('This replaces the active show and its edit history, including unsaved changes.', {exact: false}).waitFor();
    assert.deepEqual(stateValues(await api('state')), before);
    assert.equal(restoreRequests.length, 0);
    await frame('02-confirm-earlier-checkpoint');
    await pause(900);
    await dialog.getByRole('button', {name: 'Cancel', exact: true}).click();
    assert.deepEqual(stateValues(await api('state')), before);
    assert.equal(restoreRequests.length, 0);

    await postRestore(older);
    await page.waitForFunction(() => document.querySelector('#master-value')?.textContent === '32%');
    const afterOlder = stateValues(await api('state'));
    assert.deepEqual(afterOlder, [0.32, 0.25, ...before.slice(2)]);
    assert(restoreRequests[0].includes(older.id));
    await frame('03-restored-earlier-checkpoint');
    await pause(1100);

    await postRestore(newer);
    await page.waitForFunction(() => document.querySelector('#master-value')?.textContent === '76%');
    const afterNewer = stateValues(await api('state'));
    assert.deepEqual(afterNewer, before);
    assert(restoreRequests[1].includes(newer.id));
    await frame('04-restored-later-checkpoint');
    await pause(1000);
    await dialog.getByRole('button', {name: 'Close show checkpoints'}).click();
    await page.getByRole('button', {name: 'Open operator history'}).click();
    await page.locator('[data-history-node="1"][aria-current="true"]').waitFor();
    await frame('05-operator-history');
    await pause(850);
    await cdp.send('Page.stopScreencast');
    await writeRecording(frames, output);

    const mobile = await browser.newPage({viewport: {width: 390, height: 820}, hasTouch: true});
    mobile.on('pageerror', error => errors.push(error.message));
    await mobile.goto(`${origin}/perform`, {waitUntil: 'domcontentloaded'});
    await mobile.locator('#connection-dot.connected').waitFor({state: 'attached'});
    await mobile.locator('#mobile-restore-show').click();
    await mobile.getByRole('region', {name: 'Checkpoint timeline'}).waitFor();
    assert.equal(await mobile.evaluate(() => document.documentElement.scrollWidth), 390);
    await mobile.screenshot({path: join(output, '06-timeline-390px.png'), animations: 'disabled'});
    assert.deepEqual(errors, []);

    await writeFile(join(output, 'browser-receipt.json'), JSON.stringify({
      tolglow: process.env.TOLGLOW_TIMELINE_REVISION,
      afterglow: process.env.TOLGLOW_TIMELINE_AFTERGLOW,
      bundleHash, older, newer, before, afterOlder, afterNewer,
      restoreRequests: restoreRequests.length, recordingFrames: frames.length,
      errors, desktopWidth: 1040, mobileWidth: 390
    }, null, 2));
  } finally {
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
