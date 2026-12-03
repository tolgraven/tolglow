const assert = require('node:assert/strict');
const {createHash} = require('node:crypto');
const {readFile, writeFile} = require('node:fs/promises');
const {join} = require('node:path');
const {chromium} = require('playwright-core');

async function verify() {
  const [, , readyPath, output, bundleHash, opensPath] = process.argv;
  const {origin, checkpoint} = JSON.parse(await readFile(readyPath, 'utf8'));
  const browser = await chromium.launch({executablePath: '/usr/bin/chromium', args: ['--no-sandbox', '--enable-unsafe-swiftshader']});
  const errors = [];
  const edits = [];
  async function state() {
    const response = await fetch(`${origin}/api/state`);
    assert.equal(response.status, 200);
    return response.json();
  }
  async function opened() {
    return (await readFile(opensPath, 'utf8')).trim().split('\n').filter(Boolean);
  }
  try {
    const page = await browser.newPage({viewport: {width: 1150, height: 780}});
    page.on('pageerror', error => errors.push(error.message));
    page.on('request', request => {
      if (request.method() === 'POST' && new URL(request.url()).pathname === '/api/video-mapping') {
        edits.push(request.postData());
      }
    });
    const bundle = page.waitForResponse(response => new URL(response.url()).pathname === '/studio/js/main.js');
    await page.goto(`${origin}/rig`, {waitUntil: 'domcontentloaded'});
    assert.equal(createHash('sha256').update(await (await bundle).body()).digest('hex'), bundleHash);
    await page.locator('#connection-dot.connected').waitFor({state: 'attached'});
    await page.locator('#restore-show').click();
    const dialog = page.getByRole('dialog', {name: 'Show checkpoints'});
    await dialog.getByRole('region', {name: 'Checkpoint timeline'}).getByRole('button', {name: /Restore checkpoint from/}).click();
    assert.deepEqual(await opened(), []);
    const restored = page.waitForResponse(response => response.request().method() === 'POST' &&
      new URL(response.url()).pathname === '/api/show/checkpoints/restore');
    await dialog.getByRole('button', {name: 'Restore checkpoint', exact: true}).click();
    const response = await restored;
    assert.equal(response.status(), 200);
    assert(response.request().postData().includes(checkpoint));
    await dialog.getByText('Restored timeline checkpoint.', {exact: true}).waitFor();
    await dialog.getByRole('button', {name: 'Close show checkpoints'}).click();
    const video = page.getByRole('region', {name: 'Video strip mapping'});
    const retained = video.getByRole('listitem').filter({hasText: 'saved-feed.tgvf'});
    const connect = retained.getByRole('button', {name: 'Connect saved-feed.tgvf'});
    await connect.waitFor();
    const beforeFrame = (await state())['frame-number'];
    await page.waitForFunction(async frame => (await (await fetch('/api/state')).json())['frame-number'] >= frame + 12,
      beforeFrame, {timeout: 10000});
    const heldState = await state();
    assert.deepEqual(heldState.video['held-sources'], ['saved-feed']);
    assert.deepEqual(heldState.settings.video.sources['saved-feed'], {kind: 'feed', file: 'saved-feed.tgvf'});
    assert.deepEqual(await opened(), []);
    assert.equal(edits.length, 0);
    await video.screenshot({path: join(output, 'saved-video-awaits-connection.png')});
    await connect.click();
    await connect.waitFor({state: 'detached'});
    await page.waitForFunction(async () => (await (await fetch('/api/state')).json()).video.sources
      .some(source => source.id === 'saved-feed' && source['connected?'] && !source['stale?']));
    await video.getByText(/^live$/, {exact: true}).waitFor();
    const connectedState = await state();
    assert.deepEqual(await opened(), ['saved-feed']);
    assert.equal(edits.length, 1);
    assert.match(edits[0], /activate-source/);
    assert(!connectedState.video['held-sources']);
    assert.deepEqual(errors, []);
    await video.screenshot({path: join(output, 'saved-video-connected.png')});
    await writeFile(join(output, 'video-receipt.json'), JSON.stringify({
      tolglow: process.env.TOLGLOW_TIMELINE_REVISION,
      afterglow: process.env.TOLGLOW_TIMELINE_AFTERGLOW,
      bundleHash, checkpoint, opensBeforeConnect: 0, opensAfterConnect: await opened(),
      advancedFramesBeforeConnect: heldState['frame-number'] - beforeFrame, errors
    }, null, 2));
  } finally {
    await browser.close();
  }
}
verify().catch(error => { console.error(error); process.exitCode = 1; });
