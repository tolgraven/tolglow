import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {resolve} from 'node:path';
import {writeFile} from 'node:fs/promises';
const require = createRequire(resolve('package.json'));
const {chromium} = require('playwright-core');
const [origin, output] = process.argv.slice(2);
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--no-sandbox', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']
});

async function newEditor(direct) {
  const page = await browser.newPage({viewport: {width: 1340, height: 1100}, reducedMotion: 'reduce'});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.addInitScript(direct => {
    Object.defineProperty(document, 'hasFocus', {value() { return true; }});
    if (direct) Object.defineProperty(OffscreenCanvas.prototype, 'transferToImageBitmap', {value: undefined});
  }, direct);
  await page.goto(origin + '/rig');
  await page.getByRole('region', {name: 'Three dimensional rig and movement editor'}).waitFor();
  return {page, errors};
}

function waitForSleeve(page, threshold) {
  return page.waitForFunction(({revision, dark}) => {
    const engine = document.querySelector('#rig-preview')?.tolglowPreview;
    const snapshot = engine?.snapshot;
    const rgba = snapshot?.output?.pixels?.rgba;
    const mesh = engine?.content?.getObjectByName('diffuser:A');
    if (!engine?.ready || !rgba || !mesh || (revision != null && snapshot.revision <= revision)) return;
    const xyz = mesh.geometry.attributes.color;
    const ids = snapshot.rig.fixtures.filter(f => f['pixel-layout-id'] === 'A').map(f => f.id);
    const unkeyed = snapshot.rig.fixtures.findIndex(f => f['pixel-layout-id'] === 'C' && !Object.hasOwn(snapshot.output.values, f.id));
    const b = xyz.getZ(xyz.count - 1);
    if (dark && b !== 0) throw Error('Draft A terminal pixel received blue ' + b);
    return {revision: snapshot.revision, frameNumber: snapshot['frame-number'], aIds: ids,
      count: rgba.length / 4, a2: Array.from(rgba.subarray(8, 12)), b0: Array.from(rgba.subarray(12, 16)),
      unkeyed: {id: snapshot.rig.fixtures[unkeyed]?.id, color: Array.from(rgba.subarray(unkeyed * 4, unkeyed * 4 + 3))}, keyedCount: Object.keys(snapshot.output.values || {}).length,
      endpoint: [xyz.getX(xyz.count - 1), b]};
  }, threshold, {timeout: 25000}).then(handle => handle.jsonValue());
}

try {
  const {page: first, errors: firstErrors} = await newEditor(true);
  const width = first.locator('#room-width');
  await width.fill('13');
  await width.press('Tab');
  await first.getByText('Unsaved rig draft', {exact: true}).waitFor();
  await first.locator('#rig-preview').scrollIntoViewIfNeeded();
  const before = await waitForSleeve(first, {});
  console.log('Before repatch', JSON.stringify(before));
  assert.equal(before.count, 142);
  assert.equal(before.aIds.length, 3);
  assert.equal(before.a2[0], 1);
  assert.equal(before.keyedCount, 128);

  const {page: second, errors: secondErrors} = await newEditor(false);
  await second.getByRole('button', {name: 'Pixel layouts', exact: true}).click();
  const layout = second.getByRole('combobox', {name: 'Pixel layout', exact: true});
  const count = second.getByRole('spinbutton', {name: 'Pixels', exact: true});
  for (const [id, size] of [['A', '2'], ['B', '3']]) {
    await layout.selectOption(id);
    await count.fill(size);
    await count.press('Enter');
  }
  const saved = second.waitForResponse(r => new URL(r.url()).pathname === '/api/rig' && r.request().method() === 'POST');
  await second.getByRole('button', {name: 'Save rig layout', exact: true}).click();
  assert.ok((await saved).ok());
  await second.getByText('Rig saved', {exact: true}).waitFor({timeout: 25000});
  await first.bringToFront();
  await first.locator('#rig-preview').scrollIntoViewIfNeeded();
  const after = await waitForSleeve(first, {revision: before.revision, dark: true});
  console.log('After repatch', JSON.stringify(after));
  assert.equal(after.count, 142);
  assert.deepEqual(after.aIds, before.aIds);
  assert.deepEqual(after.a2, [0, 0, 0, 4]);
  assert.deepEqual(after.b0.slice(0, 3), [0, 0, 1]);
  assert.match(after.unkeyed.id, /^C-head-/);
  assert.deepEqual(after.unkeyed.color, [0, 0, 1]);
  assert.equal(after.keyedCount, 128);
  assert.ok(Math.abs(after.endpoint[0] - .16) < 1e-6);
  await first.getByText('Unsaved rig draft', {exact: true}).waitFor();
  assert.deepEqual(firstErrors, []);
  assert.deepEqual(secondErrors, []);
  await writeFile(output, JSON.stringify({before, after}, null, 2) + '\n');
} finally {
  await browser.close();
}
