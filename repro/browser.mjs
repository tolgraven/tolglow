import assert from 'node:assert/strict';
import {readFile, rename, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright-core';

const [origin, files] = process.argv.slice(2);
const expected = JSON.parse(await readFile(join(files, 'expected-spans.json'), 'utf8'));
const result = {};
const queryPath = '/api/translation/blocks/query';
const compactControls = process.env.TOL883_COMPACT_RIG === '1';
const sourceFile = process.env.TOL883_DEMO_LABELS === '1' ? 'demo-head-assignment-source.transit' : '2023-gig-wash-steps.transit';
const browser = await chromium.launch({executablePath: '/usr/bin/chromium', args: ['--disable-dev-shm-usage', '--no-first-run']});

async function ownerStep(step) {
  const pending = join(files, 'request.tmp');
  await writeFile(pending, step);
  await rename(pending, join(files, 'request'));
  for (let attempt = 0; attempt < 160; attempt++) {
    const receipt = await readFile(join(files, 'receipt'), 'utf8').catch(() => '');
    if (receipt.startsWith(step + ' ')) {
      assert.equal(receipt, step + ' ok', receipt);
      return;
    }
    await delay(50);
  }
  throw new Error('REPL receipt timed out for ' + step);
}

async function snapshot(panel, name) {
  await panel.evaluate(node => node.scrollIntoView({block: 'center', behavior: 'instant'}));
  await panel.screenshot({path: join(files, name + '.png'), animations: 'disabled'});
}

async function mapHeads(panel) {
  await panel.getByRole('searchbox', {name: 'Filter target layouts'}).fill('tube');
  for (const [index, row] of expected.report.entries()) {
    const sourceId = row['source-id'], target = row['target-layout-id'];
    const selector = panel.getByRole('combobox', {name: new RegExp(':' + sourceId + '$')});
    if (index > 0) {
      const previous = ':' + expected.report[index - 1]['target-layout-id'];
      await selector.locator(`option[value="${previous}"]`).waitFor({state: 'detached'});
    }
    await selector.selectOption(':' + target);
    await panel.getByText(`${index + 1} of 3 assigned`, {exact: true}).waitFor();
    await selector.locator(`option[value=":${target}"]:checked`).waitFor({state: 'attached'});
    assert.equal(await selector.inputValue(), ':' + target);
  }
  await panel.getByText('3 of 3 assigned', {exact: true}).waitFor();
}

async function inspect(panel, touch) {
  const button = panel.getByRole('button', {name: 'Inspect assignments', exact: true});
  await (touch ? button.tap() : button.press('Enter'));
  await panel.getByRole('status').filter({hasText: '3 mapped heads in the preview.'}).waitFor();
  for (const row of expected.report) {
    const area = panel.locator('.rig-translation-assignment').filter({hasText: ':' + row['source-id']});
    const target = row['target-layout-id'];
    await area.getByText(':' + target + ' · 10 pixels', {exact: true}).last().waitFor();
    const summary = area.locator('.rig-translation-spans summary');
    await (touch ? summary.tap() : summary.press('Enter'));
    for (const span of expected.spans[target]) {
      await area.getByText(`Universe ${span.universe} · ${span.start}–${span.end}`, {exact: true}).waitFor();
    }
  }
}

async function geometry(panel) {
  const result = await panel.evaluate(node => {
    const controls = [...node.querySelectorAll('summary,select,input[type="search"],button,.rig-translation-upload')];
    return {width: innerWidth, fits: node.scrollWidth <= node.clientWidth
      && node.getBoundingClientRect().right <= document.documentElement.clientWidth,
      minControlHeight: Math.min(...controls.map(el => el.getBoundingClientRect().height))};
  });
  assert.ok(result.fits && result.minControlHeight >= 44, JSON.stringify(result));
  return result;
}

async function cueGeometry(panel, profile) {
  const layout = await panel.evaluate(node => {
    const form = node.querySelector('.rig-translation-search').getBoundingClientRect();
    const cue = node.querySelector('.rig-translation-search + label').getBoundingClientRect();
    const wide = node.clientWidth >= 42 * parseFloat(getComputedStyle(document.documentElement).fontSize);
    return {wide, inline: Math.abs(form.top - cue.top) <= 1 && cue.left > form.right,
      stacked: cue.top >= form.bottom && Math.abs(form.width - cue.width) <= 1};
  });
  if (compactControls) {
    if (profile === 'desktop') assert.ok(layout.wide);
    if (profile === 'phone') assert.ok(!layout.wide);
    assert.ok(layout.wide ? layout.inline : layout.stacked, JSON.stringify(layout));
  }
  return layout;
}

try {
  for (const [profile, viewport, touch] of [
    ['desktop', {width: 1440, height: 900}, false],
    ['tablet', {width: 820, height: 1180}, true],
    ['phone', {width: 390, height: 844}, true],
  ]) {
    const page = await browser.newPage({viewport, hasTouch: touch});
    page.setDefaultTimeout(28000);
    const errors = [], posts = [], status = [], sockets = [];
    page.on('pageerror', error => errors.push(error.message));
    page.on('websocket', socket => {
      if (new URL(socket.url()).pathname === '/api/state/stream') sockets.push(socket.url());
    });
    page.on('request', request => {
      if (request.method() === 'POST') posts.push(new URL(request.url()).pathname);
    });
    page.on('response', response => {
      if (new URL(response.url()).pathname === queryPath) status.push(response.status());
    });
    try {
      await page.goto(origin + '/rig');
      await page.locator('#connection-dot.connected').waitFor({state: 'attached'});
      const panel = page.locator('.rig-translation');
      const summary = panel.locator('summary').first();
      await (touch ? summary.tap() : summary.press('Enter'));
      await panel.getByLabel('Choose source export', {exact: true}).setInputFiles(join(files, sourceFile));
      const cue = panel.getByRole('combobox', {name: 'Pinned cue'});
      await cue.locator('option[value=":wash-steps"]').waitFor({state: 'attached'});
      const positions = await cueGeometry(panel, profile);
      const search = panel.getByRole('searchbox', {name: 'Find a cue'});
      const find = panel.getByRole('button', {name: 'Find cues', exact: true});
      if (!touch) {
        if (compactControls) {
          await search.focus();
          await page.keyboard.press('Tab');
          assert.ok(await find.evaluate(node => document.activeElement === node));
          await page.keyboard.press('Tab');
          assert.ok(await cue.evaluate(node => document.activeElement === node));
          await search.fill('no matching cue for this replay');
          await find.press('Enter');
          await panel.getByText('No cues matched this export and search.', {exact: true}).waitFor();
          assert.equal(await cue.count(), 0);
          const fullWidth = await panel.evaluate(node => {
            const form = node.querySelector('.rig-translation-search');
            const paragraph = form.nextElementSibling;
            return Math.abs(form.clientWidth - paragraph.clientWidth) <= 1;
          });
          assert.ok(fullWidth);
          await snapshot(panel, '00-empty-cue-search');
        }
        await search.fill('Wash steps');
        await find.press('Enter');
        await cue.locator('option[value=":position-wash"]').waitFor({state: 'detached'});
        await cue.locator('option[value=":wash-steps"]').waitFor({state: 'attached'});
      }
      await cue.selectOption(':wash-steps');
      await panel.getByText(/effect :wash-step-effect v1/).waitFor();
      assert.match(await cue.locator('option:checked').innerText(), /Wash steps.*v1/);
      assert.ok(await panel.getByRole('button', {name: 'Inspect assignments', exact: true}).isDisabled());
      if (!touch) await snapshot(panel, '01-pinned-cue');
      await mapHeads(panel);
      await inspect(panel, touch);
      const dimensions = await geometry(panel);
      await snapshot(panel, touch ? `${profile}-dmx-spans` : '02-dmx-spans');
      if (!touch) {
        await ownerStep('repatch');
        await panel.getByRole('status').filter({hasText: 'The target patch changed'}).waitFor();
        assert.equal(await panel.locator('.rig-translation-spans').count(), 0);
        await panel.getByText('3 of 3 assigned', {exact: true}).waitFor();
        await panel.getByRole('button', {name: 'Inspect assignments', exact: true}).press('Enter');
        await panel.getByRole('status').filter({hasText: '3 mapped heads in the preview.'}).waitFor();
        const repatched = panel.locator('.rig-translation-assignment').filter({hasText: ':wash-5'});
        await repatched.locator('.rig-translation-spans summary').press('Enter');
        await repatched.getByText('Universe 2 · 401–404', {exact: true}).waitFor();
        await snapshot(panel, '04-repatched-spans');
        await ownerStep('restore');
        await panel.getByRole('status').filter({hasText: 'The target patch changed'}).waitFor();
        await search.fill('Position wash');
        await find.press('Enter');
        await cue.locator('option[value=":position-wash"]').waitFor({state: 'attached'});
        await cue.locator('option[value=":wash-steps"]').waitFor({state: 'detached'});
        await cue.selectOption(':position-wash');
        await panel.getByText(/effect :position-wash-effect v1/).waitFor();
        await mapHeads(panel);
        await panel.getByRole('button', {name: 'Inspect assignments', exact: true}).press('Enter');
        await panel.getByRole('alert').filter({hasText: 'The effect depends on source fixture positions'}).waitFor();
        assert.equal(await panel.locator('.rig-translation-spans').count(), 0);
        await snapshot(panel, '03-refused-cue');
      }
      await (touch ? summary.tap() : summary.press('Enter'));
      await panel.getByLabel('Choose source export', {exact: true}).waitFor({state: 'detached'});
      await (touch ? summary.tap() : summary.press('Enter'));
      await panel.getByLabel('Choose source export', {exact: true}).waitFor({state: 'attached'});
      assert.equal(await panel.getByRole('combobox', {name: 'Pinned cue'}).count(), 0);
      assert.equal(sockets.length, 1);
      assert.deepEqual(errors, []);
      assert.deepEqual(posts.filter(path => path !== queryPath), []);
      assert.equal(posts.length, touch ? 3 : compactControls ? 9 : 8);
      assert.ok(status.every(code => code === 200), JSON.stringify(status));
      result[profile] = {...dimensions, cueControls: positions, queryResponses: status,
        sockets: sockets.length, fileReleasedOnClose: true};
    } catch (error) {
      await page.screenshot({path: join(files, 'failed-' + profile + '.png')});
      throw error;
    } finally {
      await page.close();
    }
  }
  console.log(JSON.stringify({version: browser.version(), profiles: result}, null, 2));
} finally {
  await browser.close();
}
