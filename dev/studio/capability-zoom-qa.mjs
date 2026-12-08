import assert from 'node:assert/strict';
import { access, mkdir, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright-core';

const [origin, output, handshake] = process.argv.slice(2);
const source = ':qa/touring-spot';
const target = '"qa/venue-spot"';
const defaults = ['preserve-degrees', 'preserve-footprint', 'fixed-beam'];
const replOrder = ['fixed-beam', 'preserve-degrees', 'preserve-footprint'];
const footprint = ['preserve-footprint', 'preserve-degrees', 'fixed-beam'];

async function open(page) {
  await page.goto(`${origin}/rig`);
  await page.locator('#connection-dot.connected').waitFor({ state: 'attached' });
  // Rig → Other rigs → Fixture fallback order is a lazy row (ui/row): its
  // editor mounts when the row is pinned.
  const panel = page.locator('#row-rig-fallback-order');
  const summary = panel.locator('.row__head');
  await panel.waitFor();
  // A pinned row stays pinned across reloads, so a later open finds it open.
  if (await panel.getAttribute('data-open') === null) {
    assert.equal(await panel.locator('.zoom-preference-fields').count(), 0, 'Collapsed controls do not mount');
    await summary.click();
  }
  await panel.getByLabel('Source fixture type').selectOption(source);
  await panel.getByLabel('Target fixture type').selectOption(target);
  return panel;
}

async function checkOrder(panel, order) {
  await panel.locator(`li[data-candidate="${order[0]}"]:first-child`).waitFor();
  assert.deepEqual(await panel.locator('li[data-candidate]').evaluateAll(rows => rows.map(row => row.dataset.candidate)), order);
}

async function waitForReplCommit() {
  const committed = join(handshake, 'repl-committed');
  const deadline = Date.now() + 15000;
  while (Date.now() < deadline) {
    if (await access(committed).then(() => true, () => false)) return;
    await delay(50);
  }
  throw new Error('The REPL clear did not commit');
}

async function checkLayout(page, panel) {
  const geometry = await panel.evaluate(node => {
    // Only the body's controls: the row head is one line by design and has
    // its own size checks in rows-qa.
    const controls = [...node.querySelectorAll('.row__body select, .row__body button')];
    return {
      contentFits: node.scrollWidth <= node.clientWidth,
      fitsViewport: node.getBoundingClientRect().right <= document.documentElement.clientWidth,
      smallestControl: Math.min(...controls.map(el => el.getBoundingClientRect().height)),
      panelWidth: node.clientWidth,
    };
  });
  assert.ok(geometry.contentFits && geometry.fitsViewport, 'The ordering panel fits the viewport');
  assert.ok(geometry.smallestControl >= 44, 'Controls meet the 44 px touch target');
  return geometry;
}

async function capture(panel, name) {
  await panel.evaluate(node => node.scrollIntoView({ block: 'center', behavior: 'instant' }));
  await panel.screenshot({ path: join(output, name), type: 'png', animations: 'disabled' });
}

const state = await (await fetch(`${origin}/api/state`, { headers: { Accept: 'application/json' } })).json();
assert.equal(state.status.output.type, 'preview', 'Use a disposable preview show');
await mkdir(output, { recursive: true });
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--disable-dev-shm-usage', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
});
try {
  const metrics = {};
  for (const [device, viewport, hasTouch] of [
    ['desktop', { width: 1440, height: 900 }, false],
    ['ipad', { width: 820, height: 1180 }, true],
    ['phone', { width: 390, height: 844 }, true],
  ]) {
    const page = await browser.newPage({ viewport, hasTouch });
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    try {
      let panel = await open(page);
      if (device === 'desktop') {
        await checkOrder(panel, defaults);
        assert.ok(await panel.getByRole('button', { name: 'Restore default' }).isDisabled());
        await writeFile(join(handshake, 'browser-ready'), 'ready\n');
        await checkOrder(panel, replOrder);
        const summary = panel.locator('.row__head');
        await summary.click();
        await panel.locator('.zoom-preference-fields').waitFor({ state: 'detached' });
        await writeFile(join(handshake, 'browser-closed'), 'closed\n');
        await waitForReplCommit();
        await summary.click();
        await checkOrder(panel, defaults);
        const move = panel.getByRole('button', { name: 'Move Preserve beam footprint earlier' });
        await move.focus();
        await page.keyboard.press('Enter');
        await checkOrder(panel, footprint);
        const save = panel.getByRole('button', { name: 'Save order' });
        await save.focus();
        await page.keyboard.press('Enter');
        await panel.getByRole('status').filter({ hasText: 'Custom order saved' }).waitFor();
        await capture(panel, 'zoom-order-desktop.png');
      } else {
        await checkOrder(panel, footprint);
        const restore = panel.getByRole('button', { name: 'Restore default' });
        await restore.tap();
        await panel.getByRole('status').filter({ hasText: 'Using built-in order' }).waitFor();
        await checkOrder(panel, defaults);
        await capture(panel, `zoom-order-${device}-default.png`);
        await panel.getByRole('button', { name: 'Move Preserve beam footprint earlier' }).tap();
        await checkOrder(panel, footprint);
        await capture(panel, `zoom-order-${device}-edited.png`);
        await panel.getByRole('button', { name: 'Save order' }).tap();
        await panel.getByRole('status').filter({ hasText: 'Custom order saved' }).waitFor();
        panel = await open(page);
        await checkOrder(panel, footprint);
        await capture(panel, `zoom-order-${device}.png`);
      }
      metrics[device] = await checkLayout(page, panel);
      assert.deepEqual(errors, []);
    } catch (error) {
      await page.screenshot({ path: join(output, `failed-${device}.png`), timeout: 5000 }).catch(() => {});
      throw error;
    } finally {
      await page.close();
    }
  }
  await writeFile(join(output, 'metrics.json'), JSON.stringify(metrics, null, 2));
  console.log(JSON.stringify(metrics));
} finally {
  await browser.close();
}
