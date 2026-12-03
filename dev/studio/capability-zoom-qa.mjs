import assert from 'node:assert/strict';
import { mkdir, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { chromium } from 'playwright-core';

const [origin, output, ready] = process.argv.slice(2);
const source = ':qa/touring-spot';
const target = '"qa/venue-spot"';
const defaults = ['preserve-degrees', 'preserve-footprint', 'fixed-beam'];
const replOrder = ['fixed-beam', 'preserve-degrees', 'preserve-footprint'];
const footprint = ['preserve-footprint', 'preserve-degrees', 'fixed-beam'];

async function open(page) {
  await page.goto(`${origin}/rig`);
  await page.locator('#connection-dot.connected').waitFor({ state: 'attached' });
  const panel = page.locator('.zoom-preferences');
  const summary = panel.locator('summary');
  if (await panel.getAttribute('open') === null) await summary.click();
  await panel.getByLabel('Source fixture type').selectOption(source);
  await panel.getByLabel('Target fixture type').selectOption(target);
  return panel;
}

async function checkOrder(panel, order) {
  await panel.locator(`li[data-candidate="${order[0]}"]:first-child`).waitFor();
  assert.deepEqual(await panel.locator('li[data-candidate]').evaluateAll(rows => rows.map(row => row.dataset.candidate)), order);
}

async function checkLayout(page, panel) {
  const geometry = await panel.evaluate(node => {
    const controls = [...node.querySelectorAll('summary, select, button')];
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
        await writeFile(ready, 'ready\n');
        await checkOrder(panel, replOrder);
        const move = panel.getByRole('button', { name: 'Move Preserve beam footprint earlier' });
        await move.focus();
        await page.keyboard.press('Enter');
        await page.keyboard.press('Enter');
        await panel.getByRole('button', { name: 'Move Keep the fixed beam later' }).click();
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
        await panel.getByRole('button', { name: 'Save order' }).tap();
        await panel.getByRole('status').filter({ hasText: 'Custom order saved' }).waitFor();
        panel = await open(page);
        await checkOrder(panel, footprint);
        await capture(panel, `zoom-order-${device}.png`);
      }
      metrics[device] = await checkLayout(page, panel);
      assert.deepEqual(errors, []);
    } finally {
      await page.close();
    }
  }
  await writeFile(join(output, 'metrics.json'), JSON.stringify(metrics, null, 2));
  console.log(JSON.stringify(metrics));
} finally {
  await browser.close();
}
