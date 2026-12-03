import assert from 'node:assert/strict';
import {chromium} from 'playwright-core';

const [origin, mode, evidence] = process.argv.slice(2);
const firstSave = 'Bridge at the first save';
const laterText = 'Bridge at the first save, followed by another line';
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--no-sandbox', '--disable-dev-shm-usage', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
});
console.log('Chromium', browser.version());
let release;
try {
  const page = await browser.newPage({viewport: {width: 1440, height: 1000}});
  const errors = [];
  page.on('pageerror', error => errors.push(String(error)));
  await page.goto(origin + '/perform');
  const live = page.getByRole('button', {name: /^Live/});
  if (await live.isVisible()) await live.click();
  const panel = page.getByRole('region', {name: 'Agent goals'});
  const card = panel.locator('li.agent-goal', {has: page.getByRole('button', {name: 'Edit Goal 2, Set', exact: true})});
  const cardText = card.locator('.agent-goal-text');
  const editor = panel.getByRole('form', {name: 'Edit goal'});
  const input = editor.getByLabel('Goal text');
  const save = editor.getByRole('button', {name: 'Save goal'});
  await card.getByRole('button', {name: 'Edit Goal 2, Set', exact: true}).click();
  await input.fill(firstSave);
  const held = new Promise(resolve => { release = resolve; });
  let received;
  const fetched = new Promise(resolve => { received = resolve; });
  await page.route('**/api/agent-goal', async route => {
    const response = await route.fetch();
    received(response.status());
    await held;
    await route.fulfill({response});
  }, {times: 1});
  await save.click();
  assert.equal(await fetched, 200);
  await cardText.filter({hasText: firstSave}).waitFor();
  assert.equal(await save.isDisabled(), true);
  await input.fill(laterText);
  const ack = page.waitForResponse(response => response.request().method() === 'POST' && new URL(response.url()).pathname === '/api/agent-goal');
  release();
  assert.equal((await ack).status(), 200);
  if (mode === 'baseline') {
    await editor.waitFor({state: 'hidden'});
    assert.equal(await cardText.textContent(), firstSave);
    console.log('baseline: accepted first save closed the editor and discarded unsent text');
  } else {
    await page.waitForFunction(() => {
      const button = document.querySelector('.agent-goal-editor button[type=submit]');
      return button && !button.disabled;
    });
    assert.equal(await input.inputValue(), laterText);
    await panel.screenshot({path: evidence + '/draft-kept-after-ack.png'});
    await save.click();
    await editor.waitFor({state: 'hidden'});
    assert.equal(await cardText.textContent(), laterText);
    const state = await page.request.get(origin + '/api/state', {headers: {accept: 'application/json'}});
    const bridge = (await state.json())['agent-goals'].active.find(goal => goal.id === 'bridge');
    assert.deepEqual([bridge.revision, bridge.text], [3, laterText]);
    console.log('fixed: typed text stayed open through the old acknowledgement and saved as a follow-up edit');
    await card.getByRole('button', {name: 'Remove Goal 2, Set', exact: true}).click();
    await panel.locator('.agent-goal-text').filter({hasText: laterText}).waitFor({state: 'hidden'});
    assert.equal(await editor.count(), 0);
    await panel.screenshot({path: evidence + '/editor-closed-after-removal.png'});
    console.log('fixed: after removing the saved goal, the completed editor stayed closed');
  }
  assert.deepEqual(errors, []);
} finally {
  release?.();
  await browser.close();
}
