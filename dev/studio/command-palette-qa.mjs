// Command palette and registry keyboard bindings (#1326).
//
//   node dev/studio/command-palette-qa.mjs http://127.0.0.1:8773 target/qa/command-palette
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build. Headless Chromium stands in for a desktop with a keyboard
// and for a phone without one; not evidence of iPad Safari or a hardware keyboard.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const origin = process.argv[2] || 'http://127.0.0.1:8773';
const directory = process.argv[3] || 'target/qa/command-palette';
await mkdir(directory, {recursive: true});

const state = async () => (await fetch(origin + '/api/state', {headers: {accept: 'application/json'}})).json();
const blackout = async () => (await state())['blackout?'] === true;
const waitFor = async (predicate, message, ms = 5000) => {
  const deadline = Date.now() + ms;
  while (Date.now() < deadline) { if (await predicate()) return; await new Promise(r => setTimeout(r, 50)); }
  assert.fail(message);
};

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
const errors = [];
try {
  const page = await browser.newPage({viewport: {width: 1440, height: 900}, deviceScaleFactor: 2});
  page.on('pageerror', error => errors.push(String(error)));
  await page.goto(origin + '/perform');
  await page.locator('#blackout').waitFor();
  await waitFor(async () => (await page.locator('#blackout').getAttribute('aria-pressed')) !== null, 'show never connected');
  if (await blackout()) { await page.keyboard.press('b'); await waitFor(async () => !(await blackout()), 'blackout stuck on'); }

  // A desktop pointer shows key hints in the footer.
  await page.locator('#shortcut-hint').waitFor();
  const hint = await page.locator('#shortcut-hint').innerText();
  assert.match(hint, /K actions/);
  assert.match(hint, /B blackout/);

  // Ctrl-K opens the palette; typing filters; Enter runs; the palette closes.
  const palette = page.locator('#command-palette');
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.keyboard.type('blackout');
  const first = palette.locator('[role=option]').first();
  assert.equal(await first.locator('.palette-title').innerText(), 'Toggle blackout');
  assert.equal(await first.getAttribute('aria-selected'), 'true');
  assert.equal(await blackout(), false, 'typing b in the palette must not toggle blackout');
  await page.screenshot({path: join(directory, 'palette-desktop.png')});
  await page.keyboard.press('Enter');
  await palette.waitFor({state: 'detached'});
  await waitFor(blackout, 'palette Enter did not set blackout');

  // @ @ repeats the last action.
  await page.keyboard.press('@');
  await page.keyboard.press('@');
  await waitFor(async () => !(await blackout()), '@ @ did not repeat the blackout toggle');

  // Shift Shift opens it; Escape closes it.
  await page.keyboard.press('Shift');
  await page.keyboard.press('Shift');
  await palette.waitFor();
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'detached'});

  // Two Shifts too far apart do nothing.
  await page.keyboard.press('Shift');
  await page.waitForTimeout(600);
  await page.keyboard.press('Shift');
  await page.waitForTimeout(200);
  assert.equal(await palette.count(), 0, 'slow Shift Shift opened the palette');

  // A click between the Shifts (Shift-click twice to add to a selection) is not Shift Shift.
  await page.keyboard.press('Shift');
  await page.mouse.click(700, 20);
  await page.keyboard.press('Shift');
  await page.waitForTimeout(200);
  assert.equal(await palette.count(), 0, 'Shift, click, Shift opened the palette');

  // ? lists only bound actions, with their keys.
  await page.keyboard.press('?');
  await palette.waitFor();
  assert.equal(await palette.locator('.palette-mode').getAttribute('aria-pressed'), 'true');
  const titles = await palette.locator('.palette-title').allInnerTexts();
  assert.ok(titles.includes('Toggle blackout'), titles.join());
  assert.ok(!titles.includes('Export show'), 'unbound action listed in shortcut mode');
  const keys = await palette.locator('[role=option]', {hasText: 'Toggle blackout'}).locator('kbd').allInnerTexts();
  assert.deepEqual(keys, ['B']);
  await page.screenshot({path: join(directory, 'palette-shortcuts.png')});
  await page.keyboard.press('Escape');

  // Navigating from the palette, by keyword, and the view numbers.
  await page.keyboard.press('Control+k');
  await page.keyboard.type('rig');
  await page.keyboard.press('Enter');
  await page.waitForURL(/\/rig$/);
  await page.keyboard.press('1');
  await page.waitForURL(/\/perform$/);

  // A click on the backdrop closes it.
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.mouse.click(10, 10);
  await palette.waitFor({state: 'detached'});

  // Keys typed in a text field stay there, except Ctrl-K.
  const field = page.locator('input[type=text], input:not([type])').first();
  if (await field.count()) {
    await field.focus();
    await page.keyboard.press('b');
    await page.waitForTimeout(150);
    assert.equal(await blackout(), false, 'b in a text field toggled blackout');
    await page.keyboard.press('Control+k');
    await palette.waitFor();
    await page.keyboard.press('Escape');
  }

  // A phone with no keyboard shows no key hints.
  const phone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true, isMobile: true});
  phone.on('pageerror', error => errors.push(String(error)));
  await phone.goto(origin + '/perform');
  await phone.locator('#blackout').waitFor();
  await phone.waitForTimeout(500);
  assert.equal(await phone.locator('#shortcut-hint').count(), 0, 'phone shows keyboard hints');

  assert.deepEqual(errors, []);
  console.log('command-palette-qa ok');
} finally {
  await browser.close();
}
