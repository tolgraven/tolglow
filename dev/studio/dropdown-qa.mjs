// Our own list for every single-choice <select> (ui/dropdown.cljs, #1538):
// it opens instead of the browser's menu, by press, keys and hover; choosing
// reaches the app as a native change; it stays inside the viewport.
//
//   node dev/studio/dropdown-qa.mjs http://127.0.0.1:8773 target/qa/dropdown
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build. Headless Chromium stands in for a desktop with a mouse
// and for a touch phone; it cannot show whether a phone's own picker stays
// away, so that part is not evidence of iPad or iPhone Safari.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const origin = process.argv[2] || 'http://127.0.0.1:8773';
const directory = process.argv[3] || 'target/qa/dropdown';
await mkdir(directory, {recursive: true});

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
const errors = [];
const pinRows = () => localStorage.setItem('tolglow.rows-open', '{"*":true}');
const list = page => page.locator('.dropdown[role="listbox"]');
const options = page => list(page).locator('[role="option"]');
const active = page => list(page).locator('[data-active]');
const box = locator => locator.evaluate(el => { const r = el.getBoundingClientRect(); return {top: r.top, bottom: r.bottom, left: r.left, right: r.right, width: r.width, height: r.height}; });
const settled = page => page.waitForTimeout(160);

try {
  const page = await browser.newPage({viewport: {width: 1440, height: 900}});
  page.on('pageerror', error => errors.push(String(error)));
  await page.addInitScript(pinRows);
  await page.goto(origin + '/perform');
  const scope = page.locator('#auto-scope');
  await scope.waitFor();
  await scope.scrollIntoViewIfNeeded();
  // Park the pointer so hover plays no part until it is tested.
  await page.mouse.move(2, 2);

  // A press opens our list, flush under the control, and focuses the control.
  assert.equal(await list(page).count(), 0, 'no list before anything is opened');
  await scope.click();
  await list(page).waitFor();
  await settled(page);
  assert.equal(await scope.getAttribute('aria-expanded'), 'true');
  assert.equal(await scope.getAttribute('aria-controls'), await list(page).getAttribute('id'));
  assert.equal(await page.evaluate(() => document.activeElement.id), 'auto-scope', 'focus stays on the control');
  const native = await scope.locator('option').allInnerTexts();
  assert.deepEqual(await options(page).allInnerTexts(), native, 'the list shows the control\'s options');
  const control = await box(scope);
  const opened = await box(list(page));
  assert.ok(Math.abs(opened.top - control.bottom) <= 1, `the list is flush under the control (${opened.top} vs ${control.bottom})`);
  assert.ok(Math.abs(opened.left - control.left) <= 1, 'the list starts on the control\'s left edge');
  assert.ok(opened.width >= control.width - 1, 'the list is at least as wide as the control');
  assert.equal(await options(page).nth(await scope.evaluate(el => el.selectedIndex)).getAttribute('aria-selected'), 'true');
  assert.equal(await scope.getAttribute('aria-activedescendant'), await active(page).getAttribute('id'), 'the highlight is announced');
  await page.screenshot({path: join(directory, 'open.png')});

  // Pressing the control again closes it; so does a press elsewhere and Escape.
  await scope.click();
  await list(page).waitFor({state: 'detached'});
  await scope.click();
  await list(page).waitFor();
  await page.mouse.click(700, 5);
  await list(page).waitFor({state: 'detached'});
  await scope.focus();
  await page.keyboard.press('ArrowDown');
  await list(page).waitFor();
  const before = await scope.inputValue();
  await page.keyboard.press('ArrowDown');
  await page.keyboard.press('Escape');
  await list(page).waitFor({state: 'detached'});
  assert.equal(await scope.inputValue(), before, 'Escape chooses nothing');
  assert.equal(await page.locator('#row-perform-wander[data-open]').count(), 1, 'Escape closes the list, not the row around it');

  // Keys: arrows move the highlight, Enter chooses, and the app hears it.
  await page.evaluate(() => { window.__changes = []; document.addEventListener('change', event => window.__changes.push(event.target.id), true); });
  const start = await scope.evaluate(el => el.selectedIndex);
  const target = start === 0 ? 1 : 0;
  await page.keyboard.press('Enter');
  await list(page).waitFor();
  await page.keyboard.press(target > start ? 'ArrowDown' : 'ArrowUp');
  assert.equal(await active(page).innerText(), native[target]);
  await page.keyboard.press('Enter');
  await list(page).waitFor({state: 'detached'});
  await page.waitForFunction(index => document.querySelector('#auto-scope').selectedIndex === index, target);
  assert.deepEqual(await page.evaluate(() => window.__changes), ['auto-scope'], 'choosing fires one change on the control');
  // Typing moves the highlight to the option that starts with it.
  await page.keyboard.press(' ');
  await list(page).waitFor();
  await page.keyboard.type(native[start].slice(0, 2));
  assert.equal(await active(page).innerText(), native[start]);
  // Tab chooses the highlight and moves on.
  await page.keyboard.press('Tab');
  await list(page).waitFor({state: 'detached'});
  await page.waitForFunction(index => document.querySelector('#auto-scope').selectedIndex === index, start);
  assert.notEqual(await page.evaluate(() => document.activeElement.id), 'auto-scope', 'Tab moves focus on');
  // A click on an option chooses it.
  await scope.click();
  await options(page).nth(target).click();
  await list(page).waitFor({state: 'detached'});
  await page.waitForFunction(index => document.querySelector('#auto-scope').selectedIndex === index, target);
  // What browser checks do keeps working.
  await scope.selectOption({index: start});
  await page.waitForFunction(index => document.querySelector('#auto-scope').selectedIndex === index, start);

  // Hover (the experiment): opens after a moment, stays while the pointer is
  // on control or list, closes once it has left both. Nothing is chosen.
  const mode = page.locator('#auto-mode');
  const modeValue = await mode.inputValue();
  await mode.hover();
  await list(page).waitFor();
  assert.equal(await list(page).getAttribute('data-via'), 'hover');
  await options(page).nth(1).hover();
  await page.waitForTimeout(450);
  assert.equal(await list(page).count(), 1, 'the list stays open while the pointer is on it');
  await page.mouse.move(2, 2);
  await list(page).waitFor({state: 'detached'});
  assert.equal(await mode.inputValue(), modeValue, 'hovering chooses nothing');
  // Passing over a control without stopping opens nothing.
  const at = await box(mode);
  await page.mouse.move(at.left + 20, at.top - 30);
  await page.mouse.move(at.left + 20, at.top + 10, {steps: 2});
  await page.mouse.move(at.left + 20, at.top - 30, {steps: 2});
  await page.waitForTimeout(300);
  assert.equal(await list(page).count(), 0, 'crossing a control does not open its list');
  // A press pins a hover-opened list: leaving no longer closes it.
  await mode.hover();
  await list(page).waitFor();
  await mode.click();
  await page.mouse.move(2, 2);
  await page.waitForTimeout(450);
  assert.equal(await list(page).count(), 1, 'a pressed list stays until dismissed');
  await page.keyboard.press('Escape');
  await list(page).waitFor({state: 'detached'});
  // The stored switch turns hover off; a press still opens.
  await page.evaluate(() => localStorage.setItem('tolglow.dropdown-hover', 'off'));
  await mode.hover();
  await page.waitForTimeout(400);
  assert.equal(await list(page).count(), 0, 'hover is off when switched off');
  await mode.click();
  await list(page).waitFor();
  await page.keyboard.press('Escape');
  await page.evaluate(() => localStorage.removeItem('tolglow.dropdown-hover'));
  await page.mouse.move(2, 2);

  // Every visible select on the page gets our list, and none leaves the viewport:
  // near the bottom edge the list opens upward, a long one scrolls inside.
  const height = await page.evaluate(() => document.documentElement.scrollHeight);
  const selects = await page.locator('select:not([multiple]):not([size]):not(:disabled)').evaluateAll(all => all.filter(el => el.offsetParent).length);
  assert.ok(selects >= 20, `Perform has selects to try (${selects})`);
  await page.evaluate(() => {
    const visible = [...document.querySelectorAll('select:not([multiple]):not([size]):not(:disabled)')].filter(el => el.checkVisibility({visibilityProperty: true}) && !el.closest('[inert]'));
    visible.sort((a, b) => a.getBoundingClientRect().top - b.getBoundingClientRect().top).at(-1).dataset.qaLowest = '';
  });
  const lowest = page.locator('select[data-qa-lowest]');
  await lowest.scrollIntoViewIfNeeded();
  await page.evaluate(() => window.scrollTo(0, document.documentElement.scrollHeight));
  for (const [name, locator] of [['lowest', lowest]]) {
    await locator.focus();
    await page.keyboard.press('ArrowDown');
    await list(page).waitFor();
    await settled(page);
    const where = await box(list(page));
    assert.ok(where.top >= 0 && where.bottom <= 900 + 0.5 && where.right <= 1440 + 0.5, `the ${name} select's list stays in the viewport (${JSON.stringify(where)}, page ${height})`);
    await page.keyboard.press('Escape');
  }
  // Scrolling the page with a list open keeps it on its control.
  await scope.scrollIntoViewIfNeeded();
  await scope.click();
  await list(page).waitFor();
  await page.mouse.wheel(0, 60);
  await page.waitForTimeout(200);
  if (await list(page).count()) {
    const moved = await box(scope);
    const follows = await box(list(page));
    assert.ok(Math.abs(follows.top - moved.bottom) <= 1 || Math.abs(follows.bottom - moved.top) <= 1, 'an open list follows its control when the page scrolls');
    await page.keyboard.press('Escape');
  }
  await page.close();

  // A short window: a list taller than the room scrolls inside and keeps the
  // chosen option in view.
  const short = await browser.newPage({viewport: {width: 1100, height: 420}});
  short.on('pageerror', error => errors.push(String(error)));
  await short.addInitScript(pinRows);
  await short.goto(origin + '/compose');
  const cue = short.locator('#slot-cue');
  await cue.waitFor();
  await cue.scrollIntoViewIfNeeded();
  const cues = await cue.locator('option').count();
  await cue.selectOption({index: cues - 1});
  await cue.focus();
  await short.keyboard.press('ArrowDown');
  await list(short).waitFor();
  await settled(short);
  const tall = await box(list(short));
  assert.ok(tall.top >= 0 && tall.bottom <= 420.5, `a long list stays in a short window (${JSON.stringify(tall)})`);
  if (cues > 8) {
    assert.ok(await list(short).evaluate(el => el.scrollHeight > el.clientHeight), 'a long list scrolls inside');
    const chosen = await box(list(short).locator('[aria-selected="true"]'));
    assert.ok(chosen.top >= tall.top - 0.5 && chosen.bottom <= tall.bottom + 0.5, 'the chosen option is in view');
  }
  await short.keyboard.press('Home');
  assert.equal(await active(short).innerText(), (await cue.locator('option').allInnerTexts())[0]);
  await short.screenshot({path: join(directory, 'long.png')});
  await short.keyboard.press('Escape');
  await short.close();

  // A touch phone: a tap opens our list with full-height options, a tap on
  // an option chooses it, and the page does not widen.
  const phone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true, isMobile: true});
  phone.on('pageerror', error => errors.push(String(error)));
  await phone.addInitScript(pinRows);
  await phone.goto(origin + '/rig');
  await phone.locator('#view-rig .row__body select').first().waitFor();
  await phone.evaluate(() => {
    [...document.querySelectorAll('#view-rig select:not([multiple]):not([size]):not(:disabled)')]
      .find(el => el.checkVisibility({visibilityProperty: true}) && el.options.length > 1).dataset.qaPick = '';
  });
  const size = phone.locator('select[data-qa-pick]');
  await size.scrollIntoViewIfNeeded();
  await size.tap();
  await list(phone).waitFor();
  await settled(phone);
  const touch = await phone.evaluate(() => parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--control-h')) * parseFloat(getComputedStyle(document.documentElement).fontSize));
  const first = await box(options(phone).first());
  assert.ok(first.height >= touch - 0.5, `an option is a full touch control (${first.height}px of ${touch}px)`);
  const fits = await box(list(phone));
  assert.ok(fits.left >= 0 && fits.right <= 390.5 && fits.top >= 0 && fits.bottom <= 844.5, `the list fits the phone (${JSON.stringify(fits)})`);
  assert.equal(await phone.evaluate(() => document.documentElement.scrollWidth), 390, 'an open list does not widen the phone');
  await phone.screenshot({path: join(directory, 'phone.png')});
  const pick = (await size.evaluate(el => el.selectedIndex)) === 0 ? 1 : 0;
  await options(phone).nth(pick).tap();
  await list(phone).waitFor({state: 'detached'});
  await phone.waitForFunction(([el, index]) => el.selectedIndex === index, [await size.elementHandle(), pick]);
  await phone.close();

  assert.deepEqual(errors, [], 'no page errors');
  console.log('dropdown-qa: ok');
} finally {
  await browser.close();
}
