// Our own list for every single-choice <select> (ui/dropdown.cljs, #1538):
// it opens instead of the browser's menu, by press, keys and hover; choosing
// reaches the app as a native change; it stays inside the viewport. Also
// the edges: groups, disabled, dialogs, popovers, peeking rows, touch.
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
  // The browser's own menu stayed shut (where this browser can tell us).
  const nativeOpen = await scope.evaluate(el => { try { return el.matches(':open'); } catch { return null; } });
  assert.ok(nativeOpen !== true, 'the browser menu is not open');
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
  assert.equal(await active(page).innerText(), await options(page).nth(1).innerText(), 'the highlight follows the pointer');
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
  // A click that lands on a list in the moment after hover opened it was
  // meant for what the list covers: it chooses nothing and the list goes.
  const unit = page.locator('#auto-interval-unit');
  const unitValue = await unit.inputValue();
  await page.evaluate(() => { window.__changes = []; });
  await unit.hover();
  await list(page).waitFor();
  const early = await box(options(page).nth(2));
  await page.mouse.click(early.left + 10, early.top + early.height / 2);
  await list(page).waitFor({state: 'detached'});
  assert.equal(await unit.inputValue(), unitValue, 'an early click on a hover list chooses nothing');
  assert.deepEqual(await page.evaluate(() => window.__changes), [], 'and fires no change');
  await page.mouse.move(2, 2);
  // Once the list has been up for a moment, a click chooses as usual.
  await unit.hover();
  await list(page).waitFor();
  await page.waitForTimeout(450);
  const other = (await unit.evaluate(el => el.selectedIndex)) === 0 ? 1 : 0;
  await options(page).nth(other).click();
  await list(page).waitFor({state: 'detached'});
  await page.waitForFunction(index => document.querySelector('#auto-interval-unit').selectedIndex === index, other);
  await unit.selectOption(unitValue);
  // The pointer has not moved since that click: whatever is under it now
  // does not open by itself.
  await page.waitForTimeout(500);
  assert.equal(await list(page).count(), 0, 'nothing opens under a pointer that has not moved since a choice');
  await page.mouse.move(2, 2);
  // Press on the control, drag to an option, release: chooses.
  const from = await box(mode);
  await page.mouse.move(from.left + 20, from.top + from.height / 2);
  await page.mouse.down();
  await list(page).waitFor();
  const dragTo = (await mode.evaluate(el => el.selectedIndex)) === 0 ? 1 : 0;
  const to = await box(options(page).nth(dragTo));
  await page.mouse.move(to.left + 20, to.top + to.height / 2, {steps: 4});
  await page.mouse.up();
  await list(page).waitFor({state: 'detached'});
  await page.waitForFunction(index => document.querySelector('#auto-mode').selectedIndex === index, dragTo);
  await mode.selectOption(modeValue);
  await page.mouse.move(2, 2);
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
  await lowest.focus();
  await page.keyboard.press('ArrowDown');
  await list(page).waitFor();
  await settled(page);
  const lowestList = await box(list(page));
  assert.ok(lowestList.top >= 0 && lowestList.bottom <= 900.5 && lowestList.right <= 1440.5, `the lowest select's list stays in the viewport (${JSON.stringify(lowestList)}, page ${height})`);
  await page.keyboard.press('Escape');
  // Every visible, usable select on the page: keys open our list, flush
  // above or below, inside the viewport and at most 60% of its height.
  const all = await page.evaluate(() => {
    const visible = [...document.querySelectorAll('select:not([multiple]):not([size])')].filter(el => !el.matches(':disabled') && el.options.length && el.checkVisibility({visibilityProperty: true}) && !el.closest('[inert]'));
    visible.forEach((el, index) => { el.dataset.qaSelect = index; });
    return visible.length;
  });
  let tried = 0;
  for (let index = 0; index < all; index++) {
    const select = page.locator(`select[data-qa-select="${index}"]`);
    if (!await select.count()) continue;
    await select.scrollIntoViewIfNeeded();
    await select.focus();
    if (!await select.evaluate(el => document.activeElement === el)) continue;
    await page.keyboard.press('ArrowDown');
    await list(page).waitFor();
    const [around, hung] = [await box(select), await box(list(page))];
    assert.ok(hung.top >= -0.5 && hung.bottom <= 900.5 && hung.left >= -0.5 && hung.right <= 1440.5, `select ${index}: list in the viewport (${JSON.stringify(hung)})`);
    assert.ok(Math.abs(hung.top - around.bottom) <= 1 || Math.abs(hung.bottom - around.top) <= 1, `select ${index}: list flush with its control`);
    assert.ok(hung.height <= 900 * 0.6 + 1, `select ${index}: list at most 60% of the window (${hung.height})`);
    await page.keyboard.press('Escape');
    await list(page).waitFor({state: 'detached'});
    tried++;
  }
  assert.ok(tried >= 20, `tried the selects on Perform (${tried} of ${all})`);
  // Scrolling the page with a list open keeps it on its control.
  await scope.scrollIntoViewIfNeeded();
  await scope.click();
  await list(page).waitFor();
  const beforeScroll = await box(scope);
  await page.mouse.wheel(0, 60);
  await page.waitForFunction(top => document.querySelector('#auto-scope').getBoundingClientRect().top !== top, beforeScroll.top);
  await page.waitForTimeout(100);
  assert.equal(await list(page).count(), 1, 'the list stays open while its control is still in view');
  const moved = await box(scope);
  const follows = await box(list(page));
  assert.ok(Math.abs(follows.top - moved.bottom) <= 1 || Math.abs(follows.bottom - moved.top) <= 1, 'an open list follows its control when the page scrolls');
  await page.keyboard.press('Escape');

  // Structure the demo show does not have, on selects put into the page:
  // groups, disabled options, a disabled fieldset, a long label, an empty
  // select, a modal dialog, an auto popover, and removal while open.
  await page.evaluate(() => {
    const host = document.createElement('div');
    host.id = 'qa-selects';
    host.style.cssText = 'position:fixed;top:5rem;left:20rem;display:flex;gap:1rem;z-index:99;background:var(--bg-2);padding:1rem';
    host.innerHTML = `
      <select id="qa-groups" aria-label="Grouped"><option>Plain</option>
        <optgroup label="Warm"><option>Amber</option><option disabled>Apricot</option><option>Blush</option></optgroup>
        <optgroup label="Cold"><option>Azure</option></optgroup></select>
      <fieldset disabled style="border:0;padding:0;margin:0"><select id="qa-fieldset"><option>One</option><option>Two</option></select></fieldset>
      <select id="qa-long" style="inline-size:8rem"><option>Short</option><option>${'A very long option label that cannot fit '.repeat(6)}</option></select>
      <select id="qa-empty"></select>
      <select id="qa-native" data-native><option>One</option><option>Two</option></select>
      <dialog id="qa-dialog"><select id="qa-in-dialog"><option>One</option><option>Two</option></select></dialog>
      <div id="qa-popover" popover="auto"><select id="qa-in-popover"><option>One</option><option>Two</option></select></div>`;
    document.body.append(host);
  });
  await page.mouse.move(2, 2);
  const groups = page.locator('#qa-groups');
  await groups.focus();
  await page.keyboard.press('ArrowDown');
  await list(page).waitFor();
  assert.deepEqual(await list(page).locator('[role="group"]').evaluateAll(all => all.map(el => el.getAttribute('aria-label'))), ['Warm', 'Cold'], 'groups are named groups');
  assert.equal(await options(page).count(), 5);
  assert.equal(await list(page).locator('[role="option"][aria-disabled="true"]').innerText(), 'Apricot');
  await page.keyboard.press('ArrowDown');
  await page.keyboard.press('ArrowDown');
  assert.equal(await active(page).innerText(), 'Blush', 'arrows step over a disabled option');
  await list(page).locator('[aria-disabled="true"]').click({force: true});
  assert.equal(await list(page).count(), 1, 'a click on a disabled option does nothing');
  // The app changing the value under an open list moves the chosen mark.
  await groups.evaluate(el => { el.selectedIndex = 4; });
  await page.waitForFunction(() => document.querySelector('.dropdown [aria-selected="true"]')?.innerText === 'Azure');
  // Removing the control closes its list.
  await groups.evaluate(el => el.remove());
  await list(page).waitFor({state: 'detached'});
  // Disabled by its fieldset: no press, key or hover opens it.
  const fenced = page.locator('#qa-fieldset');
  await fenced.hover({force: true});
  await page.waitForTimeout(400);
  assert.equal(await list(page).count(), 0, 'a select disabled by its fieldset does not open on hover');
  // A long label ends in an ellipsis inside a list no wider than the page allows.
  await page.locator('#qa-long').click();
  await list(page).waitFor();
  assert.ok(await list(page).locator('.dropdown__label').nth(1).evaluate(el => el.scrollWidth > el.clientWidth && getComputedStyle(el).textOverflow === 'ellipsis'), 'a long label is cut with an ellipsis');
  assert.ok((await box(list(page))).right <= 1440.5);
  await page.keyboard.press('Escape');
  // Nothing to choose, nothing to open; data-native keeps the browser's menu.
  await page.locator('#qa-empty').click();
  await page.waitForTimeout(150);
  assert.equal(await list(page).count(), 0, 'an empty select opens no list');
  await page.locator('#qa-native').focus();
  await page.keyboard.press('ArrowDown');
  await page.waitForTimeout(150);
  assert.equal(await list(page).count(), 0, 'data-native is left to the browser');
  await page.keyboard.press('Escape');
  // In a modal dialog the list lives in the dialog and can be clicked.
  await page.evaluate(() => document.querySelector('#qa-dialog').showModal());
  await page.locator('#qa-in-dialog').click();
  await list(page).waitFor();
  assert.ok(await list(page).evaluate(el => el.parentElement.id === 'qa-dialog'), 'the list is inside the modal dialog');
  await options(page).nth(1).click();
  await page.waitForFunction(() => document.querySelector('#qa-in-dialog').selectedIndex === 1);
  await page.locator('#qa-in-dialog').click();
  await page.keyboard.press('Escape');
  assert.ok(await page.evaluate(() => document.querySelector('#qa-dialog').open), 'Escape closes the list before the dialog');
  await page.evaluate(() => document.querySelector('#qa-dialog').close());
  // In an auto popover, choosing does not dismiss the popover.
  await page.evaluate(() => document.querySelector('#qa-popover').showPopover());
  await page.locator('#qa-in-popover').click();
  await list(page).waitFor();
  await options(page).nth(1).click();
  await page.waitForFunction(() => document.querySelector('#qa-in-popover').selectedIndex === 1);
  assert.ok(await page.evaluate(() => document.querySelector('#qa-popover').matches(':popover-open')), 'choosing keeps the popover open');
  await page.evaluate(() => { document.querySelector('#qa-popover').hidePopover(); document.querySelector('#qa-selects').remove(); });
  await page.close();

  // A row that is only peeking: hover opens no list (it would vanish with
  // the peek); a press pins the row and opens the list.
  const peeking = await browser.newPage({viewport: {width: 1440, height: 900}});
  peeking.on('pageerror', error => errors.push(String(error)));
  await peeking.goto(origin + '/perform');
  const wander = peeking.locator('#row-perform-wander');
  await wander.locator('.row__head').waitFor();
  await wander.scrollIntoViewIfNeeded();
  await wander.locator('.row__head').hover();
  const peeked = peeking.locator('#auto-scope');
  await peeked.waitFor();
  await peeked.hover();
  await peeking.waitForTimeout(500);
  assert.equal(await list(peeking).count(), 0, 'hover opens no list inside a peek');
  await peeked.click();
  await list(peeking).waitFor();
  await peeking.locator('#row-perform-wander[data-open]').waitFor();   // a press pins the row, a frame later
  await options(peeking).first().hover();
  await peeking.waitForTimeout(400);
  assert.equal(await list(peeking).count(), 1, 'the list stays while the pointer is on it');
  await peeking.keyboard.press('Escape');
  await wander.locator('.row__head').click();
  await peeking.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await peeking.close();

  // A short window: a list taller than the room scrolls inside and keeps the
  // chosen option in view.
  const short = await browser.newPage({viewport: {width: 1100, height: 420}});
  short.on('pageerror', error => errors.push(String(error)));
  await short.addInitScript(pinRows);
  await short.goto(origin + '/compose');
  await short.locator('#new-composition').click();   // the editor lives in the draft's row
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

  // A touch tablet and phone: a tap opens our list with full-height options,
  // a touch elsewhere closes it, a tap on an option chooses it, and the
  // page does not widen.
  for (const [name, width, height] of [['tablet', 820, 1180], ['phone', 390, 844]]) {
  const phone = await browser.newPage({viewport: {width, height}, hasTouch: true, isMobile: name === 'phone'});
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
  assert.ok(fits.left >= 0 && fits.right <= width + 0.5 && fits.top >= 0 && fits.bottom <= height + 0.5, `the list fits the ${name} (${JSON.stringify(fits)})`);
  assert.equal(await phone.evaluate(() => document.documentElement.scrollWidth), width, `an open list does not widen the ${name}`);
  assert.notEqual(await phone.evaluate(() => document.activeElement.tagName), 'SELECT', 'a tap does not focus the select (that raises a phone\'s own picker)');
  await phone.screenshot({path: join(directory, `${name}.png`)});
  // A touch that never becomes a mouse press (a scroll, a fader) closes it.
  await phone.touchscreen.tap(width / 2, 4);
  await list(phone).waitFor({state: 'detached'});
  await size.tap();
  await list(phone).waitFor();
  const pick = (await size.evaluate(el => el.selectedIndex)) === 0 ? 1 : 0;
  await options(phone).nth(pick).tap();
  await list(phone).waitFor({state: 'detached'});
  await phone.waitForFunction(([el, index]) => el.selectedIndex === index, [await size.elementHandle(), pick]);
  await phone.close();
  }

  assert.deepEqual(errors, [], 'no page errors');
  console.log('dropdown-qa: ok');
} finally {
  await browser.close();
}
