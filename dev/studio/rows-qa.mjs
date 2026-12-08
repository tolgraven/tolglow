// Compact rows, hover peek, pinning and the view filter (ui/row.cljs), on
// Connections, on Perform below the board and on Rig.
//
//   node dev/studio/rows-qa.mjs http://127.0.0.1:8773 target/qa/rows
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build. Headless Chromium stands in for a desktop with a mouse
// and for a touch phone; not evidence of iPad Safari.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const origin = process.argv[2] || 'http://127.0.0.1:8773';
const directory = process.argv[3] || 'target/qa/rows';
await mkdir(directory, {recursive: true});

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
const errors = [];
const midi = '#row-connections-midi';
const visible = (page, selector) => page.locator(selector).evaluate(el => getComputedStyle(el).display !== 'none');
const top = (page, selector) => page.locator(selector).evaluate(el => el.getBoundingClientRect().top);

try {
  const page = await browser.newPage({viewport: {width: 1440, height: 900}});
  page.on('pageerror', error => errors.push(String(error)));
  await page.goto(origin + '/connections');
  await page.locator(midi).waitFor();
  await page.locator('#row-connections-device-sessions').waitFor();

  // Closed by default: the whole view fits one screen and no body shows.
  const rows = await page.locator('#view-connections .row').count();
  assert.ok(rows >= 20, `Connections lists its rows (${rows})`);
  assert.equal(await page.locator('#view-connections .row[data-open]').count(), 0, 'rows start closed');
  assert.equal(await visible(page, `${midi} .row__body`), false, 'a closed row hides its body');
  const height = await page.evaluate(() => document.documentElement.scrollHeight);
  assert.ok(height <= 1000, `closed Connections fits about one screen (${height}px)`);
  // No panel chrome left: nothing in the view draws a card behind a row.
  assert.equal(await page.locator('#view-connections > .panel').count(), 0, 'no boxes outside rows');
  await page.screenshot({path: join(directory, 'desktop-closed.png'), fullPage: true});

  // Hover peeks over the rows below without moving them.
  const below = '#row-connections-beat-link';
  const before = await top(page, below);
  await page.locator(`${midi} .row__head`).hover();
  await page.waitForFunction(sel => { const style = getComputedStyle(document.querySelector(sel)); return style.display !== 'none' && style.opacity === '1'; }, `${midi} .row__body`);
  assert.equal(await top(page, below), before, 'a peek does not move the rows under it');
  assert.equal(await page.locator(midi).getAttribute('data-open'), null, 'a peek is not a pin');
  await page.screenshot({path: join(directory, 'desktop-peek.png')});
  await page.mouse.move(2, 2);
  await page.waitForFunction(sel => getComputedStyle(document.querySelector(sel)).display === 'none', `${midi} .row__body`);

  // A pointer crossing rows on its way elsewhere never lands on a body that
  // has not shown yet. With the delay stretched so timing can't decide it:
  // resting on Show clock, the row under it is still what a click would hit.
  const slow = await page.addStyleTag({content: '.row { --row-peek-delay: 5s !important; }'});
  const clock = '#row-connections-clock';
  const next = await page.locator('#row-connections-sync .row__head').boundingBox();
  await page.locator(`${clock} .row__head`).hover();
  await page.waitForFunction(sel => getComputedStyle(document.querySelector(sel)).display !== 'none', `${clock} .row__body`);
  assert.equal(await page.locator(`${clock} .row__body`).evaluate(el => getComputedStyle(el).visibility), 'hidden', 'a body waiting to peek is not hit-testable');
  const under = await page.evaluate(([x, y]) => document.elementFromPoint(x, y)?.closest('.row')?.id, [next.x + 40, next.y + next.height / 2]);
  assert.equal(under, 'row-connections-sync', 'a body waiting to peek does not cover the rows under it');
  await page.mouse.move(2, 2);
  await slow.evaluate(el => el.remove());

  // Click pins the row open in place; the neighbour column keeps its place.
  const other = '#row-connections-fog';
  const otherTop = await top(page, other);
  await page.locator(`${midi} .row__head`).click();
  await page.mouse.move(2, 2);
  await page.locator(`${midi}[data-open]`).waitFor(); // click pins
  assert.equal(await page.locator(`${midi} .row__head`).getAttribute('aria-expanded'), 'true');
  assert.equal(await visible(page, `${midi} .row__body`), true, 'a pinned body stays without hover');
  assert.ok(await top(page, below) > before, 'a pinned body pushes the rows under it down');
  assert.equal(await top(page, other), otherTop, 'pinning leaves the other column where it was');
  await page.locator('#midi-input').waitFor();

  // Using a control inside a peek pins it, so the form can't vanish mid-edit.
  const link = '#row-connections-link';
  await page.locator(`${link} .row__head`).hover();
  await page.locator('#link-port').click();
  await page.locator(`${link}[data-open]`).waitFor(); // working in a peek pins it

  // The inline control works without opening the row and does not toggle it.
  const dj = '#row-connections-beat-link';
  const enabled = page.locator(`${dj} .row__control input[type=checkbox]`);
  const was = await enabled.isChecked();
  await enabled.click();
  assert.equal(await enabled.isChecked(), !was, 'the inline Enabled switch toggles');
  await page.mouse.move(2, 2);
  await page.waitForTimeout(400);
  assert.equal(await page.locator(dj).getAttribute('data-open'), null, 'the inline control leaves the row closed');
  await enabled.click();

  // Pins survive another view and a reload.
  await page.locator('nav a[data-view="debug"]').click();
  await page.locator('nav a[data-view="connections"]').click();
  await page.locator(`${midi}[data-open]`).waitFor();
  await page.reload();
  await page.locator(`${midi}[data-open]`).waitFor();
  await page.locator(`${link}[data-open]`).waitFor();

  // Keyboard: the head is a button; Enter unpins.
  await page.locator(`${midi} .row__head`).focus();
  await page.keyboard.press('Enter');
  await page.waitForFunction(sel => !document.querySelector(sel).hasAttribute('data-open'), midi);

  // Unpinning with the pointer still on the row does not peek it back open.
  await page.locator(`${midi} .row__head`).click();
  await page.locator(`${midi}[data-open]`).waitFor();
  await page.locator(`${midi} .row__head`).click();
  await page.waitForFunction(sel => !document.querySelector(sel).hasAttribute('data-open'), midi);
  await page.waitForTimeout(500);
  assert.equal(await visible(page, `${midi} .row__body`), false, 'a row closed under the pointer stays closed');
  await page.mouse.move(2, 2);
  await page.locator(`${midi} .row__head`).hover();
  await page.waitForFunction(sel => getComputedStyle(document.querySelector(sel)).visibility === 'visible', `${midi} .row__body`);
  await page.mouse.move(2, 2);

  // Filter: "/" focuses it, text inside a closed body matches, groups with no
  // hit hide, Escape restores.
  await page.evaluate(() => document.activeElement?.blur());
  await page.keyboard.press('/');
  assert.equal(await page.evaluate(() => document.activeElement?.className), 'view-filter__input', '/ focuses the filter');
  await page.keyboard.type('carabiner');
  await page.locator('#view-connections .view-filter__count').waitFor();
  assert.match(await page.locator('#view-connections .view-filter__count').innerText(), /^1 of \d+ rows$/);
  assert.equal(await visible(page, link), true, 'the row whose body mentions the query stays');
  assert.equal(await visible(page, midi), false, 'other rows hide');
  assert.equal(await visible(page, '[data-row-group="venue"]'), false, 'a group with no hit hides');
  await page.screenshot({path: join(directory, 'desktop-filter.png')});
  await page.keyboard.press('Escape');
  await page.locator('#view-connections .view-filter__count').waitFor({state: 'detached'});
  assert.equal(await visible(page, midi), true, 'Escape clears the filter');
  // Typing "/" in a field types it.
  await page.locator(`${link} .row__head`).scrollIntoViewIfNeeded();
  await page.locator('#view-connections .view-filter__input').fill('');
  await page.locator('#link-port').focus();
  await page.keyboard.press('/');
  assert.notEqual(await page.evaluate(() => document.activeElement?.className), 'view-filter__input', '/ in a field stays there');
  await page.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await page.close();

  // Phone, touch: no hover; a tap pins. Nothing overflows sideways.
  const phone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true, isMobile: true});
  phone.on('pageerror', error => errors.push(String(error)));
  await phone.goto(origin + '/connections');
  await phone.locator(midi).waitFor();
  await phone.evaluate(() => document.fonts.ready);
  // A touch browser widens its layout viewport to fit overflowing content, so
  // compare with the screen, not with innerWidth.
  assert.equal(await phone.evaluate(() => document.documentElement.scrollWidth), 390, 'no sideways scroll on a phone');
  assert.equal(await visible(phone, `${midi} .row__body`), false);
  await phone.locator(`${midi} .row__head`).tap();
  await phone.locator(`${midi}[data-open]`).waitFor();
  const title = await phone.locator('#row-connections-clock .row__title').evaluate(el => el.scrollWidth <= el.clientWidth);
  assert.equal(title, true, 'row titles are not cut off on a phone');
  // A full-page capture drops touch emulation and lays the page out again, so
  // grow the viewport to the page instead.
  await phone.setViewportSize({width: 390, height: await phone.evaluate(() => document.documentElement.scrollHeight)});
  await phone.screenshot({path: join(directory, 'phone-pinned.png')});
  await phone.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await phone.close();

  // Perform below the board: every panel is a row; no card is left there.
  const wander = '#row-perform-wander';
  const perform = await browser.newPage({viewport: {width: 1440, height: 900}});
  perform.on('pageerror', error => errors.push(String(error)));
  await perform.goto(origin + '/perform');
  await perform.locator(wander).waitFor();
  const performRows = await perform.locator('#view-perform .row').evaluateAll(all => all.map(row => row.dataset.row));
  for (const id of ['track-feel', 'group-mixer', 'wander', 'wander-plan', 'autopilot', 'agent-goals', 'group-lighting',
                    'lighting-controls', 'hdr', 'motion', 'response', 'signal-recording', 'rehearsal'])
    assert.ok(performRows.includes('perform/' + id), `Perform has the ${id} row`);
  assert.equal(await perform.locator('#view-perform .row[data-open]').count(), 0, 'Perform rows start closed');
  assert.equal(await perform.locator('#view-perform :is(.performance-live, .performance-tools) > :is(details, .panel:not(.knobs-panel))').count(), 0,
               'no panel card or fold is left beside the rows');
  const groups = await perform.locator('#view-perform .row-group').evaluateAll(all => all.map(g => Math.round(g.getBoundingClientRect().height)));
  assert.ok(groups.every(h => h <= 220), `closed row groups stay compact (${groups})`);
  // The enable switch sits on the row's line and works without opening it.
  const enable = perform.locator('#row-perform-autopilot .row__control input[type=checkbox]');
  assert.equal(await enable.getAttribute('aria-label'), 'Enable autopilot');
  // Peek, then pin; the pinned body takes its place in the flow.
  await perform.locator(`${wander} .row__head`).hover();
  await perform.waitForFunction(sel => getComputedStyle(document.querySelector(sel)).visibility === 'visible', `${wander} .row__body`);
  assert.equal(await perform.locator(`${wander} .row__body`).evaluate(el => getComputedStyle(el).position), 'absolute', 'a peek does not move the layout');
  await perform.locator(`${wander} .row__head`).click();
  await perform.locator(`${wander}[data-open] #auto-start`).waitFor();
  await perform.locator(`${wander} .row__head`).click();
  await perform.locator(`${wander}:not([data-open])`).waitFor();
  await perform.mouse.move(2, 2);
  // "/" reaches Perform's own filter; a word from a closed body finds its row.
  await perform.evaluate(() => document.activeElement?.blur());
  await perform.keyboard.press('/');
  assert.equal(await perform.evaluate(() => document.activeElement?.closest('.view')?.id), 'view-perform', '/ focuses the filter of the view in front');
  await perform.keyboard.type('emitter power');
  await perform.locator('#view-perform .view-filter__count').waitFor();
  assert.deepEqual(await perform.locator('#view-perform .row:not([data-filtered])').evaluateAll(all => all.map(row => row.dataset.row)),
                   ['perform/lighting-controls']);
  assert.equal(await perform.locator('#view-perform .row-group:not([data-filtered])').count(), 1, 'groups without a hit hide');
  await perform.screenshot({path: join(directory, 'perform-filter.png'), fullPage: true});
  await perform.keyboard.press('Escape');
  await perform.locator('#view-perform .view-filter__count').waitFor({state: 'detached'});
  await perform.screenshot({path: join(directory, 'perform-closed.png'), fullPage: true});
  await perform.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await perform.close();

  // Perform on a touch phone: the filter is an icon beside the section tabs
  // until it is used, a tap pins a row, and nothing overflows sideways.
  const livePhone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true, isMobile: true});
  livePhone.on('pageerror', error => errors.push(String(error)));
  await livePhone.goto(origin + '/perform');
  await livePhone.getByRole('button', {name: /^Live ·/}).tap();
  await livePhone.locator(wander).waitFor();
  assert.equal(await livePhone.evaluate(() => document.documentElement.scrollWidth), 390, 'no sideways scroll on Perform on a phone');
  const filterBox = () => livePhone.locator('#view-perform .view-filter').evaluate(el => Math.round(el.getBoundingClientRect().width));
  const folded = await filterBox();
  assert.ok(folded <= 56, `the filter folds to its icon beside the tabs (${folded}px)`);
  const headTouch = await livePhone.locator(`${wander} .row__head`).evaluate(el => el.getBoundingClientRect().height);
  assert.ok(headTouch >= 40, `a row is a touch target on a phone (${headTouch}px)`);
  await livePhone.locator('#view-perform .view-filter__box').tap();
  await livePhone.waitForFunction(() => document.querySelector('#view-perform .view-filter').getBoundingClientRect().width > 300);
  await livePhone.locator('#view-perform .view-filter__input').fill('seed');
  await livePhone.locator('#view-perform .view-filter__count').waitFor();
  await livePhone.locator('#view-perform .view-filter__input').fill('');
  await livePhone.locator(`${wander} .row__head`).tap();
  await livePhone.locator(`${wander}[data-open] #auto-start`).waitFor();
  assert.equal(await livePhone.evaluate(() => document.documentElement.scrollWidth), 390, 'an open row does not widen the page');
  await livePhone.setViewportSize({width: 390, height: await livePhone.evaluate(() => document.documentElement.scrollHeight)});
  await livePhone.screenshot({path: join(directory, 'perform-phone-pinned.png')});
  await livePhone.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await livePhone.close();

  // Perform on a tablet: one column, and the Tools group spans it.
  const tablet = await browser.newPage({viewport: {width: 820, height: 1180}, hasTouch: true});
  tablet.on('pageerror', error => errors.push(String(error)));
  await tablet.goto(origin + '/perform');
  await tablet.locator(wander).waitFor();
  const tabletBoxes = await tablet.evaluate(() => {
    const width = selector => Math.round(document.querySelector(selector).getBoundingClientRect().width);
    return {columns: getComputedStyle(document.querySelector('#view-perform .performance-layout')).gridTemplateColumns.split(' ').length,
            layout: width('#view-perform .performance-layout'),
            tools: width('#view-perform .performance-tools .row-group'),
            live: width('#view-perform .performance-live .row-group'),
            scroll: document.documentElement.scrollWidth};
  });
  assert.equal(tabletBoxes.columns, 1, 'Perform is one column on a tablet');
  assert.ok(tabletBoxes.tools >= tabletBoxes.layout - 2, `Tools spans the column (${tabletBoxes.tools} of ${tabletBoxes.layout}px)`);
  assert.ok(tabletBoxes.live >= tabletBoxes.layout - 2, `Mix spans the column (${tabletBoxes.live} of ${tabletBoxes.layout}px)`);
  assert.equal(tabletBoxes.scroll, 820, 'no sideways scroll on Perform on a tablet');
  // A lazy row mounts its body only once it is pinned.
  const motion = '#row-perform-motion';
  assert.equal(await tablet.locator(`${motion} .modulation-body`).count(), 0, 'Parameter motion renders no form while closed');
  await tablet.locator(`${motion} .row__head`).tap();
  await tablet.locator(`${motion}[data-open] .modulation-body`).waitFor();
  await tablet.setViewportSize({width: 820, height: await tablet.evaluate(() => document.documentElement.scrollHeight)});
  await tablet.screenshot({path: join(directory, 'perform-tablet.png')});
  await tablet.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await tablet.close();

  // Rig & space: the 3D editor on top, then one row per fixture and truss,
  // the room, and every panel, in two columns.
  const rig = await browser.newPage({viewport: {width: 1440, height: 900}});
  rig.on('pageerror', error => errors.push(String(error)));
  await rig.goto(origin + '/rig');
  await rig.locator('#row-rig-room-size').waitFor();
  const fixtureRows = rig.locator('#view-rig .row[data-row^="rig/fixture/"]');
  await fixtureRows.first().waitFor();
  const fixtureCount = await fixtureRows.count();
  assert.ok(fixtureCount >= 2, `one row per fixture (${fixtureCount})`);
  assert.equal(await rig.locator('#view-rig .row[data-open]').count(), 0, 'Rig rows start closed');
  assert.equal(await rig.locator('#view-rig :is(.rig-layout, .rig-help, details.rig-plan-alternative, .truss-editor, section.fixture-library, section.rdm-panel)').count(), 0,
               'no leftover cards under the editor');
  for (const id of ['room-size', 'atmosphere', 'plan', 'fixture-library', 'rdm', 'spatial', 'video-strips', 'shader-cues', 'video-surfaces',
                    'fallback-order', 'translation-preview', 'translation-review'])
    assert.equal(await rig.locator(`#row-rig-${id}`).count(), 1, `Rig has the ${id} row`);
  const firstFixture = fixtureRows.first();
  assert.match(await firstFixture.locator('.row__values').innerText(), /U\d+\s*\d{3}(–\d{3})?/, 'a fixture row shows its address span');
  // Pinning a fixture and editing its address updates the row line (a draft: nothing is saved).
  await firstFixture.locator('.row__head').click();
  const address = firstFixture.getByRole('spinbutton', {name: / Address$/});
  await address.fill('200');
  await rig.waitForFunction(row => /200/.test(row.querySelector('.row__values').innerText), await firstFixture.elementHandle());
  await firstFixture.locator('.row__head').click();
  // A lazy row mounts its editor only while open, and lets go of it when closed.
  const plan = rig.locator('#row-rig-plan');
  assert.equal(await plan.locator('#rig-plan').count(), 0, 'the floor plan is not rendered while its row is closed');
  await plan.locator('.row__head').click();
  await plan.locator('#rig-plan').waitFor();
  await plan.locator('.row__head').click();
  await plan.locator('#rig-plan').waitFor({state: 'detached'});
  // A peek keeps to its box and scrolls inside it; a lazy row mounts on hover.
  const rdmRow = rig.locator('#row-rig-rdm');
  await rdmRow.locator('.row__head').hover();
  await rdmRow.locator('.row__body').waitFor();
  const peek = await rdmRow.locator('.row__body').evaluate(body => ({
    overflow: getComputedStyle(body).overflowY, height: body.getBoundingClientRect().height, limit: innerHeight * 0.6}));
  assert.equal(peek.overflow, 'auto', 'a Rig peek scrolls inside its box');
  assert.ok(peek.height <= peek.limit + 1, `a Rig peek stays within 60vh (${peek.height} of ${peek.limit})`);
  await plan.locator('.row__head').hover();
  await plan.locator('#rig-plan').waitFor();
  await rig.mouse.move(2, 2);
  await plan.locator('#rig-plan').waitFor({state: 'detached'});
  // The group's action adds an item as a row.
  const trussRows = rig.locator('#view-rig .row[data-row^="rig/truss/"]');
  const trusses = await trussRows.count();
  await rig.locator('#view-rig [data-row-group="rig/room"] .row-group__action button').click();
  await rig.waitForFunction(n => document.querySelectorAll('#view-rig .row[data-row^="rig/truss/"]').length === n + 1, trusses);
  // The heading filter narrows fixtures, trusses and panels alike.
  await rig.locator('#view-rig .view-filter__input').fill('rdm');
  await rig.locator('#view-rig .view-filter__count').waitFor();
  assert.deepEqual(await rig.locator('#view-rig .row:not([data-filtered])').evaluateAll(all => all.map(row => row.dataset.row)), ['rig/rdm']);
  await rig.locator('#view-rig .view-filter__input').fill('');
  await rig.screenshot({path: join(directory, 'rig-closed.png'), fullPage: true});
  await rig.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
  await rig.close();

  for (const [name, width, height] of [['tablet', 820, 1180], ['phone', 390, 844]]) {
    const small = await browser.newPage({viewport: {width, height}, hasTouch: true, isMobile: name === 'phone'});
    small.on('pageerror', error => errors.push(String(error)));
    await small.goto(origin + '/rig');
    await small.locator('#row-rig-room-size').waitFor();
    assert.equal(await small.evaluate(() => document.documentElement.scrollWidth), width, `no sideways scroll on Rig on a ${name}`);
    await small.locator('#row-rig-room-size .row__head').tap();
    await small.locator('#row-rig-room-size[data-open] #room-width').waitFor();
    await small.locator('#view-rig .row[data-row^="rig/fixture/"] .row__head').first().tap();
    assert.equal(await small.evaluate(() => document.documentElement.scrollWidth), width, `open Rig rows do not widen a ${name}`);
    if (name === 'phone') {
      const headTouch = await small.locator('#row-rig-room-size .row__head').evaluate(el => el.getBoundingClientRect().height);
      assert.ok(headTouch >= 40, `a Rig row is a touch target on a phone (${headTouch}px)`);
    }
    // Touch: what adds or removes an item is as tall as any other control.
    const control = await small.evaluate(() => parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--control-h')) * parseFloat(getComputedStyle(document.documentElement).fontSize));
    for (const selector of ['#view-rig [data-row-group="rig/room"] .row-group__action button', '#view-rig .row[data-open] .fixture-remove']) {
      const size = await small.locator(selector).first().evaluate(el => el.getBoundingClientRect().height);
      assert.ok(size >= control - 0.5, `${selector} is a full touch control on a ${name} (${size}px of ${control}px)`);
    }
    await small.setViewportSize({width, height: Math.min(12000, await small.evaluate(() => document.documentElement.scrollHeight))});
    await small.screenshot({path: join(directory, `rig-${name}-pinned.png`)});
    await small.evaluate(() => localStorage.removeItem('tolglow.rows-open'));
    await small.close();
  }

  assert.deepEqual(errors, [], 'no page errors');
  console.log('rows-qa ok');
} finally {
  await browser.close();
}
