// Compose as rows (#1488 step 5): one row per saved macro or sequence and
// one per variable chain, the draft editor inside the row it edits, a
// read-only peek on the others, and the identifier derived from the name.
//
//   node dev/studio/compose-rows-qa.mjs http://127.0.0.1:8773 target/qa/compose-rows
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build; it saves three compositions and one variable chain
// there. Headless Chromium stands in for a desktop with a mouse, a touch
// tablet and a touch phone; not evidence of iPad Safari.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const origin = process.argv[2] || 'http://127.0.0.1:8773';
const directory = process.argv[3] || 'target/qa/compose-rows';
await mkdir(directory, {recursive: true});

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
const errors = [];
const run = Date.now().toString(36);
const compositions = '[data-row-group="compose/compositions"]';
const variables = '[data-row-group="compose/variables"]';
const state = async () => (await (await fetch(origin + '/api/state', {headers: {accept: 'application/json'}})).json());
const saved = async id => (await state()).compositions.find(item => item.id === id);
const shown = (page, selector) => page.locator(selector).first().evaluate(el => el.checkVisibility());
const open = row => row.evaluate(el => el.hasAttribute('data-open'));
// ui/row's id-part: an identifier as part of an element id.
const part = id => id.replace(/[^A-Za-z0-9-]/g, c => '_' + c.charCodeAt(0).toString(16));
// In the window and under nothing (a fixed bar, a toast).
const inView = locator => locator.evaluate(el => {
  const box = el.getBoundingClientRect();
  return el.contains(document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2));
});

// Unpin an open row and wait until its body has left the layout (it fades
// out first), so the next click lands where it was aimed.
async function close(page, row) {
  await row.locator('.row__head').click();
  // Off the rows: a hovered row peeks, and the page's last row then makes
  // the page longer while the next click scrolls to its target.
  await page.mouse.move(5, 5);
  await page.waitForFunction(id => {
    const el = document.getElementById(id);
    return !el.hasAttribute('data-open') && getComputedStyle(el.querySelector('.row__body')).display === 'none';
  }, await row.getAttribute('id'));
}

async function compose(context) {
  const page = await context.newPage();
  page.on('pageerror', error => errors.push(String(error)));
  await page.goto(origin + '/compose');
  await page.locator('#connection-dot.connected').waitFor({state: 'attached'});
  await page.locator(compositions).waitFor();
  return page;
}

// A draft made with New: name it, add cues, save. Returns its row.
async function make(page, name, cues, {mode, loop} = {}) {
  await page.locator('#new-composition').click();
  const draft = page.locator('#row-compose-draft');
  await draft.locator('#composition-name').waitFor();
  await page.waitForFunction(() => document.querySelector('#composition-name').value === 'New composition'
                                   && !document.querySelector('.composition-slot'));
  assert.ok(await open(draft), 'New opens the draft row');
  // New may be far from the draft's row, and its own button keeps no focus worth having.
  await page.locator('#composition-name:focus').waitFor();
  assert.ok(await inView(draft.locator('#composition-name')), 'New brings the draft into view');
  assert.match(await draft.locator('.composition-identifier').textContent(), /^Will save as /, 'an unsaved draft says what it will save as');
  await page.locator('#composition-name').fill(name);
  for (const [index, cue] of cues.entries()) {
    await page.locator('#slot-cue').selectOption(cue);
    await page.locator('#add-slot').click();
    await page.locator('.composition-slot').nth(index).waitFor();
  }
  if (loop) await page.locator('#composition-loop').selectOption(loop);
  if (mode) await page.locator('#composition-mode').selectOption(mode);
  const expected = await page.locator('#composition-id').textContent();
  const reply = page.waitForResponse(response => new URL(response.url()).pathname === '/api/composition');
  await page.locator('#save-composition').click();
  assert.ok((await reply).ok(), 'the host accepts the composition');
  const row = page.locator('#row-compose-composition-' + part(expected));
  await row.waitFor();
  // The editor arrives in the saved row, which opens for it.
  await row.locator('#composition-name').waitFor();
  assert.match(await row.locator('.composition-identifier').textContent(), /^Saved as /);
  return {row, id: expected};
}

try {
  const desktop = await browser.newContext({viewport: {width: 1440, height: 900}});
  const page = await compose(desktop);

  // No panel chrome left, and the view names itself once.
  assert.equal(await page.locator('#view-compose .panel').count(), 0, 'no boxes outside rows');
  assert.equal(await page.locator('#view-compose h1').textContent(), 'Compose');

  // The identifier follows the name of a draft, numbered past saved ones.
  const drift = await make(page, `Evening drift ${run}`, ['amber', 'breathe', 'ember', 'moon'], {loop: 'loop'});
  assert.equal(drift.id, `evening-drift-${run}`, 'the identifier is the name as a slug');
  assert.ok(await saved(drift.id), 'saved under the derived identifier');
  assert.equal(await page.locator('#composition-id').evaluate(el => el.tagName), 'CODE', 'the identifier is a reading, not a field');
  assert.equal(await page.locator('#view-compose input[id=composition-id]').count(), 0);
  // The editor moved from the draft row into the saved row, which is open.
  await page.locator('#row-compose-draft').waitFor({state: 'detached'});
  assert.ok(await open(drift.row), 'the saved row is open after the first save');
  assert.equal(await drift.row.locator('#composition-name').inputValue(), `Evening drift ${run}`, 'and holds the editor');
  assert.match(await drift.row.locator('.row__line').textContent(), /loop.*4 steps.*editing/, 'the line says how it plays');

  // A second draft with the same name never replaces the first.
  const twin = await make(page, `Evening drift ${run}`, ['flash'], {mode: 'macro'});
  assert.equal(twin.id, `evening-drift-${run}-2`, 'a taken identifier is numbered');
  assert.equal((await saved(drift.id)).slots.length, 4, 'the first composition is untouched');
  assert.equal((await saved(twin.id)).slots.length, 1);
  assert.match(await twin.row.locator('.row__line').textContent(), /macro1 cue(?!s)/);
  // Two rows of one name tell themselves apart by identifier.
  assert.ok((await drift.row.locator('.row__line').textContent()).includes(drift.id), 'a twin shows its identifier');
  assert.ok((await twin.row.locator('.row__line').textContent()).includes(twin.id));

  // Identifiers that differ only in punctuation are different rows.
  assert.equal(new Set(['dot.x', 'dot/x', 'dot-x'].map(part)).size, 3);

  // Renaming a saved composition keeps its identifier: no second one appears.
  const before = (await state()).compositions.length;
  await twin.row.locator('#composition-name').fill(`Blackout hit ${run}`);
  assert.equal(await page.locator('#composition-id').textContent(), twin.id, 'a saved identifier does not follow the name');
  const renamed = page.waitForResponse(response => new URL(response.url()).pathname === '/api/composition');
  await page.locator('#save-composition').click();
  assert.ok((await renamed).ok());
  await page.locator(`${compositions} .row__title`, {hasText: `Blackout hit ${run}`}).waitFor();
  assert.equal((await drift.row.locator('.row__line').textContent()).includes(drift.id), false, 'a name of its own needs no identifier');
  assert.equal((await state()).compositions.length, before, 'renaming made no new composition');
  assert.equal((await saved(twin.id)).name, `Blackout hit ${run}`);

  const build = await make(page, `Slow build ${run}`, ['sage', 'orchid', 'indigo'], {});
  const rows = page.locator(`${compositions} .row`);
  assert.ok(await rows.count() >= 3);

  // One editor at a time: the other rows show what they hold, read only.
  assert.equal(await page.locator('#view-compose .composition-editor').count(), 1, 'one draft, one editor');
  await close(page, drift.row);   // it was pinned by the save
  await page.mouse.move(5, 600);
  await drift.row.locator('.row__head').hover();
  // The peek waits out its delay hidden, so wait for what a person sees.
  await page.waitForFunction(id => {
    const body = document.getElementById(id)?.querySelector('.row__body');
    const style = body && getComputedStyle(body);
    return style && style.display !== 'none' && style.visibility === 'visible' && Number(style.opacity) > 0.99
      && body.getBoundingClientRect().height > 40;
  }, await drift.row.getAttribute('id'));
  assert.equal(await open(drift.row), false, 'a peek does not pin the row');
  assert.deepEqual((await drift.row.locator('.compose-steps').innerText()).split('\n').filter(Boolean),
                   ['Amber', '1 beat', 'Breathe', '1 beat', 'Ember', '1 beat', 'Moon', '1 beat'], 'the peek lists the steps in order');
  assert.equal(await drift.row.locator('.compose-summary input, .compose-summary select').count(), 0, 'the peek has no fields');
  await page.screenshot({path: join(directory, 'desktop-peek.png')});
  await page.mouse.move(5, 600);

  // Edit loads it into the editor, inside its own row, which opens.
  await drift.row.locator('.row__head').hover();
  await drift.row.getByRole('button', {name: 'Edit'}).click();
  await drift.row.locator('#composition-name').waitFor();
  await page.waitForFunction(id => document.getElementById(id).hasAttribute('data-open'), await drift.row.getAttribute('id'));
  assert.ok(await drift.row.evaluate(el => el.contains(document.activeElement)), 'Edit leaves focus in the row');
  assert.equal(await page.locator('#view-compose .composition-editor').count(), 1);
  assert.equal(await build.row.locator('.composition-editor').count(), 0, 'the editor left the row it was in');
  assert.equal(await page.locator('#composition-loop').inputValue(), 'loop');
  assert.equal(await page.locator('.composition-slot').count(), 4);
  // At this width the step lines stay on one line each.
  const heights = await page.locator('.composition-slot').evaluateAll(els => els.map(el => el.getBoundingClientRect().height));
  assert.ok(heights.every(height => height <= 60), `step lines are one line at 1440 (${heights})`);
  await page.screenshot({path: join(directory, 'desktop-editing.png')});

  // Play and Stop on the row line, without opening anything.
  await close(page, build.row);   // it was pinned by its save
  // The "saved" toast sits over the end of the page's last row for a moment.
  await page.locator('#toast').waitFor({state: 'detached'});
  const play = build.row.locator('.row__control button');
  assert.equal(await play.textContent(), 'Play');
  const started = page.waitForResponse(response => new URL(response.url()).pathname === '/api/composition/run');
  await play.click();
  assert.ok((await started).request().postData().includes(build.id), 'Play runs that row\'s composition');
  await build.row.locator('.row__control button', {hasText: 'Stop'}).waitFor();
  assert.match(await build.row.locator('.row__line').textContent(), /playing/);
  assert.equal(await open(build.row), false, 'Play does not open the row');
  const stopped = page.waitForResponse(response => new URL(response.url()).pathname === '/api/composition/stop');
  await build.row.locator('.row__control button').click();
  assert.ok((await stopped).request().postData().includes(build.id), 'Stop stops it');
  await build.row.locator('.row__control button', {hasText: 'Play'}).waitFor();

  // The filter reaches step names inside closed rows.
  await page.locator('#view-compose h1').click();   // focus off the buttons, on nothing that takes text
  await page.keyboard.press('/');
  await page.locator('#view-compose .view-filter__input:focus').waitFor();
  await page.keyboard.type('orchid');
  await page.locator('#view-compose .view-filter__count').waitFor();
  assert.equal(await shown(page, `#${await build.row.getAttribute('id')}`), true, 'a row matches by a step inside it');
  assert.equal(await shown(page, `#${await twin.row.getAttribute('id')}`), false, 'rows without the word are hidden');
  // The row being edited lists every cue in its "Cue to add" picker; that is not a match.
  assert.equal(await shown(page, `#${await drift.row.getAttribute('id')}`), false, 'a picker\'s other choices do not match');
  await page.keyboard.press('Escape');
  assert.equal(await shown(page, `#${await twin.row.getAttribute('id')}`), true);

  // Variable chains: Add chain finds a variable in a row of its own.
  const group = page.locator(variables);
  const path = `qa chain-${run}`;
  await group.getByRole('button', {name: 'Add chain'}).click();
  const finder = page.locator('#row-compose-variable-new');
  await finder.waitFor();
  assert.ok(await open(finder), 'the finder row opens');
  await finder.getByText('Enter a variable path').click();
  await finder.getByLabel('Nested keys, separated by spaces').fill(path);
  await finder.getByRole('button', {name: 'Use path'}).click();
  await finder.getByLabel('New block').selectOption({label: 'Pulse'});   // a block that keeps a number a number
  await finder.getByRole('button', {name: 'Add stage'}).click();
  await finder.getByRole('button', {name: 'Save variable chain'}).click();
  await group.getByText('Variable chain saved.').waitFor();
  // The first save gives the chain its own row, open with the editor, and ends the search.
  await finder.waitFor({state: 'detached'});
  const chain = page.locator(`${variables} .row`).filter({has: page.locator('.row__title', {hasText: `qa / chain-${run}`})});
  await chain.waitFor();
  assert.ok(await open(chain), 'the saved chain\'s row is open');
  assert.equal(await chain.locator('.variable-block-editor').count(), 1, 'and holds the editor');
  assert.match(await chain.locator('.row__line').textContent(), /1 stage(?!s).*editing/);
  assert.equal(await group.getByRole('button', {name: 'Add chain'}).count(), 1, 'the group offers Add chain again');
  await close(page, chain);   // the operator may close it; it is still the chain in the editor

  // Another session sees the chain as a read-only peek with Edit.
  const elsewhere = await browser.newContext({viewport: {width: 1440, height: 900}});   // its own stored pins
  const second = await compose(elsewhere);
  const other = second.locator(`${variables} .row`).filter({has: second.locator('.row__title', {hasText: `qa / chain-${run}`})});
  await other.waitFor();
  assert.equal(await open(other), false, 'rows start closed in another session');
  await other.locator('.row__head').click();
  await other.locator('.variable-chain-summary').waitFor();
  assert.match(await other.locator('.variable-chain-stages').textContent(), /^The live value through .+\.$/);
  assert.equal(await other.locator('.variable-chain-summary input, .variable-chain-summary select').count(), 0);
  await second.screenshot({path: join(directory, 'desktop-chain-summary.png')});
  await other.getByRole('button', {name: 'Edit'}).click();
  await other.locator('.variable-block-editor').waitFor();
  await other.getByRole('button', {name: 'Remove chain'}).click();
  await second.locator(variables).getByText('Variable chain removed.').waitFor();
  await other.waitFor({state: 'detached'});
  // The first session was editing that chain in a row it had closed. The
  // row is gone; its editor is not lost: it shows in the finder's row.
  await chain.waitFor({state: 'detached'});
  await finder.locator('.variable-block-editor').waitFor();
  assert.ok(await open(finder), 'an editor whose chain was removed elsewhere stays in view');
  // Saved elsewhere again, the chain gets its row back, and the editor
  // arrives in it open, though nothing here asked for that row.
  await second.locator(variables).getByRole('button', {name: 'Add chain'}).click();
  const refinder = second.locator('#row-compose-variable-new');
  await refinder.getByText('Enter a variable path').click();
  await refinder.getByLabel('Nested keys, separated by spaces').fill(path);
  await refinder.getByRole('button', {name: 'Use path'}).click();
  await refinder.getByLabel('New block').selectOption({label: 'Pulse'});
  await refinder.getByRole('button', {name: 'Add stage'}).click();
  await refinder.getByRole('button', {name: 'Save variable chain'}).click();
  await second.locator(variables).getByText('Variable chain saved.').waitFor();
  await chain.locator('.variable-block-editor').waitFor();
  await page.waitForFunction(id => document.getElementById(id)?.hasAttribute('data-open'), await chain.getAttribute('id'));
  assert.equal(await finder.count(), 0, 'and the finder row is gone again');
  await other.getByRole('button', {name: 'Remove chain'}).click();
  await other.waitFor({state: 'detached'});
  await elsewhere.close();

  // Closed, the view fits one screen at this size with no sideways scroll.
  await page.evaluate(() => { localStorage.removeItem('tolglow.rows-open'); });
  await page.reload();
  await page.locator(`${compositions} .row`).first().waitFor();
  assert.deepEqual(await page.locator('#view-compose .row[data-open]').evaluateAll(els => els.map(el => el.id)), [], 'rows start closed');
  assert.equal(await page.locator('#row-compose-draft').count(), 0, 'the untouched starting draft has no row once compositions exist');
  // Closed, a composition costs one line: the view fits a screen until a
  // show holds more than about twenty of them.
  const [height, width, lines] = await page.evaluate(() => [document.documentElement.scrollHeight, document.documentElement.scrollWidth,
    [...document.querySelectorAll('#view-compose .row')].map(row => row.getBoundingClientRect().height)]);
  assert.ok(lines.every(line => line <= 30), `a closed row is one line (${Math.max(...lines)})`);
  assert.ok(height <= Math.max(900, 300 + 27 * lines.length), `closed Compose is its rows and little else (${height} for ${lines.length} rows)`);
  assert.equal(width, 1440, 'no sideways scroll');
  await page.screenshot({path: join(directory, 'desktop-closed.png')});
  await desktop.close();

  // Touch: a tap pins, the editor stacks, nothing scrolls sideways.
  for (const [label, viewport, isMobile] of [['tablet', {width: 820, height: 1180}, false], ['phone', {width: 390, height: 844}, true]]) {
    const context = await browser.newContext({viewport, hasTouch: true, isMobile});
    const touch = await compose(context);
    const row = touch.locator(`${compositions} .row`).filter({has: touch.locator('.row__title', {hasText: `Evening drift ${run}`})}).first();
    await row.waitFor();
    assert.equal(await open(row), false);
    await row.locator('.row__head').tap();
    await row.locator('.compose-summary').waitFor();
    await row.getByRole('button', {name: 'Edit'}).tap();
    await row.locator('#composition-name').waitFor();
    // The editor is taller than the screen: its row starts below the shell's top bar, not under it.
    await touch.waitForFunction(id => document.getElementById(id).contains(document.activeElement), await row.getAttribute('id'));
    assert.ok(await inView(row.locator('.row__head .row__title')), `${label}: Edit leaves the row's head in view`);
    const add = await row.locator('.add-slot').evaluate(el => [...el.children].every(child => child.getBoundingClientRect().right <= innerWidth));
    assert.ok(add, `${label}: the controls that add a step stay inside the window`);
    const control = await row.locator('.row__control button').evaluate(el => el.getBoundingClientRect().height);
    assert.ok(control >= 43.5, `${label}: Play is a touch target (${control})`);
    const sizes = await row.locator('.composition-editor').locator('button, select, #composition-name')
      .evaluateAll(els => els.filter(el => el.checkVisibility()).map(el => Math.round(el.getBoundingClientRect().height)));
    assert.ok(sizes.every(size => size >= 43), `${label}: the editor's buttons, pickers and name are touch targets (${sizes})`);
    assert.equal(await touch.evaluate(() => document.documentElement.scrollWidth), viewport.width, `${label}: no sideways scroll`);
    await touch.screenshot({path: join(directory, `${label}-editing.png`)});
    // New, from the top of a list that fills the screen: the draft's row is in view, ready to name.
    await touch.evaluate(() => scrollTo(0, 0));
    await touch.locator('#new-composition').tap();
    await touch.locator('#row-compose-draft #composition-name:focus').waitFor();
    assert.ok(await inView(touch.locator('#row-compose-draft #composition-name')), `${label}: New brings the draft into view`);
    assert.equal(await touch.evaluate(() => document.documentElement.scrollWidth), viewport.width);
    await context.close();
  }

  assert.deepEqual(errors, []);
  console.log('compose-rows-qa: ok');
} finally {
  await browser.close();
}
