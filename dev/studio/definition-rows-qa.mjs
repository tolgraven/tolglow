// Definitions as rows (#1488 step 6): every effect, cue and material is a
// one-line row that loads into the editor beside the list; the pointer
// resting on a row peeks at what it holds; the kind of a definition is
// read from its text, so there is no type picker.
//
//   node dev/studio/definition-rows-qa.mjs http://127.0.0.1:8773 target/qa/definition-rows
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build; it publishes two cues and saves one material there.
// Headless Chromium stands in for a desktop with a mouse, a touch tablet
// and a touch phone; not evidence of iPad Safari.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const origin = process.argv[2] || 'http://127.0.0.1:8773';
const directory = process.argv[3] || 'target/qa/definition-rows';
await mkdir(directory, {recursive: true});

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
const errors = [];
const run = Date.now().toString(36);
const effects = '[data-row-group="library/effects"]';
const cues = '[data-row-group="library/cues"]';
const materials = '[data-row-group="library/materials"]';
const state = async () => (await (await fetch(origin + '/api/state', {headers: {accept: 'application/json'}})).json());
// In the window and under nothing (a fixed bar, a toast).
const inView = locator => locator.evaluate(el => {
  const box = el.getBoundingClientRect();
  return el.contains(document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2));
});
const peeking = row => row.locator('.row__body').evaluate(body => {
  const style = getComputedStyle(body);
  return style.display !== 'none' && style.visibility === 'visible' && Number(style.opacity) > 0.99;
});

async function definitions(context) {
  const page = await context.newPage();
  page.on('pageerror', error => errors.push(String(error)));
  await page.goto(origin + '/library');
  await page.locator('#connection-dot.connected').waitFor({state: 'attached'});
  await page.locator(`${effects} .row`).first().waitFor();
  await page.locator(`${materials} .row-group__empty, ${materials} .row`).first().waitFor();
  return page;
}

const source = page => page.locator('#definition-source');
async function publish(page) {
  const reply = page.waitForResponse(response => new URL(response.url()).pathname === '/api/definition' && response.request().method() === 'POST');
  await page.locator('#publish-definition').click();
  const response = await reply;
  assert.ok(response.ok(), `the host accepts the definition (${response.status()})`);
  return response.request().postData();
}

try {
  const desktop = await browser.newContext({viewport: {width: 1440, height: 900}});
  const page = await definitions(desktop);

  // One list, no boxes, no second search, no type picker.
  assert.equal(await page.locator('#view-library h1').textContent(), 'Definitions');
  assert.equal(await page.locator('#view-library .panel').count(), 0, 'no boxes');
  assert.equal(await page.locator('#definition-search, #definition-kind').count(), 0, 'the registry search and the type picker are gone');
  const show = await state();
  assert.equal(await page.locator(`${effects} .row`).count(), show.effects.length, 'a row per effect');
  assert.equal(await page.locator(`${cues} .row`).count(), show.cues.length, 'a row per cue');
  const lines = await page.locator('#definition-list .row').evaluateAll(rows => rows.map(row => row.getBoundingClientRect().height));
  assert.ok(lines.every(line => line <= 30), `a definition is one line (${Math.max(...lines)})`);
  assert.ok(await page.locator('#definition-list').evaluate(list => list.scrollHeight <= list.clientHeight + 1
    && !/auto|scroll/.test(getComputedStyle(list).overflowY)), 'the list is not a scroll box');
  assert.deepEqual(await page.locator(`${effects} .row__title`).allTextContents(),
                   show.effects.map(effect => effect.name).sort((a, b) => a.localeCompare(b)), 'effects by name');
  // The editor sits beside the list.
  const [list, editor] = await page.evaluate(() => ['definition-list', 'definition-editor'].map(id => {
    const box = document.getElementById(id).getBoundingClientRect();
    return {left: box.left, right: box.right, top: box.top};
  }));
  assert.ok(editor.left >= list.right, 'the editor is beside the list at 1440');
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth), 1440, 'no sideways scroll');
  await page.screenshot({path: join(directory, 'desktop-list.png')});

  // Resting on a row peeks at what it holds; nothing loads.
  const ember = page.locator('#row-library-effect-ember');
  const before = await source(page).inputValue();
  await ember.locator('.row__head').hover();
  await page.waitForFunction(() => {
    const body = document.querySelector('#row-library-effect-ember .row__body');
    const style = getComputedStyle(body);
    return style.display !== 'none' && style.visibility === 'visible' && Number(style.opacity) > 0.99;
  });
  const peek = (await ember.locator('.definition-facts').innerText()).replace(/\s+/g, ' ');
  assert.match(peek, /Identifier ember/);
  assert.match(peek, /Outputs color, dimmer/);
  assert.match(peek, /Launched by Ember/);
  assert.equal(await source(page).inputValue(), before, 'a peek loads nothing');
  assert.equal(await ember.getAttribute('data-current'), null);
  await page.screenshot({path: join(directory, 'desktop-peek.png')});

  // The peek lies over the next rows and lets the pointer through: one row down is the next row, whose peek takes over.
  const flash = page.locator('#row-library-effect-flash');
  const head = await flash.locator('.row__head').boundingBox();
  await page.mouse.move(head.x + head.width / 2, head.y + head.height / 2, {steps: 4});
  await page.waitForFunction(() => {
    const style = getComputedStyle(document.querySelector('#row-library-effect-flash .row__body'));
    return style.display !== 'none' && style.visibility === 'visible' && Number(style.opacity) > 0.99;
  });
  assert.equal(await peeking(ember), false, 'the peek left with the pointer');
  await ember.locator('.row__head').hover();

  // A click loads it: the row is the current one, the peek gets out of the way, nothing is pinned.
  await ember.locator('.row__head').click();
  await page.locator('#definition-status').filter({hasText: 'ember · v1'}).waitFor();
  assert.match(await source(page).inputValue(), /:id :ember/);
  assert.equal(await ember.getAttribute('data-current'), '');
  assert.equal(await ember.locator('.row__head').getAttribute('aria-current'), 'true');
  assert.equal(await ember.locator('.row__head').getAttribute('aria-expanded'), null, 'a selecting row has nothing to expand');
  assert.equal(await ember.getAttribute('data-open'), null, 'selecting does not pin');
  assert.equal(await peeking(ember), false, 'the peek closes on the click');
  assert.equal(await page.locator('#definition-list .row[data-current]').count(), 1);
  assert.match(await page.locator('#definition-editor .definition-title').innerText(), /^Ember\s+Effect$/);
  assert.equal(await page.evaluate(() => scrollY), 0, 'beside the list, choosing a row scrolls nothing');
  await page.mouse.move(700, 500);
  await page.screenshot({path: join(directory, 'desktop-loaded.png')});

  // The view's filter is the registry search, and reaches what a row holds.
  await page.locator('#view-library h1').click();
  await page.keyboard.press('/');
  await page.locator('#view-library .view-filter__input:focus').waitFor();
  await page.keyboard.type('sweep');
  await page.locator('#view-library .view-filter__count').waitFor();
  assert.deepEqual(await page.locator('#definition-list .row:visible .row__title').allTextContents(), ['Slow sweep', 'Slow sweep']);
  await page.keyboard.press('Escape');
  assert.equal(await page.locator('#definition-list .row:visible').count(), show.effects.length + show.cues.length);

  // New on the Cues group starts a cue for the show's first effect; it publishes as a cue.
  await page.locator('#new-cue').click();
  await page.locator('#definition-status').filter({hasText: /^New cue$/}).waitFor();
  assert.match(await source(page).inputValue(), /:effect-id :[a-z-]+/);
  assert.equal(await page.locator('#definition-list .row[data-current]').count(), 0, 'a new definition is no row yet');
  assert.match(await page.locator('#definition-editor .definition-title').innerText(), /^New cue\s+not published$/);
  const cueId = `qa-cue-${run}`;
  await source(page).fill(`{:id :${cueId} :version 1 :name "QA cue ${run}" :effect-id :ember :swatch "#f45232" :params {} :duration {:beats 4} :reload-policy :preserve-state}`);
  assert.match(await publish(page), /cues/);
  const made = page.locator(`#row-library-cue-${cueId}`);
  await made.waitFor();
  await page.waitForFunction(id => document.getElementById(id).hasAttribute('data-current'), `row-library-cue-${cueId}`);
  assert.match(await made.locator('.row__line').innerText(), /Ember/, 'a cue named apart from its effect says which effect it launches');

  // The kind is read from the text: a cue pasted over a new effect publishes as a cue.
  await page.locator('#new-definition').click();
  await page.locator('#definition-status').filter({hasText: /^New effect$/}).waitFor();
  const pasted = `qa-pasted-${run}`;
  await source(page).fill(`{:id :${pasted} :version 1 :name "QA pasted ${run}" :effect-id :amber :params {} :duration {:beats 2} :reload-policy :preserve-state}`);
  await publish(page);
  await page.locator(`#row-library-cue-${pasted}`).waitFor();
  assert.equal(await page.locator(`#row-library-effect-${pasted}`).count(), 0);
  assert.ok((await state()).cues.some(cue => cue.id === pasted), 'the show holds it as a cue');

  // Materials are rows too. New puts one in the designer, which takes the editor's place.
  await page.locator('#new-material').click();
  const designer = page.locator('#definition-editor .material-designer');
  await designer.getByText(/^Output /).waitFor();
  assert.match(await designer.locator('.definition-title').innerText(), /^New material\s+not saved$/);
  assert.equal(await page.locator('#definition-editor .definition-editor').isVisible(), false, 'one detail at a time');
  const materialId = `qa/glass-${run}`;
  await designer.getByLabel('Material ID').fill(materialId);
  await designer.getByLabel('Material name').fill(`QA glass ${run}`);
  await designer.getByText(/^Output /).waitFor();
  const written = page.waitForResponse(response => new URL(response.url()).pathname === '/api/materials' && response.request().method() === 'POST');
  await designer.getByRole('button', {name: 'Save material'}).click();
  assert.ok((await written).ok(), 'the host accepts the material');
  const material = page.locator(`${materials} .row`).filter({hasText: `QA glass ${run}`});
  await material.waitFor();
  await page.waitForFunction(name => [...document.querySelectorAll('[data-row-group="library/materials"] .row[data-current]')]
    .some(row => row.textContent.includes(name)), `QA glass ${run}`);
  assert.equal(await designer.getByLabel('Start from a template').count(), 0, 'a saved material is not restarted from a template');
  await page.screenshot({path: join(directory, 'desktop-material.png')});
  // Back to a definition: the editor returns with the text it had, and the material row is current no more.
  await ember.locator('.row__head').click();
  await page.locator('#definition-status').filter({hasText: 'ember · v1'}).waitFor();
  assert.equal(await designer.count(), 0);
  assert.equal(await material.getAttribute('data-current'), null);
  await material.locator('.row__head').click();
  await designer.getByText(/^Output /).waitFor();
  assert.equal(await designer.getByLabel('Material name').inputValue(), `QA glass ${run}`);
  assert.equal(await ember.getAttribute('data-current'), null, 'one current row');
  await desktop.close();

  // A touch tablet: the list beside the editor, which stays in view while the long list scrolls.
  const tablet = await browser.newContext({viewport: {width: 820, height: 1180}, hasTouch: true});
  const pad = await definitions(tablet);
  const heads = await pad.locator('#definition-list .row__head').evaluateAll(els => els.map(el => el.getBoundingClientRect().height));
  assert.ok(heads.every(height => height >= 43.5), `tablet: a row is a touch target (${Math.min(...heads)})`);
  assert.ok(await pad.evaluate(() => document.getElementById('definition-editor').getBoundingClientRect().left
    >= document.getElementById('definition-list').getBoundingClientRect().right), 'tablet: the editor is beside the list');
  const last = pad.locator(`${cues} .row`).last();
  await last.scrollIntoViewIfNeeded();
  assert.ok(await pad.evaluate(() => scrollY) > 200, 'tablet: the list is longer than the window');
  await last.locator('.row__head').tap();
  await pad.locator('#definition-list .row[data-current]').waitFor();
  assert.ok(await inView(pad.locator('#definition-editor .definition-title')), 'tablet: the editor stayed in view');
  assert.ok(await inView(last.locator('.row__title')), 'tablet: and so did the chosen row');
  assert.equal(await pad.evaluate(() => document.documentElement.scrollWidth), 820, 'tablet: no sideways scroll');
  await pad.screenshot({path: join(directory, 'tablet-loaded.png')});
  await tablet.close();

  // A phone: the editor is below the list; choosing a row brings it into view under the top bar.
  const phone = await browser.newContext({viewport: {width: 390, height: 844}, hasTouch: true, isMobile: true});
  const hand = await definitions(phone);
  assert.ok(await hand.evaluate(() => document.getElementById('definition-editor').getBoundingClientRect().top
    >= document.getElementById('definition-list').getBoundingClientRect().bottom), 'phone: the editor is below the list');
  assert.equal(await hand.evaluate(() => document.documentElement.scrollWidth), 390, 'phone: no sideways scroll');
  await hand.screenshot({path: join(directory, 'phone-list.png')});
  await hand.locator('#row-library-effect-ember .row__head').tap();
  await hand.locator('#definition-status').filter({hasText: 'ember · v1'}).waitFor();
  await hand.waitForFunction(() => {
    const title = document.querySelector('#definition-editor .definition-title');
    const box = title.getBoundingClientRect();
    return box.top > 0 && box.bottom < innerHeight && title.contains(document.elementFromPoint(box.left + 4, box.top + box.height / 2));
  });
  assert.equal(await hand.evaluate(() => document.documentElement.scrollWidth), 390);
  await hand.screenshot({path: join(directory, 'phone-loaded.png')});
  // New, from the top of the list, also arrives at the editor.
  await hand.evaluate(() => scrollTo(0, 0));
  await hand.locator('#new-cue').tap();
  await hand.locator('#definition-status').filter({hasText: /^New cue$/}).waitFor();
  await hand.waitForFunction(() => {
    const box = document.querySelector('#definition-editor .definition-title').getBoundingClientRect();
    return box.top > 0 && box.bottom < innerHeight;
  });
  await phone.close();

  assert.deepEqual(errors, []);
  console.log('definition-rows-qa: ok');
} finally {
  await browser.close();
}
