// Definitions as rows (#1488 step 6): every effect, cue and material is a
// one-line row that loads into the editor beside the list; the pointer
// resting on a row peeks at what it holds; the kind of a definition is
// read from its text, so there is no type picker.
//
//   node dev/studio/definition-rows-qa.mjs http://127.0.0.1:8773 target/qa/definition-rows
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build; it publishes two cues and an effect and saves one
// material there.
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
  await page.locator(`${effects} .row[data-row^="library/effect/"]`).first().waitFor();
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
  assert.equal(await page.locator(`${effects} .row[data-row^="library/effect/"]`).count(), show.effects.length, 'a row per effect');
  assert.equal(await page.locator(`${cues} .row[data-row^="library/cue/"]`).count(), show.cues.length, 'a row per cue');
  // The editor starts with an effect the show does not have: that is a row too, the current one.
  const draft = page.locator('#row-library-draft');
  assert.match((await draft.innerText()).replace(/\s+/g, ' '), /^New effect not published$/);
  assert.equal(await page.locator(`${effects} .row`).first().getAttribute('id'), 'row-library-draft');
  assert.deepEqual(await page.locator('#definition-list .row[data-current]').evaluateAll(rows => rows.map(row => row.id)), ['row-library-draft']);
  const published = `${effects} .row[data-row^="library/effect/"]`;
  const lines = await page.locator('#definition-list .row').evaluateAll(rows => rows.map(row => row.getBoundingClientRect().height));
  assert.ok(lines.every(line => line <= 30), `a definition is one line (${Math.max(...lines)})`);
  assert.ok(await page.locator('#definition-list').evaluate(list => list.scrollHeight <= list.clientHeight + 1
    && !/auto|scroll/.test(getComputedStyle(list).overflowY)), 'the list is not a scroll box');
  assert.deepEqual(await page.locator(`${published} .row__title`).allTextContents(),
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
  const all = await page.locator('#definition-list .row').count();
  assert.equal(await page.locator('#definition-list .row:visible').count(), all);
  // It reads what a row is and holds, not the labels of its peek; a group it empties keeps New.
  const filter = page.locator('#view-library .view-filter__input');
  const shown = async query => {
    await filter.fill(query);
    await page.locator('#view-library .view-filter__count').waitFor();
    return page.locator('#definition-list .row:visible').count();
  };
  assert.equal(await shown('cue'), (await state()).cues.length, 'cue finds the cues');
  assert.equal(await shown('emission'), await page.locator('#definition-list .row[data-row-keywords~="emission"]').count(), 'a tag finds its effects');
  assert.ok(await shown('emission') > 0);
  assert.equal(await shown('identifier'), 0, 'a label of the peek is not what a row holds');
  assert.equal(await page.locator('#new-definition:visible, #new-cue:visible, #new-material:visible, #generate-registry-page:visible').count(), 4,
               'an emptied group keeps what adds to it');
  await filter.fill('');
  assert.equal(await page.locator('#definition-list .row:visible').count(), all);

  // Chosen from the keyboard, a row still peeks at the next hover.
  const sage = page.locator('#row-library-effect-sage');
  await sage.locator('.row__head').focus();
  await page.keyboard.press('Enter');
  await page.locator('#definition-status').filter({hasText: 'sage · v1'}).waitFor();
  await sage.locator('.row__head').hover();
  await sage.locator('.definition-facts').waitFor();
  await page.mouse.move(700, 500);

  // The last rows of the list open their peek upward, inside the window.
  const end = page.locator('#definition-list .row').last();
  await end.scrollIntoViewIfNeeded();
  await end.locator('.row__head').hover();
  await end.locator('.definition-facts').waitFor();
  await page.waitForFunction(() => {
    const body = [...document.querySelectorAll('#definition-list .row')].at(-1).querySelector('.row__body');
    const box = body.getBoundingClientRect();
    return getComputedStyle(body).visibility === 'visible' && box.height > 40 && box.bottom <= innerHeight && box.top >= 0;
  });
  await page.mouse.move(700, 500);
  await page.evaluate(() => scrollTo(0, 0));

  // New on the Cues group starts a cue for the show's first effect; it publishes as a cue.
  await page.locator('#new-cue').click();
  await page.locator('#definition-status').filter({hasText: /^New cue$/}).waitFor();
  assert.match(await source(page).inputValue(), /:effect-id :[a-z-]+/);
  assert.deepEqual(await page.locator(`${cues} .row`).first().evaluate(row => [row.id, row.hasAttribute('data-current'), row.querySelector('.row__title').textContent]),
                   ['row-library-draft', true, 'New cue'], 'a new cue is the first row of the cues until it is published');
  assert.match(await page.locator('#definition-editor .definition-title').innerText(), /^New cue\s+not published$/);
  const cueId = `qa-cue-${run}`;
  await source(page).fill(`{:id :${cueId} :version 1 :name "QA cue ${run}" :effect-id :ember :swatch "#f45232" :params {} :duration {:beats 4} :reload-policy :preserve-state}`);
  assert.match(await publish(page), /cues/);
  const made = page.locator(`#row-library-cue-${cueId}`);
  await made.waitFor();
  await page.waitForFunction(id => document.getElementById(id).hasAttribute('data-current'), `row-library-cue-${cueId}`);
  assert.match(await made.locator('.row__line').innerText(), /Ember/, 'a cue named apart from its effect says which effect it launches');
  assert.equal(await draft.count(), 0, 'published, it is its own row');

  // An effect whose outputs are a list and whose tags are no list (the show takes both) is a row like any other.
  await page.locator('#new-definition').click();
  await page.locator('#definition-status').filter({hasText: /^New effect$/}).waitFor();
  const odd = `qa-list-${run}`;
  await source(page).fill(`{:id :${odd} :version 1 :name "QA list ${run}" :tags 5 :duration {:beats 4} :outputs [{:attribute :dimmer :value {:op :const :value 1} :blend :replace}]}`);
  assert.match(await publish(page), /effects/);
  const oddRow = page.locator(`#row-library-effect-${odd}`);
  await oddRow.waitFor();
  await oddRow.scrollIntoViewIfNeeded();
  await oddRow.locator('.row__head').hover();
  await oddRow.locator('.definition-facts').waitFor();
  assert.match((await oddRow.locator('.definition-facts').innerText()).replace(/\s+/g, ' '), /Outputs dimmer .*Tags 5/);
  await page.mouse.move(700, 500);
  await page.evaluate(() => scrollTo(0, 0));

  // The kind is read from the text: a cue pasted over a new effect publishes as a cue.
  await page.locator('#new-definition').click();
  await page.locator('#definition-status').filter({hasText: /^New effect$/}).waitFor();
  const pasted = `qa-pasted-${run}`;
  await source(page).fill(`{:id :${pasted} :version 1 :name "QA pasted ${run}" :effect-id :amber :params {} :duration {:beats 2} :reload-policy :preserve-state}`);
  assert.match(await publish(page), /cues/);
  await page.locator(`#row-library-cue-${pasted}`).waitFor();
  assert.equal(await page.locator(`#row-library-effect-${pasted}`).count(), 0);
  assert.ok((await state()).cues.some(cue => cue.id === pasted), 'the show holds it as a cue');
  // A loaded effect stays an effect whatever keys its text gains: it never lands on the cue of its name.
  await page.locator('#new-cue').click();
  await page.locator('#definition-status').filter({hasText: /^New cue$/}).waitFor();
  await source(page).fill(`{:id :${odd} :version 1 :name "QA list cue ${run}" :effect-id :${odd} :params {} :duration {:beats 4} :reload-policy :preserve-state}`);
  assert.match(await publish(page), /cues/);
  await page.locator(`#row-library-cue-${odd}`).waitFor();
  const namesake = (await state()).cues.find(cue => cue.id === odd);
  await oddRow.locator('.row__head').click();
  await page.locator('#definition-status').filter({hasText: `${odd} · v1`}).waitFor();
  await source(page).fill((await source(page).inputValue()).replace(`{:id :${odd}`, `{:id :${odd} :effect-id :${odd}`));
  assert.match(await publish(page), /"effects"/);
  await page.locator('#definition-status').filter({hasText: /^Published$/}).waitFor();
  assert.deepEqual((await state()).cues.find(cue => cue.id === odd), namesake, 'the cue of that name is as it was');
  assert.match(await page.locator('#definition-editor .definition-title').innerText(), /\s+Effect$/);

  // Text that is not published survives a material: its row is the way back.
  await page.locator('#new-definition').click();
  await page.locator('#definition-status').filter({hasText: /^New effect$/}).waitFor();
  await source(page).fill('{:id :kept :version 1 :name "Kept"}');

  // Materials are rows too. New puts one in the designer, which takes the editor's place.
  await page.locator('#new-material').click();
  const designer = page.locator('#definition-editor .material-designer');
  await designer.getByText(/^Output /).waitFor();
  assert.match(await designer.locator('.definition-title').innerText(), /^New material\s+not saved$/);
  assert.equal(await page.locator('#definition-editor .definition-editor').isVisible(), false, 'one detail at a time');
  assert.deepEqual(await page.locator('#definition-list .row[data-current]').evaluateAll(rows => rows.map(row => row.id)), ['row-library-material-new']);
  await draft.locator('.row__head').click();
  await source(page).waitFor();
  assert.equal(await source(page).inputValue(), '{:id :kept :version 1 :name "Kept"}', 'the editor is as it was left');
  assert.equal(await page.locator('#row-library-material-new').count(), 0, 'an untouched new material leaves no row behind');
  await page.locator('#new-material').click();
  await designer.getByText(/^Output /).waitFor();
  const materialId = `qa/glass-${run}`;
  await designer.getByLabel('Material ID').fill(materialId);
  await designer.getByLabel('Material name').fill(`QA glass ${run}`);
  await designer.getByText(/^Output /).waitFor();
  const written = page.waitForResponse(response => new URL(response.url()).pathname === '/api/materials' && response.request().method() === 'POST');
  await designer.getByRole('button', {name: 'Save material'}).click();
  assert.ok((await written).ok(), 'the host accepts the material');
  const material = page.locator(`${materials} .row[data-row^="library/material/"]`).filter({hasText: `QA glass ${run}`});
  await material.waitFor();
  await page.waitForFunction(name => [...document.querySelectorAll('[data-row-group="library/materials"] .row[data-row^="library/material/"][data-current]')]
    .some(row => row.textContent.includes(name)), `QA glass ${run}`);
  assert.equal(await designer.getByLabel('Start from a template').count(), 0, 'a saved material is not restarted from a template');
  await page.screenshot({path: join(directory, 'desktop-material.png')});
  // To a definition and back: the material row is current no more, and what was changed in the designer is kept.
  await designer.getByLabel('Material name').fill(`QA glass ${run} edited`);
  await ember.locator('.row__head').click();
  await page.locator('#definition-status').filter({hasText: /^ember · v\d+$/}).waitFor();
  assert.equal(await designer.count(), 0);
  assert.equal(await material.getAttribute('data-current'), null);
  await material.locator('.row__head').click();
  await designer.getByText(/^Output /).waitFor();
  assert.equal(await designer.getByLabel('Material name').inputValue(), `QA glass ${run} edited`);
  assert.equal(await ember.getAttribute('data-current'), null, 'one current row');
  // So is it across another view.
  await page.locator('nav button, nav a').filter({hasText: 'Perform'}).first().click();
  await page.locator('#view-perform:not([hidden])').waitFor();
  await page.locator('nav button, nav a').filter({hasText: 'Definitions'}).first().click();
  await designer.getByText(/^Output /).waitFor();
  assert.equal(await designer.getByLabel('Material name').inputValue(), `QA glass ${run} edited`);
  // Reload library reads the show's copy again.
  await designer.getByRole('button', {name: 'Reload library'}).click();
  await page.waitForFunction(name => [...document.querySelectorAll('.material-designer label')]
    .find(label => label.textContent.startsWith('Material name'))?.querySelector('input')?.value === name, `QA glass ${run}`);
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
