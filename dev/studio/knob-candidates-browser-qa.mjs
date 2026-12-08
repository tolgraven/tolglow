// Run through tolglow.qa.knob-candidates-browser. Phase "browser" suggests a
// multi-param in Studio with one click, opens a row and pins a character.
// Phase "rerolls" sweeps a REPL seed-11 suggestion in the Room, rerolls twice
// and keeps one. Phase "insufficient" shows a REPL selection with too few
// parameters explained. Phase "repl" checks that a REPL generation and
// audition reached the open page, then the phone layout. docs/generated-knobs.md (#667).
import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, directory, phase] = process.argv.slice(2);
await mkdir(directory, {recursive: true});

async function state(page) {
  const response = await page.request.get(origin + '/api/state', {headers: {accept: 'application/json'}});
  assert.ok(response.ok());
  return response.json();
}

async function eventually(check, what) {
  for (let attempt = 0; attempt < 80; attempt++) {
    const value = await check();
    if (value) return value;
    await new Promise(done => setTimeout(done, 100));
  }
  throw new Error(`timed out waiting for ${what}`);
}

async function setSlider(slider, value) {
  await slider.evaluate((element, v) => {
    const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value').set;
    setter.call(element, String(v));
    element.dispatchEvent(new Event('input', {bubbles: true}));
    element.dispatchEvent(new Event('change', {bubbles: true}));
  }, value);
}

const candidateOf = async page => (await state(page))['knob-candidates'];

async function linkLabels(panel) {
  return panel.locator('li.suggestion-link .suggestion-link__label').allTextContents();
}

const seedOf = async card => (await card.locator('.suggestion__meta').getAttribute('title')).match(/Seed (-?\d+)/)[1];

// One click: the show picks the seed and the character. The seed is random
// here, so this phase checks only what holds for any suggestion.
async function browserPhase(page) {
  await page.goto(origin + '/perform');
  const panel = page.getByRole('region', {name: 'Multi-params'});
  await panel.waitFor();
  await panel.getByRole('button', {name: 'Multi-param', exact: true}).click();
  const card = panel.getByRole('article', {name: 'Suggested multi-param'});
  await card.waitFor();
  await eventually(async () => (await linkLabels(panel)).length >= 2, 'suggested links');
  const first = await linkLabels(panel);
  assert.equal(String((await candidateOf(page)).candidate.seed), await seedOf(card), 'the card names the shared seed');
  // Every row is one line; hover previews its detail, the row button opens it.
  const row = card.locator('li.suggestion-link').first();
  const detail = row.locator('.suggestion-link__detail');
  await page.mouse.move(0, 0);
  assert.equal(await detail.isVisible(), false, 'detail closed at rest');
  assert.equal(await row.locator('.suggestion-glyph').count(), 1, 'each row draws its shape');
  await row.hover();
  await detail.waitFor();
  await page.mouse.move(0, 0);
  await eventually(async () => !(await detail.isVisible()), 'hover preview closes');
  const summary = row.locator('button.suggestion-link__summary');
  await summary.focus();
  await page.keyboard.press('Enter');
  await eventually(async () => (await summary.getAttribute('aria-expanded')) === 'true', 'opened from the keyboard');
  assert.ok(await detail.isVisible(), 'detail open without hover');
  await panel.screenshot({path: join(directory, 'candidate-panel-first.png')});

  // A pinned character, then discard: the + Multi-param button gets focus back.
  await panel.getByRole('button', {name: 'Suggest Colour'}).click();
  await eventually(async () => {
    const c = await candidateOf(page);
    return c?.candidate?.character === 'colour' || c?.status === 'insufficient';
  }, 'colour suggestion or an explanation');
  if (await card.count()) {
    await card.getByRole('button', {name: 'Discard'}).click();
    await eventually(async () => (await card.count()) === 0, 'discarded');
    await eventually(async () => page.evaluate(() => document.activeElement?.textContent === 'Multi-param'), 'focus returns');
  }
  return {first};
}

// The REPL generated seed 11, so this phase repeats the verified mappings:
// sweep, two rerolls, keep.
async function rerollPhase(page) {
  await page.goto(origin + '/perform');
  const panel = page.getByRole('region', {name: 'Multi-params'});
  const card = panel.getByRole('article', {name: 'Suggested multi-param'});
  await card.waitFor();
  await eventually(async () => (await seedOf(card)) === '11', 'seed 11');
  const first = await linkLabels(panel);
  assert.ok(first.length >= 2, JSON.stringify(first));

  // Sweep to the top: the Room shows the suggestion, live output and knobs are unchanged.
  const before = await state(page);
  await setSlider(card.getByLabel('Sweep the suggestion in the Room'), 1);
  const banner = page.getByRole('status', {name: 'Room draft audition'});
  await banner.waitFor();
  await eventually(async () => (await banner.textContent()).includes('Suggested multi-param'), 'suggestion banner');
  await eventually(async () => (await candidateOf(page))?.audition?.value === 1, 'audition at 1');
  const auditioned = await state(page);
  assert.deepEqual(auditioned.knobs.knobs, before.knobs.knobs, 'saved knobs unchanged');
  const params = show => Object.fromEntries(show.instances.map(i => [i.id, i.params]));
  assert.deepEqual(params(auditioned), params(before), 'live parameters unchanged');
  assert.equal(await banner.getByRole('button', {name: 'Apply'}).count(), 0, 'a suggestion cannot be applied as a scene');
  // Let the Room draw a few audition frames before the picture.
  await page.waitForTimeout(1500);
  await page.locator('#preview-panel').screenshot({path: join(directory, 'room-candidate-audition.png')});
  await panel.screenshot({path: join(directory, 'candidate-panel-seed-11.png')});

  // Two rerolls give two more distinct mappings, and the audition follows each.
  const seen = [JSON.stringify(first)];
  for (const seed of [12, 13]) {
    await card.getByRole('button', {name: 'Reroll'}).click();
    await eventually(async () => (await card.count()) === 1 && (await seedOf(card)) === String(seed), `seed ${seed}`);
    await eventually(async () => (await candidateOf(page))?.audition?.['draft-revision'] >= seed - 11, 'audition follows');
    seen.push(JSON.stringify(await linkLabels(panel)));
  }
  assert.equal(new Set(seen).size, 3, `three distinct suggestions: ${seen.join(' | ')}`);
  await panel.screenshot({path: join(directory, 'candidate-panel-seed-13.png')});

  // Keep the third: it becomes an ordinary multi-param with its recipe; the audition ends.
  await card.getByLabel('Suggested multi-param name').fill('Lift');
  await card.getByRole('button', {name: 'Keep', exact: true}).click();
  await panel.locator('article.knob-card', {hasText: 'Lift'}).waitFor();
  await eventually(async () => !(await candidateOf(page))?.candidate, 'suggestion cleared');
  await eventually(async () => (await banner.count()) === 0, 'audition ended');
  const kept = (await state(page)).knobs.knobs.find(knob => knob.name === 'Lift');
  assert.equal(kept.recipe.seed, 13);
  assert.equal(kept.value, 1);
  await panel.getByRole('button', {name: /Regenerate Lift/}).waitFor();
  await panel.screenshot({path: join(directory, 'kept-knob.png')});
  return {seen, kept: {name: kept.name, recipe: kept.recipe}};
}

// The REPL asked for only the two cues without parameters: the card explains why.
async function insufficientPhase(page) {
  await page.goto(origin + '/perform');
  const panel = page.getByRole('region', {name: 'Multi-params'});
  const why = panel.locator('.suggestion-empty');
  await why.waitFor();
  await why.locator('summary').click();
  const explanation = await why.textContent();
  assert.match(explanation, /No parameter in the selection can be generated/);
  assert.match(explanation, /gather-path The cue has no parameters/);
  await panel.screenshot({path: join(directory, 'candidate-too-few.png')});
  await why.getByRole('button', {name: 'Dismiss'}).click();
  await eventually(async () => (await why.count()) === 0, 'dismissed');
  return {explanation};
}

async function replPhase(page) {
  await page.goto(origin + '/perform');
  const panel = page.getByRole('region', {name: 'Multi-params'});
  await panel.waitFor();
  const card = panel.getByRole('article', {name: 'Suggested multi-param'});
  await card.waitFor();
  await eventually(async () => (await seedOf(card)) === '30', 'REPL suggestion');
  assert.match(await card.locator('.suggestion__meta').textContent(), /^Colour/);
  const slider = card.getByLabel('Sweep the suggestion in the Room');
  await eventually(async () => (await slider.inputValue()) === '0.2', 'REPL audition value');
  const banner = page.getByRole('status', {name: 'Room draft audition'});
  await eventually(async () => (await banner.textContent()).includes('at 0.20'), 'REPL audition banner');
  await panel.screenshot({path: join(directory, 'candidate-panel-after-repl.png')});

  // Phone width: the card fits without horizontal scrolling.
  await page.setViewportSize({width: 390, height: 1400});
  // Phone width shows one Perform section at a time; the panel is under Live.
  await page.getByRole('group', {name: 'Performance sections'}).getByRole('button', {name: /^Live/}).click();
  await card.waitFor();
  // Open the longest row: its detail must wrap, not push the card wider.
  await card.locator('button.suggestion-link__summary').first().click();
  const overflow = await panel.evaluate(root => root.scrollWidth - root.clientWidth);
  const wide = await panel.evaluate(root => [...root.querySelectorAll('*')]
    .filter(e => e.getBoundingClientRect().right > root.getBoundingClientRect().right + 1)
    .slice(0, 6).map(e => `${e.tagName}.${e.className?.baseVal ?? e.className}`));
  assert.ok(overflow <= 1, `panel overflows by ${overflow}px at phone width: ${wide.join(', ')}`);
  await panel.screenshot({path: join(directory, 'candidate-panel-phone.png')});
  return {labels: await linkLabels(panel), slider: await slider.inputValue()};
}

const context = await chromium.launchPersistentContext(resolve('target/knob-candidates-chrome'), {
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--headless=new', '--use-angle=metal', '--disable-dev-shm-usage'],
  viewport: {width: 1440, height: 1400},
});
try {
  const page = await context.newPage();
  page.setDefaultTimeout(10000);
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  const report = await ({repl: replPhase, insufficient: insufficientPhase, rerolls: rerollPhase}[phase] || browserPhase)(page).catch(async error => {
    await page.screenshot({path: join(directory, `candidates-${phase}-failure.png`), fullPage: true});
    throw error;
  });
  assert.deepEqual(errors, []);
  await writeFile(join(directory, `candidates-${phase}.json`), JSON.stringify(report, null, 2));
  console.log(`knob candidates ${phase} phase passed`, JSON.stringify(report));
} finally {
  await context.close();
}
