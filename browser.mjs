import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile, writeFile, mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {setTimeout as sleep} from 'node:timers/promises';
import {chromium} from 'playwright-core';

const {CONTROL, EVIDENCE} = process.env;
await mkdir(EVIDENCE, {recursive: true});
const read = async name => JSON.parse(await readFile(join(CONTROL, name + '.json'), 'utf8'));
const capture = async (locator, name) => locator.screenshot({path: join(EVIDENCE, name + '.png')});
const marker = name => writeFile(join(CONTROL, name), '');
const owner = () => read('owner');
const results = {};
async function until(name, check, timeout = 15000) {
  const end = Date.now() + timeout;
  while (Date.now() < end) {
    try { const value = await check(); if (value) return value; }
    catch (error) { if (error.code !== 'ENOENT') throw error; }
    await sleep(100);
  }
  throw new Error('Waiting for ' + name);
}
const ready = await until('running show', () => read('ready'), 75000);
const origin = 'http://127.0.0.1:' + ready.port;
const browser = await chromium.launch({executablePath: '/usr/bin/chromium', args: ['--no-sandbox','--disable-dev-shm-usage','--disable-gpu']});
try {
  const page = await browser.newPage({viewport: {width: 1440, height: 1100}});
  const errors = [];
  page.on('pageerror', error => errors.push(String(error)));
  const hash = bytes => createHash('sha256').update(bytes).digest('hex');
  assert.equal(hash(await readFile('resources/studio/js/main.js')),
               hash(await (await page.request.get(origin + '/studio/js/main.js')).body()));
  await page.goto(origin + '/connections');
  const card = page.locator('.audio-lfo-card[data-lfo-id="wash"]');
  const selectors = card.locator('.audio-lfo-knob-form select');
  const link = card.getByRole('button', {name: 'Link knob'});
  const tokens = ['[:swell]', '["swell"]'];
  await selectors.nth(3).locator('option').last().waitFor({state: 'attached'});
  assert.deepEqual(await selectors.nth(3).locator('option').evaluateAll(items => items.slice(-2).map(i => [i.value, i.label])),
                   [[tokens[0], 'Swell (:swell)'], [tokens[1], 'Swell ("swell")']]);
  await selectors.nth(2).selectOption('full');
  await selectors.nth(3).selectOption(tokens[0]);
  await capture(card, '01-link-keyword');
  await link.click();
  await until('keyword link', async () => (await owner())['typed-knobs'][0].links.length === 1);
  await selectors.nth(0).selectOption('morph');
  await selectors.nth(3).selectOption(tokens[1]);
  await link.click();
  await until('string link', async () => (await owner())['typed-knobs'][1].links.length === 1);
  const bandKnob = card.getByRole('slider', {name: /\(:swell\) knob/});
  const morphKnob = card.getByRole('slider', {name: /\("swell"\) knob/});
  const smooth = card.getByLabel('Smoothing');
  const morph = card.getByLabel('Morph over');
  await smooth.fill('0.3');
  await bandKnob.fill('0.65');
  await morphKnob.fill('0.5');
  results.studioTurns = await until('both Studio turns in the REPL readback', async () => {
    const state = await owner();
    return state['typed-knobs'][0].value === 0.65 && state['typed-knobs'][1].value === 0.5 && state.band === 'mid' && state;
  });
  await marker('repl-turn');
  await until('REPL turn in Studio', async () => Number(await bandKnob.inputValue()) === 0.23);
  await marker('repl-morph');
  await until('exact REPL morph in Studio', async () => (await morph.locator('option:checked').textContent()) === '4/3 beats');
  await until('a running captured morph', async () => {
    const state = await owner();
    return state.commits > 0 && state.progress > 0 && state.progress < 1;
  }, 18000);
  await marker('pause');
  const paused = await until('paused owner', () => read('pause'));
  const apply = card.getByRole('button', {name: 'Apply', exact: true});
  const request = page.waitForRequest(req => req.url().endsWith('/api/command') && req.postData()?.includes('audio-lfo/configure'));
  await apply.click();
  const body = (await request).postData();
  assert.match(body, /~:smoothing/);
  assert.doesNotMatch(body, /~:(morph|window|band|on-silence)/);
  const smoothed = await until('smoothing in the owner', async () => (await owner()).smoothing === 0.3 && owner());
  assert.equal(smoothed.morph, '{:beats 4/3}');
  assert.equal(smoothed.beat, paused.beat);
  assert.equal(smoothed.band, paused.band);
  assert.deepEqual(smoothed.shape, paused.shape);
  results.partialApply = {command: body, beat: smoothed.beat, morph: smoothed.morph, band: smoothed.band, equalShape: true};
  await capture(card, '02-partial-apply');
  await marker('resume');
  await until('resumed owner', () => read('resume'));

  const guitar = page.getByRole('article', {name: 'Stem guitar'});
  await guitar.getByLabel('guitar knob').selectOption(tokens[0]);
  await guitar.getByRole('button', {name: 'Turn knob with level'}).click();
  await guitar.locator('li[data-kind="knob"]').getByText('Swell (:swell)', {exact: false}).waitFor();
  const played = new Set();
  const bands = new Set();
  await until('guitar signal turning its linked band knob', async () => {
    const state = await owner();
    played.add(state['typed-knobs'][0].value);
    bands.add(state.band);
    return played.size > 5 && bands.size > 1;
  });
  await marker('repl-route');
  const bass = page.getByRole('article', {name: 'Stem bass'});
  await bass.locator('li[data-kind="knob"]').getByText('Swell ("swell")', {exact: false}).waitFor();
  await capture(guitar, '03-studio-stem-route');
  await capture(bass, '04-repl-stem-route');
  const patch = page.getByRole('region', {name: 'Signal patchbay'});
  await patch.getByRole('button', {name: 'Refresh sources'}).click();
  const to = patch.getByLabel('Lighting cue');
  await until('both typed knobs shown in the patchbay', async () => (await to.evaluateAll(list => list.map(i => i.value))).includes('knob:' + tokens[1]));
  const destinations = await to.evaluateAll(list => list.map(i => i.value));
  assert.ok(destinations.includes('knob:' + tokens[0]));
  await patch.getByRole('button', {name: 'Save routing'}).click();
  await patch.getByText('Routes saved. Enable routing when ready.').waitFor();
  await page.reload();
  await until('typed destinations reopened', async () => {
    const values = await to.evaluateAll(list => list.map(i => i.value));
    return tokens.every(token => values.includes('knob:' + token));
  });
  results.stemRoutes = {levels: [...played], bands: [...bands], patchDestinations: destinations, readback: (await owner()).routing};
  await patch.getByRole('button', {name: 'Disable routing'}).click();
  await until('disabled patch in the running owner', async () => (await owner())['routing-enabled'] === false);
  await marker('refuse-route');
  const refusedRoute = await until('REPL refusal receipt', () => read('refuse-route'));
  assert.equal(refusedRoute['routing-enabled'], false);
  await marker('remove-text-knob');
  const removed = await until('removal of only the text knob', () => read('remove-text-knob'));
  assert.equal(removed['typed-knobs'][1].value, undefined);
  assert.equal(typeof removed['typed-knobs'][0].value, 'number');
  await patch.getByLabel('Patch name', {exact: true}).fill('unrelated-patch-name');
  const saveResponse = page.waitForResponse(reply => reply.url().endsWith('/api/patch/save'));
  await patch.getByRole('button', {name: 'Save routing'}).click();
  assert.equal((await saveResponse).status(), 422);
  await patch.getByRole('alert').getByText(/must name an existing knob/).waitFor();
  const after = await owner();
  assert.equal(after['patch-id'], removed['patch-id']);
  assert.equal(after.routing, removed.routing);
  assert.equal(after['routing-enabled'], false);
  assert.equal(after['typed-knobs'][0].value, removed['typed-knobs'][0].value);
  await capture(patch.getByRole('alert'), '05-orphaned-route-refused');
  results.refusedRoutes = {previousGraphRemainedDisabled: true, typedDestinationPreserved: true, status: 422};
  assert.deepEqual(errors, []);
  await writeFile(join(EVIDENCE, 'parity.json'), JSON.stringify(results, null, 2));
  console.log('PASS', JSON.stringify({partialApply: results.partialApply, stemRoutes: results.stemRoutes}));
} finally {
  await browser.close();
}
