import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';
import transit from 'transit-js';

const [origin, instance, directory] = process.argv.slice(2);
assert.ok(origin && instance && directory);
await mkdir(directory, {recursive: true});
const kw = transit.keyword;
const get = (map, key) => map?.get(kw(key));
const read = encoded => transit.reader('json', {
  handlers: {'tolglow/ratio.v1': ([numerator, denominator]) => `${numerator}/${denominator}`},
}).read(encoded);
const entries = value => {
  const result = {};
  value?.forEach((v, k) => { result[k.name()] = v; });
  return result;
};
const errors = [];
const writes = [];
const previewResponses = [];
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
});

async function until(label, predicate) {
  const deadline = Date.now() + 15000;
  for (;;) {
    const value = await predicate();
    if (value) return value;
    if (Date.now() >= deadline) throw new Error('Timed out waiting for ' + label);
    await new Promise(resolve => setTimeout(resolve, 80));
  }
}

async function owner() {
  const response = await fetch(origin + '/api/state', {headers: {Accept: 'application/transit+json'}});
  assert.equal(response.status, 200);
  const state = read(await response.text());
  const activation = get(state, 'instances').find(item => get(item, 'id') === instance);
  const source = get(get(get(activation, 'parameter-sources'), 'level'), 'sources')?.find(
    item => transit.equals(get(item, 'type'), kw('lfo')));
  const binding = get(source, 'binding');
  if (!binding) return null;
  return {
    identity: get(source, 'identity'),
    waveform: get(binding, 'waveform').name(),
    phase: get(binding, 'phase'), phaseReference: get(binding, 'phase-reference').name(),
    from: get(binding, 'from'), to: get(binding, 'to'),
    period: entries(get(binding, 'period')), inputs: entries(get(binding, 'inputs')),
    axes: Object.keys(entries(get(source, 'shape-axes'))).sort(),
  };
}

function observe(page) {
  page.on('pageerror', error => errors.push(error.message));
  page.on('response', async response => {
    if (response.url().endsWith('/api/waveforms/preview')) {
      previewResponses.push({status: response.status(), request: response.request().postData(),
        response: (await response.text().catch(String)).slice(0, 650)});
    }
  });
  page.on('request', request => {
    if (request.method() === 'POST' && request.url().endsWith('/api/modulation/bind')) {
      writes.push(read(request.postData()));
    }
  });
}

function effect(page) {
  return page.locator('article.live-effect-card[data-live-instance=' + JSON.stringify(instance) + ']');
}

async function start(page, touch = false) {
  observe(page);
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  if (touch) {
    await page.getByRole('group', {name: 'Performance sections'}).getByRole('button', {name: /^Live · /}).tap();
  } else {
    await effect(page).getByRole('button', {name: 'Expand Breathe controls', exact: true}).click({timeout: 30000});
  }
}

async function open(page, touch = false) {
  const trigger = effect(page).locator('[data-param="level"] .param-source-trigger');
  const editor = effect(page).getByRole('region', {name: 'Level source'});
  await (touch ? trigger.tap() : trigger.click());
  const picker = editor.locator('details.source-period-picker');
  const summary = picker.locator('summary');
  await (touch ? summary.tap() : summary.click());
  await editor.getByRole('grid', {name: 'Beats × Cycles', exact: true}).waitFor();
  return {editor, picker, trigger};
}

async function axis(editor, axis, touch = false) {
  const button = editor.getByRole('group', {name: 'Picker axis'}).getByRole('button', {name: axis, exact: true});
  await (touch ? button.tap() : button.click());
  const grid = editor.getByRole('grid', {name: 'Beats × ' + axis, exact: true});
  await grid.waitFor();
  assert.equal(await grid.getByRole('button').count(), 64);
  return grid;
}

function cell(grid, position) { return grid.locator(`[data-period-cell="${position}"]`); }

async function preview(editor, previous) {
  const shape = editor.getByRole('group', {name: 'Draft waveform shape'});
  try {
    return await until('new server-sampled draft shape', async () => {
      if (await shape.getAttribute('aria-busy') !== 'false') return false;
      const line = shape.locator('polyline');
      if (await line.count() !== 1) return false;
      const points = await line.getAttribute('points');
      return points && points !== previous && points;
    });
  } catch (error) {
    const observed = await shape.evaluate(element => ({busy: element.getAttribute('aria-busy'),
      text: element.innerText, svg: !!element.querySelector('polyline')}));
    console.error(JSON.stringify({observed, previewResponses, errors}));
    throw error;
  }
}

async function screenshot(picker, name) {
  await picker.screenshot({animations: 'disabled', path: join(directory, name + '.png')});
}

async function apply(page, editor, label = 'Update LFO') {
  const response = page.waitForResponse(reply => reply.request().method() === 'POST' &&
    reply.url().endsWith('/api/modulation/bind'));
  await editor.getByRole('button', {name: label, exact: true}).click();
  assert.equal((await response).status(), 200);
  return writes.at(-1);
}

function report(message, value) { console.log(message, JSON.stringify(value)); }

function curve(points) { return points.trim().split(/ +/).map(point => Number(point.split(',')[1])); }
function highPortion(points) {
  const y = curve(points);
  return y.filter(value => value === 20).length / y.length;
}

try {
  const desktop = await browser.newPage({viewport: {width: 1280, height: 1040}});
  await start(desktop);
  const {editor, picker} = await open(desktop);
  assert.equal(await editor.getByRole('grid', {name: 'Beats × Cycles'}).getByRole('button').count(), 64);
  const width = await axis(editor, 'Width');
  const before = await owner();
  assert.deepEqual(before.axes, ['slope', 'width']);
  assert.deepEqual(before.period, {beats: 4});
  assert.deepEqual(before.inputs, {duty: '1/2', slope: 0});
  const baseline = await preview(editor);
  assert.ok(Math.abs(highPortion(baseline) - 0.5) < 0.02);
  await screenshot(picker, 'width-open');
  await cell(width, '2-4').focus();
  await desktop.keyboard.press('ArrowLeft');
  await desktop.keyboard.press('ArrowUp');
  assert.ok(await cell(width, '1-3').evaluate(element => document.activeElement === element && element.matches(':focus-visible')));
  await desktop.keyboard.press('Enter');
  const stagedWidth = await preview(editor, baseline);
  assert.ok(Math.abs(highPortion(stagedWidth) - 1 / 3) < 0.02);
  assert.equal(await cell(width, '1-3').locator('..').getAttribute('aria-selected'), 'true');
  assert.equal(await editor.getByLabel('Source period', {exact: true}).inputValue(), '2');
  assert.equal(writes.length, 0);
  assert.deepEqual((await owner()).inputs, before.inputs);
  await screenshot(picker, 'width-staged');
  const widthWrite = await apply(desktop, editor);
  assert.ok(transit.equals(get(widthWrite, 'expected-source'), before.identity));
  assert.deepEqual(entries(get(get(widthWrite, 'binding'), 'period')), {beats: 2});
  assert.deepEqual(entries(get(get(widthWrite, 'binding'), 'inputs')), {duty: '1/3'});
  const committedWidth = await until('exact width owner commit', async () => {
    const current = await owner();
    return current.inputs.duty === '1/3' && current;
  });
  assert.deepEqual(committedWidth.period, {beats: 2});
  assert.equal(committedWidth.inputs.slope, 0);
  report('Width staged via keyboard and applied exactly', committedWidth.inputs);

  await editor.getByRole('button', {name: 'Close source editor'}).click();
  const reopened = await open(desktop);
  const reopenedWidth = await axis(reopened.editor, 'Width');
  assert.equal(await cell(reopenedWidth, '1-3').locator('..').getAttribute('aria-selected'), 'true');
  assert.equal(await preview(reopened.editor), stagedWidth);
  const slope = await axis(reopened.editor, 'Slope');
  await cell(slope, '1-5').click();
  const softened = await preview(reopened.editor, stagedWidth);
  assert.ok(curve(softened).some(value => value > 20 && value < 164), 'slope creates intermediate edge values');
  assert.equal(await cell(slope, '1-5').locator('..').getAttribute('aria-selected'), 'true');
  assert.equal(writes.length, 1);
  await screenshot(reopened.picker, 'slope-staged');
  await reopened.editor.getByRole('button', {name: 'Cancel', exact: true}).click();
  await reopened.editor.waitFor({state: 'hidden'});
  assert.deepEqual((await owner()).inputs, {duty: '1/3', slope: 0});
  assert.equal(writes.length, 1);

  const phone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true});
  await start(phone, true);
  const mobile = await open(phone, true);
  const mobileSlope = await axis(mobile.editor, 'Slope', true);
  await cell(mobileSlope, '7-7').tap();
  await until('the far touch cell to stage 128 beats', async () =>
    (await mobile.editor.getByLabel('Source period', {exact: true}).inputValue()) === '128');
  await cell(mobileSlope, '1-5').tap();
  await preview(mobile.editor, stagedWidth);
  assert.equal(await cell(mobileSlope, '1-5').locator('..').getAttribute('aria-selected'), 'true');
  const layout = await mobile.picker.evaluate(picker => {
    const scroll = picker.querySelector('.source-period-scroll');
    return {viewport: innerWidth, page: document.documentElement.scrollWidth,
      picker: picker.getBoundingClientRect().right, scroll: scroll?.scrollWidth, width: scroll?.clientWidth};
  });
  assert.equal(layout.viewport, 390);
  assert.equal(layout.page, 390);
  assert.ok(layout.picker <= 390);
  assert.ok(layout.scroll > layout.width);
  await screenshot(mobile.picker, 'slope-mobile');
  const slopeWrite = await apply(phone, mobile.editor);
  assert.ok(transit.equals(get(slopeWrite, 'expected-source'), committedWidth.identity));
  assert.deepEqual(entries(get(slopeWrite, 'binding')), {inputs: get(get(slopeWrite, 'binding'), 'inputs')});
  assert.deepEqual(entries(get(get(slopeWrite, 'binding'), 'inputs')), {slope: '2/3'});
  const final = await until('exact slope owner commit', async () => {
    const current = await owner();
    return current.inputs.slope === '2/3' && current;
  });
  assert.deepEqual(final.inputs, {duty: '1/3', slope: '2/3'});
  for (const key of ['phase', 'phaseReference', 'from', 'to', 'waveform']) assert.equal(final[key], before[key]);
  report('Phone used local grid scrolling; slope committed, width and endpoints preserved', {layout, inputs: final.inputs});
  await writeFile(join(directory, 'replace-from-repl'), 'sine');
  await until('Sine source from the REPL', async () => (await owner()).waveform === 'sine');
  await mobile.picker.locator('summary').tap();
  await mobile.editor.getByRole('grid', {name: 'Beats × Cycles'}).waitFor();
  assert.equal(await mobile.editor.getByRole('group', {name: 'Picker axis'}).count(), 0);
  assert.equal(await mobile.editor.getByRole('group', {name: 'Draft waveform shape'}).count(), 0);
  assert.equal(writes.length, 2);

  // A staged switch gets its axes from the selected registered definition.
  await mobile.editor.getByLabel('Waveform source').selectOption({label: 'Pulse'});
  const switchedWidth = await axis(mobile.editor, 'Width', true);
  await cell(switchedWidth, '1-3').tap();
  await preview(mobile.editor);
  assert.equal((await owner()).waveform, 'sine');
  await mobile.editor.getByRole('button', {name: 'Cancel', exact: true}).tap();
  await mobile.editor.waitFor({state: 'hidden'});
  assert.equal(writes.length, 2);

  const sine = await open(phone, true);
  await sine.editor.getByRole('button', {name: 'Detach LFO', exact: true}).tap();
  await until('the Sine binding is detached', async () => (await owner()) === null);
  await sine.editor.getByRole('button', {name: 'Attach LFO', exact: true}).waitFor();
  await sine.editor.getByLabel('Waveform source').selectOption({label: 'Pulse'});
  await sine.picker.locator('summary').tap();
  const freshWidth = await axis(sine.editor, 'Width', true);
  assert.equal(await cell(freshWidth, '0-4').locator('..').getAttribute('aria-selected'), 'true');
  await preview(sine.editor);
  assert.match(await sine.picker.getByRole('status').textContent(), /Pulse width 50%/);
  await cell(freshWidth, '3-2').tap();
  await until('the authored quarter width', async () => (await sine.picker.getByRole('status').textContent()).includes('25%'));
  const freshSlope = await axis(sine.editor, 'Slope', true);
  assert.equal(await cell(freshSlope, '3-0').locator('..').getAttribute('aria-selected'), 'true');
  await cell(freshSlope, '3-1').tap();
  assert.equal(await owner(), null);
  const attach = await apply(phone, sine.editor, 'Attach LFO');
  assert.equal(attach.has(kw('expected-source')), false);
  const attached = await until('a fresh exact Pulse attachment', async () => {
    const current = await owner();
    return current?.inputs?.duty === '1/4' && current?.inputs?.slope === '1/8' && current;
  });
  assert.deepEqual(attached.period, {beats: 8});
  assert.equal(writes.length, 3);
  report('Fresh Pulse defaults and staged waveform switches expose only the selected schema axes', attached.inputs);
  assert.deepEqual(errors, []);
  await writeFile(join(directory, 'verified.json'), JSON.stringify({
    width: committedWidth.inputs, final: final.inputs, attached: attached.inputs, layout,
    preview: {baselineHighPortion: highPortion(baseline), draftHighPortion: highPortion(stagedWidth),
      intermediateSlopeSamples: curve(softened).filter(value => value > 20 && value < 164).length},
  }, null, 2) + '\n');
} finally {
  await browser.close();
}
