// Run after npm run studio:build with lein run -m tolglow.qa.waveform-period-studio.
import assert from 'node:assert/strict';
import {mkdir, rename, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';
import transit from 'transit-js';

const [origin, instance, directory] = process.argv.slice(2);
assert.ok(origin && instance && directory, 'Pass the show URL, instance ID and output directory');
await mkdir(directory, {recursive: true});
const limits = {width: 1280, height: 960};
const report = {checks: {}};
const mime = 'application/transit+json';
const kw = transit.keyword;
const get = (map, key) => map?.get(kw(key));
const read = data => transit.reader('json', {
  handlers: {'tolglow/ratio.v1': ([numerator, denominator]) => ({numerator, denominator})},
}).read(data);
const errors = [];
const edits = [];
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
});

function pass(name, detail = true) {
  report.checks[name] = detail;
  console.log('ok', name);
}

async function until(label, predicate) {
  const deadline = Date.now() + 15000;
  for (;;) {
    if (await predicate()) return;
    if (Date.now() >= deadline) throw new Error('Timed out waiting for ' + label);
    await new Promise(resolve => setTimeout(resolve, 80));
  }
}

function periodMap(value) {
  const result = {};
  value.forEach((count, unit) => { result[unit.name()] = count; });
  return result;
}

async function ownerLfo() {
  const response = await fetch(origin + '/api/state', {headers: {Accept: mime}});
  assert.equal(response.status, 200);
  assert.ok(response.headers.get('content-type').startsWith(mime));
  const state = read(await response.text());
  const activation = state.get(kw('instances')).find(item => item.get(kw('id')) === instance);
  const level = get(get(activation, 'parameter-sources'), 'level');
  const source = get(level, 'sources')?.find(item => transit.equals(get(item, 'type'), kw('lfo')));
  const binding = get(source, 'binding');
  return binding ? {
    identity: get(source, 'identity').map(String), period: periodMap(get(binding, 'period')),
    waveform: get(binding, 'waveform').name(), phaseReference: get(binding, 'phase-reference').name(),
    phase: get(binding, 'phase'), from: get(binding, 'from'), to: get(binding, 'to'),
  } : null;
}

async function period() { return (await ownerLfo()).period; }

async function repl(operation) {
  const staged = join(directory, 'next-repl-operation');
  await writeFile(staged, operation);
  await rename(staged, join(directory, 'change-period-from-repl'));
}

function observe(page) {
  page.on('pageerror', error => errors.push(error.message));
  page.on('request', request => {
    if (request.method() === 'POST' && request.url().endsWith('/api/modulation/bind')) edits.push(request.postData());
  });
}

function liveCard(page) {
  return page.locator('article.live-effect-card[data-live-instance=' + JSON.stringify(instance) + ']');
}

async function openSource(page) {
  const card = liveCard(page);
  const trigger = card.locator('[data-param="level"] .param-source-trigger');
  await trigger.click({timeout: 30000});
  const editor = card.getByRole('region', {name: /^level source$/i});
  const summary = editor.getByText('Beats × Cycles', {exact: true});
  await summary.waitFor();
  assert.equal(await editor.locator('[data-period-cell]').count(), 0, 'closed disclosure has no grid cells in the DOM');
  await summary.click();
  const grid = editor.getByRole('grid', {name: 'Beats × Cycles', exact: true});
  await grid.waitFor();
  return {editor, grid, summary, trigger};
}

function cell(grid, label) {
  return grid.getByRole('button', {name: label});
}

async function submit(page, editor, label) {
  const reply = page.waitForResponse(response => response.request().method() === 'POST' &&
    response.url().endsWith('/api/modulation/bind'));
  await editor.getByRole('button', {name: label, exact: true}).click();
  return reply;
}

async function edit(page, editor) {
  const response = await submit(page, editor, 'Update LFO');
  assert.equal(response.status(), 200);
  return read(response.request().postData());
}

async function still(page, editor, name) {
  await editor.scrollIntoViewIfNeeded();
  await page.screenshot({animations: 'disabled', path: join(directory, name + '.png')});
}

async function conflictChecks() {
  const page = await browser.newPage({viewport: limits});
  observe(page);
  let held;
  await page.routeWebSocket(/\/api\/state\/stream(?:\?|$)/, socket => {
    const server = socket.connectToServer();
    socket.onMessage(message => {
      if (held && String(get(read(message), 'op')) === ':resync') held.resyncs += 1;
      server.send(message);
    });
    server.onMessage(message => {
      if (held) {
        if (held.resyncs && String(get(read(message), 'kind')) === ':full') {
          held.deliver = () => socket.send(message);
        } else {
          held.frames += 1;
        }
      } else {
        socket.send(message);
      }
    });
  });
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  await liveCard(page).getByRole('button', {name: 'Expand Breathe controls', exact: true}).click();
  const {editor, grid, summary} = await openSource(page);
  const periodInput = editor.getByLabel('Source period', {exact: true});
  const unitInput = editor.getByLabel('Source period unit', {exact: true});
  const waveform = editor.getByLabel('Waveform source', {exact: true});
  const update = editor.getByRole('button', {name: 'Update LFO', exact: true});
  const attach = editor.getByRole('button', {name: 'Attach LFO', exact: true});
  const alert = editor.getByRole('alert');
  const exact = {beats: {numerator: '1', denominator: '3'}};

  for (const {operation, reason, copy} of [
    {operation: 'replace', reason: ':stale-source', copy: /LFO changed before your edit/},
    {operation: 'detach', reason: ':no-source', copy: /LFO was detached before your edit/},
  ]) {
    const opened = await ownerLfo();
    if (!await grid.isVisible()) await summary.click();
    await cell(grid, /^1 beat ÷ 3 cycles /).click();
    await until('the exact period to reach the draft', async () => (await periodInput.inputValue()) === '1/3');
    assert.deepEqual(await ownerLfo(), opened);
    if (operation === 'replace') await still(page, editor, 'conflict-01');

    // Delay only this browser's owner projection. The live socket, REPL and bind request still behave normally.
    held = {frames: 0, resyncs: 0};
    await repl(operation);
    let changed;
    await until('the REPL ' + operation + ' to commit before Apply', async () => {
      changed = await ownerLfo();
      return operation === 'replace' ? changed?.waveform === 'triangle' : changed === null;
    });
    await until('a pending owner frame in the relay', () => held.frames > 0);
    assert.equal(await periodInput.inputValue(), '1/3');
    const failed = await submit(page, editor, 'Update LFO');
    assert.ok(failed.status() >= 400 && failed.status() < 500, 'conflict HTTP status: ' + failed.status());
    const payload = read(failed.request().postData());
    const reply = read(await failed.text());
    assert.deepEqual(get(payload, 'expected-source').map(String), opened.identity);
    const binding = get(payload, 'binding');
    assert.equal(binding.size, 1, 'period-only Apply sends only the period');
    assert.deepEqual(periodMap(get(binding, 'period')), exact);
    assert.equal(String(get(get(reply, 'details'), 'reason')), reason);
    await alert.waitFor();
    assert.match(await alert.innerText(), copy);
    assert.equal(await update.isDisabled(), true);
    assert.deepEqual(await ownerLfo(), changed, 'the refused Apply leaves the newer source unchanged');
    await until('the client to request and receive a fresh snapshot on the same socket', () => held.deliver);
    if (operation === 'replace') await still(page, editor, 'conflict-02');
    const {deliver, frames, resyncs} = held;
    held = undefined;
    deliver();
    assert.equal(resyncs, 1);

    if (operation === 'replace') {
      await until('the refused editor to show the authoritative two-bar triangle', async () =>
        (await waveform.inputValue()) === ':triangle' && (await periodInput.inputValue()) === '2' &&
        (await unitInput.inputValue()) === 'bars' && (await update.isEnabled()));
      await still(page, editor, 'conflict-03');
    } else {
      await attach.waitFor();
      assert.equal(await update.isVisible(), false);
      await still(page, editor, 'conflict-04');
    }
    assert.match(await alert.innerText(), /Your edit was discarded/);
    assert.deepEqual(await ownerLfo(), changed);
    pass('delayed ' + operation + ' rejects the stale exact period and refreshes the editor', {
      status: failed.status(), reason, expectedSource: opened.identity, owner: changed, frames, resyncs,
    });

    if (operation === 'replace') {
      await waveform.selectOption(':sine');
      await periodInput.fill('5');
      const full = await edit(page, editor);
      assert.deepEqual(get(full, 'expected-source').map(String), changed.identity);
      assert.equal(String(get(get(full, 'binding'), 'waveform')), ':sine');
      assert.deepEqual(periodMap(get(get(full, 'binding'), 'period')), {bars: 5});
      await until('the valid full update at the owner', async () => {
        const current = await ownerLfo();
        return current.waveform === 'sine' && current.period.bars === 5;
      });
      await until('the full update to settle in the editor', () => update.isEnabled());
      await alert.waitFor({state: 'hidden'});
      await summary.waitFor();
      pass('the current source still accepts a guarded multi-field update');
    }
  }

  await periodInput.fill('16');
  const attached = await submit(page, editor, 'Attach LFO');
  assert.equal(attached.status(), 200);
  const payload = read(attached.request().postData());
  assert.equal(payload.has(kw('expected-source')), false);
  await until('an ordinary Attach after the detach conflict', async () => (await ownerLfo())?.period.beats === 16);
  pass('an ordinary Attach has no previous source token');
  await page.close();
}

try {
  const desktop = await browser.newPage({viewport: limits});
  observe(desktop);
  await desktop.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  await liveCard(desktop).getByRole('button', {name: 'Expand Breathe controls', exact: true}).click({timeout: 30000});
  const {editor, grid, summary} = await openSource(desktop);
  assert.equal(await grid.getByRole('button').count(), 64);
  await summary.click();
  await until('the disclosure to unmount the grid', async () => (await editor.locator('[data-period-cell]').count()) === 0);
  await summary.click();
  await grid.waitFor();
  assert.equal(await grid.getByRole('button').count(), 64);
  pass('the 64 cells mount on disclosure and unmount on collapse');
  assert.deepEqual(await period(), {bars: 1});
  await still(desktop, editor, 'frame-01');

  await editor.getByText('Beats × Cycles', {exact: true}).focus();
  await desktop.keyboard.press('Tab');
  await desktop.keyboard.press('ArrowDown');
  await desktop.keyboard.press('ArrowDown');
  const third = cell(grid, /^1 beats? ÷ 3 cycles /);
  assert.ok(await third.evaluate(element => element === document.activeElement && element.matches(':focus-visible')));
  await desktop.keyboard.press('Enter');
  const periodInput = editor.getByLabel('Source period', {exact: true});
  await until('the exact third of a beat in the draft', async () => (await periodInput.inputValue()) === '1/3');
  assert.equal(await editor.getByLabel('Source period unit').inputValue(), 'beats');
  assert.equal(edits.length, 0);
  assert.deepEqual(await period(), {bars: 1});
  await still(desktop, editor, 'frame-02');
  await editor.screenshot({animations: 'disabled', path: join(directory, 'studio-period-picker.png')});

  const exact = {beats: {numerator: '1', denominator: '3'}};
  await edit(desktop, editor);
  await until('the owner to commit one third of a beat', async () => {
    const current = await period();
    return current.beats?.numerator === '1' && current.beats?.denominator === '3';
  });
  pass('keyboard selection and exact Transit owner readback', exact);

  await editor.getByRole('button', {name: 'Close source editor'}).click();
  const reopened = await openSource(desktop);
  await until('the reopened editor to show the exact owner period', async () =>
    (await reopened.editor.getByLabel('Source period', {exact: true}).inputValue()) === '1/3');
  const sixteen = cell(reopened.grid, /^8 beats ÷ (?:1\/2|½) cycles /);
  await sixteen.click();
  await until('16 in the draft', async () => (await periodInput.inputValue()) === '16');
  await still(desktop, editor, 'frame-03');
  await editor.getByRole('button', {name: 'Cancel', exact: true}).click();
  await editor.waitFor({state: 'hidden'});
  await until('Cancel to return focus to the source trigger', () =>
    reopened.trigger.evaluate(element => element === document.activeElement));
  assert.equal(edits.length, 1);
  assert.deepEqual(await period(), exact);
  pass('Cancel discards the draft with no owner edit');

  await openSource(desktop);
  await repl('period');
  await until('two bars from the REPL at the owner', async () => (await period()).bars === 2);
  await until('the open editor to follow the REPL edit', async () =>
    (await periodInput.inputValue()) === '2' && (await editor.getByLabel('Source period unit').inputValue()) === 'bars');
  assert.equal(edits.length, 1);
  pass('an open editor follows the shared REPL command', {bars: 2});

  const phone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true});
  observe(phone);
  await phone.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  await phone.getByRole('group', {name: 'Performance sections'}).getByRole('button', {name: /^Live · /}).tap();
  const mobile = await openSource(phone);
  const mobilePeriod = mobile.editor.getByLabel('Source period', {exact: true});
  await until('the REPL period on the fresh phone page', async () => (await mobilePeriod.inputValue()) === '2');
  const fit = await mobile.editor.evaluate(element => {
    const grid = element.querySelector('[role="grid"]');
    const targets = [...grid.querySelectorAll('button')].map(button => button.getBoundingClientRect());
    return {
      page: document.documentElement.scrollWidth - document.documentElement.clientWidth,
      editor: element.scrollWidth - element.clientWidth,
      grid: grid.parentElement.scrollWidth - grid.parentElement.clientWidth,
      targetWidth: Math.min(...targets.map(rectangle => rectangle.width)),
      targetHeight: Math.min(...targets.map(rectangle => rectangle.height)),
    };
  });
  assert.ok(fit.page <= 1 && fit.editor <= 1, JSON.stringify(fit));
  assert.ok(fit.grid > 0 && fit.targetWidth >= 44 && fit.targetHeight >= 44, JSON.stringify(fit));
  await cell(mobile.grid, /^128 beats ÷ 8 cycles /).tap();
  await until('the far corner pad to change the draft', async () => (await mobilePeriod.inputValue()) === '16');
  const captionFit = await mobile.grid.evaluate(table => {
    const viewport = table.parentElement.getBoundingClientRect();
    const text = document.createRange();
    text.selectNodeContents(table.caption);
    const bounds = text.getBoundingClientRect();
    return {
      scroll: table.parentElement.scrollLeft,
      left: Math.round(bounds.left - viewport.left),
      right: Math.round(viewport.right - bounds.right),
    };
  });
  assert.ok(captionFit.scroll > 0 && captionFit.left >= 0 && captionFit.right >= 0, JSON.stringify(captionFit));
  pass('the caption stays fully visible while the grid scrolls', captionFit);
  assert.deepEqual(await period(), {bars: 2});
  await cell(mobile.grid, /^8 beats ÷ (?:1\/2|½) cycles /).tap();
  await mobile.editor.screenshot({animations: 'disabled', path: join(directory, 'studio-period-picker-mobile-editor.png')});
  await mobile.grid.evaluate(element => element.parentElement.scrollIntoView({block: 'center', inline: 'nearest'}));
  await phone.screenshot({animations: 'disabled', path: join(directory, 'studio-period-picker-mobile.png')});
  await edit(phone, mobile.editor);
  await until('16 beats at the owner', async () => (await period()).beats === 16);
  assert.equal(edits.length, 2);
  pass('390 px touch matrix reaches the far corner and commits 8 beats over a half cycle', {fit, period: {beats: 16}});
  await until('the second browser to show the committed period', async () => (await periodInput.inputValue()) === '16');
  if (!await grid.isVisible()) await editor.getByText('Beats × Cycles', {exact: true}).click();
  await still(desktop, editor, 'frame-04');
  await phone.close();
  await desktop.close();
  await conflictChecks();
  assert.deepEqual(errors, []);
  report.result = 'pass';
} catch (error) {
  report.result = 'fail';
  report.error = error.stack || String(error);
  console.error(report.error);
  const pages = browser.contexts().flatMap(context => context.pages());
  if (pages.length) {
    await pages.at(-1).screenshot({path: join(directory, 'failure.png')}).catch(() => {});
    report.card = await liveCard(pages.at(-1)).ariaSnapshot({timeout: 3000}).catch(() => undefined);
  }
  process.exitCode = 1;
} finally {
  await writeFile(join(directory, 'report.json'), JSON.stringify(report, null, 2) + '\n');
  await browser.close();
}
