const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright-core');

const [control, output, kind, revision] = process.argv.slice(2);
const baseline = kind === 'baseline';
const autoReveal = process.env.TOL967_REQUIRE_AUTO_REVEAL === '1' || revision === '3873f83b8c2791d4170fc69274e7767b66eca5bd';
const report = {revision, kind, browser: null, requestErrors: [], pageErrors: [], consoleErrors: [], checks: {}};
const envelope = {attack: {beats: 8}, release: {bars: 7/8}, accelerate: {beats: 3/4}};
const updated = {...envelope, attack: {beats: 9/2}};
const pause = ms => new Promise(resolve => setTimeout(resolve, ms));
const linkId = 'ember-level';
const steppedId = 'indigo-level';
const linkEdn = (attack, release = '{:bars 7/8}', accelerate = '{:beats 3/4}') => `{:id "${linkId}"
  :destination {:kind :param :cue-id :ember :param :level}
  :range [1/8 7/8] :input [1/16 15/16] :direction :up :curve :linear
  :envelope {:attack ${attack} :release ${release} :accelerate ${accelerate}}}`;

async function ready(read, label, timeout = 35000) {
  const deadline = Date.now() + timeout;
  while (Date.now() < deadline) {
    const result = await read();
    if (result) return result;
    await pause(40);
  }
  throw new Error('Timed out waiting for ' + label);
}

async function file(name) {
  try { return await fs.readFile(path.join(control, name), 'utf8'); }
  catch (error) { if (error.code !== 'ENOENT') throw error; }
}

async function repl(input = '{}') {
  await fs.unlink(path.join(control, 'reply.json')).catch(error => { if (error.code !== 'ENOENT') throw error; });
  await fs.writeFile(path.join(control, 'request.new'), input);
  await fs.rename(path.join(control, 'request.new'), path.join(control, 'request.edn'));
  const result = JSON.parse(await ready(async () => {
    if (await file('request.edn')) return false;
    return file('reply.json');
  }, 'owner response'));
  assert.ok(!result.error, JSON.stringify(result));
  return result;
}

const command = text => repl(`{:command ${text}}`);
const replace = (knobId, body) => command(`{:op :knob/link :knob-id ${JSON.stringify(knobId)} :link ${body}}`);
const samples = (ticks, ms = 25) => repl(`{:advance-ms ${ms} :ticks ${ticks}}`).then(result => result.samples);

async function shot(locator, name) {
  await locator.screenshot({path: path.join(output, kind + '-' + name + '.png'), animations: 'disabled', caret: 'hide', timeout: 90000});
}

function commandPost(request, operation = '') {
  return request.method() === 'POST' && request.url().endsWith('/api/command') && request.postData()?.includes(operation);
}

async function commit(page, act, operation = 'knob/link') {
  const responsePromise = page.waitForResponse(response => commandPost(response.request(), operation));
  await act();
  const response = await responsePromise;
  const raw = response.request().postData();
  const {decoded: command, 'decoded-edn': decodedEdn} = await repl(`{:wire ${JSON.stringify(raw)}}`);
  if (!response.ok()) {
    report.rejectedCommand = {command, decodedEdn, raw, status: response.status(), responseText: await response.text()};
    assert.fail(`${report.rejectedCommand.responseText}\nPosted ${decodedEdn}`);
  }
  assert.equal(command.op, operation);
  return {command, decodedEdn, raw, status: response.status()};
}

const rawKnob = state => state['raw-knobs'][0];
const rawLink = (state, id = linkId) => rawKnob(state).links.find(link => link.id === id);
const projectedLink = (state, id = linkId) => state['owner-view'].knobs[0].links.find(link => link.id === id);
const waitText = (locator, text) => ready(async () => (await locator.textContent())?.includes(text), text);
const waitValue = (locator, value) => ready(async () => (await locator.inputValue()) === value, `input ${value}`);

function assertExactOwnerLink(state, expected) {
  const stored = rawLink(state);
  assert.deepEqual(stored.envelope, expected);
  assert.deepEqual(projectedLink(state).envelope, expected);
  assert.deepEqual(stored.range, [1/8, 7/8]);
  assert.deepEqual(stored.input, [1/16, 15/16]);
  const edn = state['raw-knobs-edn'];
  assert.match(edn, /:range \[1\/8 7\/8\]/);
  assert.match(edn, /:input \[1\/16 15\/16\]/);
  assert.match(edn, /:release \{:bars 7\/8\}/);
  assert.match(edn, /:accelerate \{:beats 3\/4\}/);
  assert.equal(rawKnob(state).links[0].id, linkId);
}

function readMotion(state) {
  const projected = projectedLink(state);
  return {timeMs: state['time-ms'], beat: state.beat, frame: state.frame,
    ...state.levels[rawKnob(state).id][linkId],
    moving: projected.moving, current: projected.current?.value, resolved: projected.resolved?.value,
    diverged: Boolean(projected['diverged?']), dimmer: state.packet.dimmer, artdmx: state.packet.artdmx,
    motion: rawKnob(state).motion?.[linkId]};
}

function verifyPacket(sample) {
  const packet = Buffer.from(sample.artdmx, 'base64');
  assert.equal(packet.subarray(0, 8).toString('ascii'), 'Art-Net\x00');
  assert.equal(packet.readUInt16LE(8), 0x5000);
  assert.equal(packet.readUInt16LE(14), 0);
  assert.equal(packet[18], sample.dimmer);
  assert.ok(Math.abs(sample.dimmer - 255 * sample.current) <= 1,
    `DMX byte ${sample.dimmer} must represent committed Ember Level ${sample.current} at ${sample.timeMs} ms`);
  assert.equal(sample.diverged, false);
}

async function narrowViewport(browser, url) {
  const narrow = await browser.newPage({viewport: {width: 390, height: 844},
    deviceScaleFactor: 1, hasTouch: true, isMobile: true});
  narrow.setDefaultTimeout(35000);
  try {
    await narrow.goto(url, {waitUntil: 'domcontentloaded'});
    const tabs = narrow.getByRole('group', {name: 'Performance sections'});
    await tabs.getByRole('button', {name: /^Live ·/}).tap();
    await narrow.locator('#view-perform[data-section=live]').waitFor();
    await samples(1, 0);
    const panel = narrow.getByRole('region', {name: 'Linked knobs'});
    const row = panel.locator(`li.knob-link[data-link-id="${linkId}"]`);
    await row.waitFor();
    await row.getByRole('button', {name: 'Envelope', exact: true}).tap();
    const attack = row.getByLabel('Attack', {exact: true});
    await waitValue(attack, '9/2');
    await attack.tap();
    const measure = () => row.evaluate(el => {
      const area = ({left, right, top, bottom, width, height}) => ({left, right, top, bottom, width, height});
      const viewport = window.visualViewport;
      const input = el.querySelector('input[aria-label="Attack"]');
      const controls = [...el.querySelectorAll('input, select, button')].map(control => ({
        name: control.getAttribute('aria-label') || control.textContent.trim(),
        ...area(control.getBoundingClientRect()),
      }));
      const field = el.querySelector('.knob-envelope-form');
      const compact = el.closest('.knobs-panel');
      const rows = [...new Set([...field.querySelectorAll('label')].map(label => Math.round(label.getBoundingClientRect().top)))];
      const inputArea = input.getBoundingClientRect();
      const navTop = document.querySelector('.sidebar').getBoundingClientRect().top;
      const hit = document.elementFromPoint(inputArea.left + inputArea.width / 2, inputArea.top + inputArea.height / 2);
      return {viewport: {width: viewport.width, height: viewport.height, top: viewport.offsetTop},
        coarsePointer: window.matchMedia('(pointer: coarse)').matches,
        touchPoints: navigator.maxTouchPoints,
        panel: {width: compact.clientWidth, scrollWidth: compact.scrollWidth},
        row: area(el.getBoundingClientRect()),
        editor: {width: field.clientWidth, scrollWidth: field.scrollWidth, fieldRows: rows.length},
        activeField: document.activeElement?.getAttribute('aria-label'),
        activeFieldControls: area(inputArea), activeFieldHit: hit === input, navTop, controls};
    });
    const full = await measure();
    await shot(panel, 'narrow');
    // Chromium touch emulation cannot summon a native keyboard. Use the same
    // width and remove 304 px of height while leaving the timing input focused.
    await narrow.setViewportSize({width: 390, height: 540});
    const reducedBeforeScroll = await measure();
    if (!autoReveal) await attack.evaluate(input => input.scrollIntoView({block: 'center', inline: 'nearest', behavior: 'instant'}));
    const reduced = await ready(async () => {
      const after = await measure();
      return after.activeFieldHit && after.activeFieldControls.bottom <= after.navTop && after;
    }, 'focused field to be visible above mobile navigation');
    const result = {full, reducedBeforeScroll, reduced, scrolledByHarness: !autoReveal, keyboard: 'viewport height emulation'};
    report.checks.narrow = result;
    await narrow.screenshot({path: path.join(output, kind + '-narrow-reduced.png'), animations: 'disabled', caret: 'hide', timeout: 90000});
    for (const state of [full, reduced]) {
      assert.equal(state.viewport.width, 390);
      assert.ok(state.coarsePointer && state.touchPoints > 0);
      assert.equal(state.activeField, 'Attack');
      assert.equal(state.activeFieldHit, true, 'the focused field is above the fixed navigation');
      assert.ok(state.panel.scrollWidth <= state.panel.width + 1);
      assert.ok(state.editor.scrollWidth <= state.editor.width + 1);
      assert.ok(state.editor.fieldRows > 1, 'timing fields wrap on a narrow phone layout');
      assert.ok(state.activeFieldControls.top >= state.viewport.top);
      assert.ok(state.activeFieldControls.bottom <= state.viewport.top + state.viewport.height);
      assert.ok(state.activeFieldControls.bottom <= state.navTop, 'focus stays above fixed navigation');
      for (const control of state.controls) {
        assert.ok(control.left >= state.row.left - 1 && control.right <= state.row.right + 1,
          `${control.name} fits within the knob link`);
        assert.ok(control.height >= 44 && control.width >= 44, `${control.name} has a 44 px touch target`);
      }
    }
    assert.equal(full.viewport.height, 844);
    assert.equal(reduced.viewport.height, 540);
    return result;
  } finally {
    await narrow.close();
  }
}

async function exercise(page, posts) {
  const panel = page.getByRole('region', {name: 'Linked knobs'});
  await panel.waitFor();
  await panel.getByLabel('New knob name', {exact: true}).fill('Ember dimmer');
  const create = await commit(page, () => panel.getByRole('button', {name: 'Create knob'}).click(), 'knob/create');
  const knobId = create.command['knob-id'];
  const card = panel.locator('.knob-card');
  const row = card.locator(`li.knob-link[data-link-id="${linkId}"]`);
  const toggle = row.getByRole('button', {name: 'Envelope', exact: true});
  const field = (name, container = row) => container.getByLabel(new RegExp(`^${name}(?:\\s|$)`, 'i'));
  const save = (container = row) => container.getByRole('button', {name: 'Save envelope', exact: true});
  const expanded = (button = toggle) => button.getAttribute('aria-expanded').then(value => value === 'true');
  const controls = {
    open: async (button = toggle) => { if (!(await expanded(button))) await button.click(); await ready(() => expanded(button), 'open envelope editor'); },
    close: async (button = toggle) => { if (await expanded(button)) await button.click(); await ready(async () => !(await expanded(button)), 'closed envelope editor'); },
  };
  const setStages = async (stages, container = row) => {
    for (const [label, value] of Object.entries(stages)) await field(label, container).fill(value);
  };
  const assertNoPost = async before => { await pause(250); assert.equal(posts.length, before, 'form did not submit'); };
  const expectRefusal = async (errorText, container = row) => {
    const before = posts.length;
    await save(container).click();
    const alert = container.getByRole('alert');
    await alert.waitFor();
    const message = await alert.textContent();
    assert.match(message, errorText);
    await assertNoPost(before);
    const state = await repl();
    return {message, commandsPosted: posts.length - before, state};
  };

  if (process.env.TOL967_NARROW_ONLY === '1') {
    await replace(knobId, linkEdn('{:beats 9/2}', '{:phrases 5/8}', '{:beats 1/2}'));
    report.checks.narrow = await narrowViewport(page.context().browser(), page.url());
    return;
  }

  const seeded = await replace(knobId, linkEdn('{:beats 8}'));
  assertExactOwnerLink(seeded.state, envelope);
  await row.waitFor();
  await waitText(row, 'full speed');
  if (baseline) {
    assert.equal(await toggle.count(), 0);
    assert.equal(await field('Attack').count(), 0);
    assert.equal(await field('Release').count(), 0);
    assert.equal(await field('Accelerate').count(), 0);
  } else {
    await controls.open();
    await waitValue(field('Attack'), '8');
    await waitValue(field('Release'), '7/8');
    await waitValue(field('Accelerate'), '3/4');
  }
  // Let Ember's own launch fade finish before measuring the linked-knob motion.
  await samples(1, 500);
  const slider = card.getByLabel('Ember dimmer knob', {exact: true});
  await commit(page, () => slider.press('End'), 'knob/set');
  await waitValue(slider, '1');
  const rising = (await samples(40)).map(readMotion);
  const before = readMotion(await repl());
  assert.ok(Math.abs(before.beat - 3) < 1e-12);
  assert.equal(before.motion.beats, 8);
  assert.equal(before.velocity, 1/8);
  assert.ok(before.level > 0 && before.level < 0.4);
  await waitText(row.getByLabel('ember · level resolved value'), before.resolved.toFixed(3));
  await shot(panel, 'moving-before');

  let posted;
  if (baseline) {
    const source = await replace(knobId, linkEdn('{:beats 9/2}'));
    assert.equal(source.reply.status, 'accepted');
    posted = {source: 'REPL', reply: source.reply};
  } else {
    await setStages({Attack: '9/2'});
    await shot(panel, 'moving-draft');
    posted = await commit(page, () => save().click());
    assert.equal(posted.command['knob-id'], knobId);
    assert.equal(posted.command.link.id, linkId);
    assert.deepEqual(posted.command.link.destination, {kind: 'param', 'cue-id': 'ember', param: 'level'});
    assert.deepEqual(posted.command['envelope-changes'], {attack: {beats: 9/2}});
    assert.deepEqual(posted.command['expected-envelope'], envelope);
    assert.match(posted.decodedEdn, /:attack \{:beats 9\/2\}/);
    assert.match(posted.decodedEdn, /:release \{:bars 7\/8\}/);
    assert.match(posted.decodedEdn, /:accelerate \{:beats 3\/4\}/);
  }
  const edited = await repl();
  assertExactOwnerLink(edited, updated);
  assert.match(edited['raw-knobs-edn'], /:attack \{:beats 9\/2\}/);
  const handoff = readMotion(edited);
  assert.equal(handoff.timeMs, before.timeMs);
  assert.equal(handoff.beat, before.beat);
  assert.equal(handoff.motion.from, before.level);
  assert.equal(handoff.motion.start, before.beat);
  assert.equal(handoff.motion.velocity, before.velocity);
  assert.equal(handoff.motion.beats, 9/2);
  assert.equal(handoff.motion.source.adapter, baseline ? 'repl' : 'web');
  assert.equal(handoff.level, before.level);
  assert.equal(handoff.current, before.current);
  assert.equal(handoff.dimmer, before.dimmer);
  assert.equal(handoff.velocity, before.velocity);
  assert.ok(handoff.motion.accel > before.motion.accel);
  await waitText(row, baseline ? '4.5 beats' : '9/2 beats');
  await shot(panel, 'moving-saved');

  const response = [];
  for (const i of [1, 2, 3, 4, 5]) {
    response.push(...(await samples(20)).map(readMotion));
    if (!baseline && i < 4) {
      await waitText(row.getByLabel('ember · level resolved value'), response.at(-1).resolved.toFixed(3));
      await shot(panel, `motion-${i}`);
    }
  }
  assert.ok(response[0].velocity > handoff.velocity);
  assert.ok(response[0].level > handoff.level);
  assert.ok(response[0].dimmer > handoff.dimmer);
  const settled = response.at(-1);
  assert.equal(settled.velocity, 0);
  assert.equal(settled.current, 7/8);
  assert.equal(settled.level, 1);
  assert.equal(settled.moving, undefined);
  for (const frame of [...rising, before, handoff, ...response]) verifyPacket(frame);
  for (let i = 1; i < response.length; i++) {
    assert.ok(response[i].dimmer >= response[i-1].dimmer, 'dimmer climbs smoothly in the captured packets');
  }
  report.checks.midMove = {seed: seeded.state['raw-knobs-edn'], posted, ownerEdn: edited['raw-knobs-edn'],
    studioSummary: await row.textContent(), before, handoff, settled, rising, response};
  if (baseline) return;

  await controls.close();
  await controls.open();
  await waitValue(field('Attack'), '9/2');
  await waitValue(field('Release'), '7/8');
  await waitValue(field('Accelerate'), '3/4');

  const fresh = {...updated, release: {phrases: 5/8}, accelerate: {beats: 1/2}};
  const replEdit = await replace(knobId, linkEdn('{:beats 9/2}', '{:phrases 5/8}', '{:beats 1/2}'));
  await waitValue(field('Release'), '5/8');
  await waitValue(field('Accelerate'), '1/2');
  await waitText(row, 'phrases');
  assert.deepEqual(rawLink(replEdit.state).envelope, fresh);
  assert.match(replEdit.state['raw-knobs-edn'], /:release \{:phrases 5\/8\}/);
  await shot(panel, 'repl-updated');
  report.checks.narrow = await narrowViewport(page.context().browser(), page.url());

  await setStages({Attack: 'bogus'});
  const invalid = await expectRefusal(/attack|beats|duration|timings/i);
  assert.deepEqual(rawLink(invalid.state).envelope, fresh);
  await shot(panel, 'invalid');
  await setStages({Attack: '65'});
  const outOfBounds = await expectRefusal(/attack|beats|duration|timings/i);
  assert.deepEqual(rawLink(outOfBounds.state).envelope, fresh);
  await setStages({Attack: '0', Release: ''});
  const dependency = await expectRefusal(/acceleration needs|attack or release/i);
  assert.deepEqual(rawLink(dependency.state).envelope, fresh);
  report.checks.refusals = {invalid: invalid.message, outOfBounds: outOfBounds.message, dependency: dependency.message,
    commandCount: invalid.commandsPosted + outOfBounds.commandsPosted + dependency.commandsPosted};

  const beforeDiscard = posts.length;
  await controls.close();
  await controls.open();
  await waitValue(field('Attack'), '9/2');
  await waitValue(field('Release'), '5/8');
  assert.equal(await row.getByRole('alert').count(), 0);
  await assertNoPost(beforeDiscard);

  await setStages({Attack: '7'});
  const concurrent = await replace(knobId, linkEdn('{:beats 9/2}', '{:phrases 3/8}', '{:beats 1/2}'));
  await ready(() => save().isDisabled(), 'dirty stale draft is disabled');
  assert.equal(await field('Attack').inputValue(), '7');
  const beforeStale = posts.length;
  await assertNoPost(beforeStale);
  const useCurrent = row.getByRole('button', {name: 'Use current envelope', exact: true});
  await useCurrent.click();
  await waitValue(field('Attack'), '9/2');
  await waitValue(field('Release'), '3/8');
  report.checks.replUpdates = {clean: replEdit.state['raw-knobs-edn'], concurrent: concurrent.state['raw-knobs-edn'],
    reopened: {attack: await field('Attack').inputValue(), release: await field('Release').inputValue()}, staleCommandsPosted: posts.length - beforeStale};

  await setStages({Attack: '0', Release: '', Accelerate: '0'});
  const cleared = await commit(page, () => save().click());
  assert.deepEqual(cleared.command['envelope-changes'], {attack: null, release: null, accelerate: null});
  assert.equal(rawLink(await repl()).envelope, undefined);
  await controls.close();
  await controls.open();
  for (const label of ['Attack', 'Release', 'Accelerate']) await waitValue(field(label), '');
  report.checks.continuousCleared = cleared;
  await controls.close();

  await command('{:op :cue/launch :cue-id :indigo :launch {:mode :persistent}}');
  const step = await replace(knobId, `{:id "${steppedId}" :destination {:kind :param :cue-id :indigo :param :level}
    :range [0 1] :input [0 1] :direction :up :curve :linear :quantize :integer
    :envelope {:attack {:beats 1/4} :release {:beats 4}}}`);
  assert.equal(rawLink(step.state, steppedId).quantize, 'integer');
  const stepRow = card.locator(`li.knob-link[data-link-id="${steppedId}"]`);
  const stepToggle = stepRow.getByRole('button', {name: 'Envelope', exact: true});
  await controls.open(stepToggle);
  await waitValue(field('Attack', stepRow), '1/4');
  await waitValue(field('Release', stepRow), '4');
  assert.equal(await field('Accelerate', stepRow).count(), 0);
  await setStages({Attack: '0', Release: ''}, stepRow);
  const clearedStep = await commit(page, () => save(stepRow).click());
  assert.deepEqual(clearedStep.command['envelope-changes'], {attack: null, release: null});
  const storedStep = rawLink(await repl(), steppedId);
  assert.deepEqual(storedStep.envelope, {});
  assert.equal(storedStep.quantize, 'integer');
  await controls.close(stepToggle);
  await controls.open(stepToggle);
  await waitValue(field('Attack', stepRow), '');
  await waitValue(field('Release', stepRow), '');
  assert.equal(await field('Accelerate', stepRow).count(), 0);
  report.checks.steppedCleared = {posted: clearedStep, stored: storedStep};
  await shot(panel, 'stepped-instant');

  if (revision !== 'd9d7c659bac57909baf0902596021cf7774e8534') {
    const exact = '1.234567890123456789';
    const decimalId = 'ember-string-level';
    await command('{:op :cue/launch :cue-id "ember-string" :launch {:mode :persistent}}');
    const decimalSeed = await replace(knobId, `{:id "${decimalId}"
      :destination {:kind :param :cue-id "ember-string" :param :level}
      :range [1/8 7/8] :input [1/16 15/16] :unit :fraction
      :envelope {:attack {:beats ${exact}M}}}`);
    assert.ok(decimalSeed.state['raw-knobs-edn'].includes(`${exact}M`));
    assert.match(decimalSeed.state['raw-knobs-edn'], /:cue-id "ember-string"/);
    const decimalRow = card.locator(`li.knob-link[data-link-id="${decimalId}"]`);
    const decimalToggle = decimalRow.getByRole('button', {name: 'Envelope', exact: true});
    await controls.open(decimalToggle);
    await waitValue(field('Attack', decimalRow), exact);
    await waitValue(field('Release', decimalRow), '');
    await setStages({Accelerate: '3/4'}, decimalRow);
    const decimalEdit = await commit(page, () => save(decimalRow).click());
    assert.ok(decimalEdit.decodedEdn.includes(`${exact}M`));
    assert.match(decimalEdit.decodedEdn, /:cue-id "ember-string"/);
    assert.deepEqual(decimalEdit.command['envelope-changes'], {accelerate: {beats: 3/4}});
    const decimalStored = await repl();
    assert.ok(decimalStored['raw-knobs-edn'].includes(`${exact}M`));
    assert.match(decimalStored['raw-knobs-edn'], /:cue-id "ember-string"/);
    assert.match(decimalStored['raw-knobs-edn'], /:accelerate \{:beats 3\/4\}/);
    assert.equal(rawLink(decimalStored, decimalId).unit, 'fraction');
    assert.deepEqual(rawLink(decimalStored, decimalId).range, [1/8, 7/8]);
    await controls.close(decimalToggle);
    await controls.open(decimalToggle);
    await waitValue(field('Attack', decimalRow), exact);
    await waitValue(field('Accelerate', decimalRow), '3/4');
    report.checks.taggedDecimal = {posted: decimalEdit, ownerEdn: decimalStored['raw-knobs-edn'], input: exact};
  }
}

async function main() {
  const port = await ready(() => file('port'), 'Jetty port', 180000);
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium', args: [
    '--headless=new', '--no-sandbox', '--disable-dev-shm-usage', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader',
  ]});
  report.browser = browser.version();
  try {
    const page = await browser.newPage({viewport: {width: 1440, height: 1100}, deviceScaleFactor: 1});
    page.setDefaultTimeout(35000);
    const posts = [];
    const connected = [];
    page.on('pageerror', error => report.pageErrors.push(error.message));
    page.on('console', message => { if (message.type() === 'error') report.consoleErrors.push(message.text().split('\n')[0]); });
    page.on('requestfailed', request => { if (commandPost(request)) report.requestErrors.push(request.failure()); });
    page.on('request', request => { if (commandPost(request)) posts.push(request.postData()); });
    page.on('websocket', socket => connected.push(socket.url()));
    const response = await page.goto(`http://127.0.0.1:${port.trim()}/perform`, {waitUntil: 'domcontentloaded'});
    assert.equal(response.status(), 200);
    try {
      await exercise(page, posts);
      assert.ok(connected.some(url => url.includes('/api/state/stream')));
      assert.deepEqual(report.pageErrors, []);
      assert.deepEqual(report.requestErrors, []);
      assert.deepEqual(report.consoleErrors, []);
      report.websocket = connected.map(link => new URL(link).pathname);
      report.postCount = posts.length;
    } catch (error) {
      report.failure = error.stack;
      try {
        const panel = page.getByRole('region', {name: 'Linked knobs'});
        if (await panel.count()) await shot(panel, 'failure');
      } catch (screenshotError) {
        report.screenshotError = screenshotError.message;
      }
      throw error;
    }
  } finally {
    await fs.writeFile(path.join(output, kind + '-report.json'), JSON.stringify(report, null, 2));
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
