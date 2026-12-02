const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright-core');

const [control, output, kind, revision] = process.argv.slice(2);
const baseline = kind === 'baseline';
const allowRowRejection = process.env.TOL937_ALLOW_ROW_REJECTION === '1';
const envelope = {attack: {beats: 0.25}, release: {beats: 4}, accelerate: {beats: 0.5}};
const updatedEnvelope = {attack: {beats: 1}, release: {beats: 2}, accelerate: {beats: 0.75}};
const steppedEnvelope = {attack: {beats: 0.25}, release: {beats: 4}};
const pause = ms => new Promise(resolve => setTimeout(resolve, ms));
const edn = value => JSON.stringify(value);
const report = {revision, kind, browser: null, requestErrors: [], pageErrors: [], consoleErrors: [], checks: {}};

async function ready(read, label, timeout = 12000) {
  const deadline = Date.now() + timeout;
  while (Date.now() < deadline) {
    const result = await read();
    if (result) return result;
    await pause(45);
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

async function shot(locator, name) {
  await locator.screenshot({path: path.join(output, kind + '-' + name + '.png'), animations: 'disabled', caret: 'hide'});
}

function commandPost(request, operation) {
  return request.method() === 'POST' && request.url().endsWith('/api/command') && request.postData()?.includes(operation);
}

async function commit(page, act, operation = 'knob/link') {
  const responsePromise = page.waitForResponse(response => commandPost(response.request(), operation));
  await act();
  const response = await responsePromise;
  const responseText = await response.text();
  const raw = response.request().postData();
  const {decoded: command, 'decoded-edn': decodedEdn} = await repl(`{:wire ${edn(raw)}}`);
  if (!response.ok()) {
    report.rejectedCommand = {command, decodedEdn, raw, status: response.status(), responseText};
    assert.fail(`${responseText}\nPosted ${decodedEdn}`);
  }
  assert.equal(command.op, operation);
  return {command, decodedEdn, raw, status: response.status()};
}

function rawLink(state, id) {
  return state['raw-knobs'][0].links.find(link => link.id === id);
}

function projectedLink(state, id) {
  return state['owner-view'].knobs[0].links.find(link => link.id === id);
}

async function rawSelection(details, label) {
  const control = details.getByLabel('Knob destination', {exact: true});
  await ready(async () => (await control.locator('option').allTextContents()).includes(label), label);
  await control.selectOption({label});
}

async function fill(details, values) {
  for (const [label, value] of Object.entries(values)) {
    await details.getByLabel(label, {exact: true}).fill(value);
  }
}

async function setSteps(details, label) {
  await details.getByLabel('Steps', {exact: true}).selectOption({label});
}

async function waitSummary(row, text) {
  await ready(async () => (await row.textContent())?.includes(text), text);
}

async function exercise(page, posts, connected) {
  const panel = page.getByRole('region', {name: 'Linked knobs'});
  await panel.waitFor();
  const name = 'Motion studies';
  await panel.getByLabel('New knob name', {exact: true}).fill(name);
  const create = await commit(page, () => panel.getByRole('button', {name: 'Create knob'}).click(), 'knob/create');
  const card = panel.locator('.knob-card');
  await card.waitFor();
  const details = card.locator('details.knob-add-link');
  await details.getByText('Add destination', {exact: true}).click();
  const accelerate = details.getByLabel('Accelerate', {exact: true});
  const linkButton = details.getByRole('button', {name: 'Link', exact: true});
  const alert = panel.getByRole('alert');
  const stages = {Attack: '1/4', Release: '4', Accelerate: '1/2'};
  const row = linkId => card.locator(`li.knob-link[data-link-id="${linkId}"]`);
  const expectPosted = async (result, id, fields) => {
    const link = result.command.link;
    assert.equal(link.id, id);
    assert.equal(result.command['knob-id'], create.command['knob-id']);
    for (const [key, value] of Object.entries(fields)) assert.deepEqual(link[key], value);
    await row(id).waitFor();
    const state = await repl();
    const stored = rawLink(state, id);
    const projected = projectedLink(state, id);
    for (const [key, value] of Object.entries(fields)) assert.deepEqual(stored[key], value);
    for (const [key, value] of Object.entries(fields)) assert.deepEqual(projected[key], value);
    assert.equal(stored.id, projected.id);
    assert.ok(state.packet?.frame > 0);
    return {posted: result, committed: stored, projected};
  };
  const expectRefusal = async errorText => {
    const before = posts.length;
    await linkButton.click();
    await alert.waitFor();
    await ready(async () => (await alert.textContent())?.includes(errorText), errorText);
    assert.equal(posts.length, before, 'form refusal did not POST');
    return await alert.textContent();
  };

  await rawSelection(details, 'ember · level (number)');
  await fill(details, stages);
  assert.equal(await accelerate.inputValue(), stages.Accelerate);
  const continuous = await commit(page, () => linkButton.click());
  report.checks.continuous = await expectPosted(continuous, 'link-1', {envelope, quantize: undefined});
  await waitSummary(row('link-1'), 'smooths 0.25 beats up · 4 beats down · full speed in 0.5 beats');

  await rawSelection(details, 'indigo · level (number)');
  await fill(details, stages);
  assert.equal(await accelerate.inputValue(), '1/2');
  await shot(panel, 'typed-continuous');
  await setSteps(details, 'Whole numbers');
  await accelerate.waitFor({state: 'hidden'});
  assert.equal(await accelerate.count(), 0);
  assert.equal(await details.getByLabel('Attack', {exact: true}).inputValue(), '1/4');
  assert.equal(await details.getByLabel('Release', {exact: true}).inputValue(), '4');
  await shot(panel, 'switched-to-steps');

  if (baseline) {
    const message = await expectRefusal('Acceleration smooths a continuous destination');
    const state = await repl();
    assert.equal(state['raw-knobs'][0].links.length, 1);
    assert.equal(await card.locator('li.knob-link').count(), 1);
    report.checks.stepped = {message, committedLinkCount: state['raw-knobs'][0].links.length, commandPosted: false};
    await shot(panel, 'blocked');
    return;
  }

  await setSteps(details, 'Continuous');
  await accelerate.waitFor();
  assert.equal(await accelerate.inputValue(), '1/2', 'returning to Continuous restores the draft');
  report.checks.restoredDraftAcceleration = await accelerate.inputValue();
  await setSteps(details, 'Whole numbers');
  const stepped = await commit(page, () => linkButton.click());
  report.checks.stepped = await expectPosted(stepped, 'link-2', {envelope: steppedEnvelope, quantize: 'integer'});
  await waitSummary(row('link-2'), 'smooths 0.25 beats up · 4 beats down');
  assert.doesNotMatch(await row('link-2').textContent(), /full speed in/);
  await details.getByText('Add destination', {exact: true}).click();
  await shot(panel, 'saved');

  const knobId = create.command['knob-id'];
  const ownerUpdate = await repl(`{:command {:op :knob/link :knob-id ${edn(knobId)} :link {:id "link-1"
    :destination {:kind :param :cue-id :ember :param :level} :range [0 7/8] :input [0 1] :direction :up :curve :linear
    :envelope {:attack {:beats 1} :release {:beats 2} :accelerate {:beats 3/4}}}}}`);
  assert.equal(ownerUpdate.reply.status, 'accepted');
  assert.deepEqual(rawLink(ownerUpdate.state, 'link-1').envelope, updatedEnvelope);
  await waitSummary(row('link-1'), 'smooths 1 beats up · 2 beats down · full speed in 0.75 beats');
  assert.equal(await row('link-1').getByLabel(/Attack|Release|Accelerate/).count(), 0, 'saved envelope is display-only');
  assert.equal(await row('link-1').getByLabel('Steps', {exact: true}).count(), 0, 'saved quantization has no row editor');
  report.checks.replEdit = {owner: ownerUpdate.reply, committed: rawLink(ownerUpdate.state, 'link-1'), studioSummary: await row('link-1').textContent()};

  const opened = row('link-1');
  const fieldUpdates = [];
  let expectedSettled = 0.25;
  try {
    const range = opened.getByLabel('ember · level from', {exact: true});
    const editedRange = await commit(page, async () => { await range.fill('1/4'); await range.press('Enter'); });
    fieldUpdates.push(await expectPosted(editedRange, 'link-1', {range: [0.25, 0.875], envelope: updatedEnvelope}));
    await ready(async () => (await range.inputValue()) === '0.25', 'committed range in Studio');
    const direction = opened.getByLabel('ember · level direction', {exact: true});
    const editedDirection = await commit(page, () => direction.selectOption('down'));
    fieldUpdates.push(await expectPosted(editedDirection, 'link-1', {direction: 'down', range: [0.25, 0.875], envelope: updatedEnvelope}));
    await ready(async () => (await direction.inputValue()) === 'down', 'committed direction in Studio');
    const curve = opened.getByLabel('ember · level curve', {exact: true});
    const editedCurve = await commit(page, () => curve.selectOption('ease-in'));
    fieldUpdates.push(await expectPosted(editedCurve, 'link-1', {curve: 'ease-in', direction: 'down', range: [0.25, 0.875], envelope: updatedEnvelope}));
    await ready(async () => (await curve.inputValue()) === 'ease-in', 'committed curve in Studio');
    for (const edit of fieldUpdates) {
      assert.match(edit.posted.decodedEdn, /:accelerate \{:beats 3\/4\}/);
      assert.match(edit.posted.decodedEdn, /:range \[0\.25 7\/8\]/);
    }
    const typedRowOwner = await repl();
    assert.match(typedRowOwner['raw-knobs-edn'], /:accelerate \{:beats 3\/4\}/);
    assert.match(typedRowOwner['raw-knobs-edn'], /:range \[0\.25 7\/8\]/);
    report.checks.studioRowEdits = {posts: fieldUpdates, ownerEdn: typedRowOwner['raw-knobs-edn']};
    const steppedDirection = row('link-2').getByLabel('indigo · level direction', {exact: true});
    const editedSteppedDirection = await commit(page, () => steppedDirection.selectOption('down'));
    report.checks.steppedRowEdit = await expectPosted(editedSteppedDirection, 'link-2', {direction: 'down', envelope: steppedEnvelope, quantize: 'integer'});
    assert.match(editedSteppedDirection.decodedEdn, /:quantize :integer/);
    await shot(panel, 'read-and-edited');
    const upperEndpoint = opened.getByLabel('ember · level to', {exact: true});
    const editedTo = await commit(page, async () => { await upperEndpoint.fill('0.95'); await upperEndpoint.press('Enter'); });
    report.checks.studioToEdit = await expectPosted(editedTo, 'link-1', {
      range: [0.25, 0.95], direction: 'down', curve: 'ease-in', envelope: updatedEnvelope,
    });
    assert.match(editedTo.decodedEdn, /:accelerate \{:beats 3\/4\}/);
    await ready(async () => (await upperEndpoint.inputValue()) === '0.95', 'committed upper range endpoint in Studio');
  } catch (error) {
    if (!allowRowRejection) throw error;
    assert.match(error.message, /Direction is :up or :down/);
    report.checks.studioRowEditsRejected = {message: error.message, committed: rawLink(await repl(), 'link-1')};
    await shot(panel, 'row-edit-rejected');
    expectedSettled = 0.875;
  }

  const slider = card.getByLabel('Motion studies knob', {exact: true});
  const valueLabel = card.getByLabel('Motion studies value', {exact: true});
  const fraction = await repl(`{:command {:op :knob/set :knob-id ${edn(knobId)} :value 1/3}}`);
  assert.equal(fraction.reply.status, 'accepted');
  assert.match(fraction.state['raw-knobs-edn'], /:value 1\/3(?:[, }])/);
  await ready(async () => Math.abs(Number(await slider.inputValue()) - 1 / 3) <= 0.0005 &&
    await valueLabel.textContent() === '0.333', 'REPL 1/3 reflected in Studio slider and value');
  report.checks.replFractionTurn = {reply: fraction.reply, ownerEdn: fraction.state['raw-knobs-edn'],
    slider: await slider.inputValue(), label: await valueLabel.textContent()};

  const knobTurn = await repl(`{:command {:op :knob/set :knob-id ${edn(knobId)} :value 1}}`);
  assert.equal(knobTurn.reply.status, 'accepted');
  await ready(async () => (await slider.inputValue()) === '1', 'REPL turn reflected in Studio');
  const end = await ready(async () => {
    const state = await repl();
    const liveLink = projectedLink(state, 'link-1');
    return liveLink.current?.value === expectedSettled && !liveLink['diverged?'] && state;
  }, 'REPL turn settling in the show owner');
  await waitSummary(row('link-1'), expectedSettled.toFixed(3));
  report.checks.replTurn = {reply: knobTurn.reply, projection: projectedLink(end, 'link-1'), slider: await slider.inputValue(), packet: end.packet};

  await details.getByText('Add destination', {exact: true}).click();
  await rawSelection(details, 'breathe · level (number)');
  await fill(details, {Accelerate: '1/2'});
  report.checks.accelerationWithoutStage = await expectRefusal('Acceleration needs an attack or release');
  await fill(details, {Attack: '1/4', Accelerate: 'invalid'});
  report.checks.invalidContinuous = await expectRefusal('beats from 0 to 64');
  await setSteps(details, 'Whole numbers');
  const invalidHidden = await commit(page, () => linkButton.click());
  report.checks.invalidHiddenWhenStepped = await expectPosted(invalidHidden, 'link-3', {envelope: {attack: {beats: 0.25}}, quantize: 'integer'});

  await rawSelection(details, 'Show variable…');
  await fill(details, {Variable: 'look/zero', Attack: '0', Release: '', Accelerate: '0'});
  const zero = await commit(page, () => linkButton.click());
  report.checks.zeroAndBlankContinuous = await expectPosted(zero, 'link-4', {envelope: undefined, quantize: undefined});

  await rawSelection(details, 'Show variable…');
  await fill(details, {Variable: 'look/stepped', Attack: '0', Release: '', Accelerate: '1/2'});
  await setSteps(details, 'Whole numbers');
  const blank = await commit(page, () => linkButton.click());
  report.checks.explicitInstantStepped = await expectPosted(blank, 'link-5', {envelope: {}, quantize: 'integer'});
  assert.equal(await alert.count(), 0);
  assert.ok(connected.some(url => url.includes('/api/state/stream')));
}

async function main() {
  const port = await ready(() => file('port'), 'Jetty port', 360000);
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium', args: [
    '--headless=new', '--no-sandbox', '--disable-dev-shm-usage', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader',
  ]});
  report.browser = browser.version();
  report.ownerRevision = (await file('owner-revision'))?.trim() || revision;
  try {
    const page = await browser.newPage({viewport: {width: 1440, height: 1100}, deviceScaleFactor: 1});
    page.setDefaultTimeout(9000);
    const posts = [];
    const connected = [];
    page.on('pageerror', error => report.pageErrors.push(error.message));
    page.on('console', message => { if (message.type() === 'error') report.consoleErrors.push(message.text().split('\n')[0]); });
    page.on('requestfailed', request => { if (request.url().includes('/api/command')) report.requestErrors.push(request.failure()); });
    page.on('request', request => { if (request.method() === 'POST' && request.url().endsWith('/api/command')) posts.push(request.postData()); });
    page.on('websocket', socket => connected.push(socket.url()));
    const response = await page.goto(`http://127.0.0.1:${port.trim()}/perform`, {waitUntil: 'domcontentloaded'});
    assert.equal(response.status(), 200);
    try {
      await exercise(page, posts, connected);
      assert.ok(connected.some(url => url.includes('/api/state/stream')));
      assert.deepEqual(report.pageErrors, []);
      assert.deepEqual(report.requestErrors, []);
      report.websocket = connected.map(link => new URL(link).pathname);
    } catch (error) {
      const panel = page.getByRole('region', {name: 'Linked knobs'});
      if (await panel.count()) await shot(panel, 'failure');
      report.failure = error.stack;
      throw error;
    }
  } finally {
    await fs.writeFile(path.join(output, kind + '-report.json'), JSON.stringify(report, null, 2));
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
