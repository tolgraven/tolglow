import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [studio, control, directory, ...selected] = process.argv.slice(2);
const settle = ms => new Promise(resolve => setTimeout(resolve, ms));
const stageOf = (state, id) => state.stages.find(stage => stage['stage-id'] === id);
const replyFor = (state, id) => state.commands.find(entry => entry.request['command-id'] === id)?.result;
const instancesOf = (state, cue) => state.instances.filter(instance => instance['cue-id'] === cue);

async function fixture(path = 'state') {
  const response = await fetch(control + '/' + path, {method: path === 'state' ? 'GET' : 'POST'});
  const result = await response.json();
  assert.ok(response.ok, JSON.stringify(result));
  return result;
}

async function until(read, test, description, ms = 12000) {
  const deadline = Date.now() + ms;
  let value;
  do {
    value = await read();
    if (test(value)) return value;
    await settle(65);
  } while (Date.now() < deadline);
  throw new Error('Timed out waiting for ' + description);
}

function wireFields(text) {
  if (!text) return {};
  try {
    const data = JSON.parse(text);
    if (!Array.isArray(data)) return data || {};
    if (data[0] !== '^ ') return {};
    const row = {};
    for (let index = 1; index < data.length; index += 2) {
      const value = data[index + 1];
      row[data[index].replace(/^~:/, '')] = typeof value === 'string' ? value.replace(/^~:/, '') : value;
    }
    return row;
  } catch {
    return {};
  }
}

function requestInfo(request) {
  if (new URL(request.url()).pathname !== '/api/command') return {};
  const body = wireFields(request.postData());
  return {
    op: body.op,
    id: body['command-id'],
    stage: body['stage-id'],
    sequence: body['stage-sequence'],
    value: body.value,
  };
}

async function observe(page, barePending = false) {
  const trace = {http: [], sockets: [], pageErrors: []};
  await page.addInitScript(({barePending}) => {
    window.qaDocument = crypto.randomUUID();
    if (barePending) {
      // Leave the real fetch response intact. In this case only, keep the
      // client's timer from aborting the edit before Ring returns pending.
      const fetchFromStudio = window.fetch.bind(window);
      window.fetch = (resource, options) => {
        if (typeof options?.body === 'string' && options.body.includes('cue-stage/edit')) {
          const request = {...options};
          delete request.signal;
          return fetchFromStudio(resource, request);
        }
        return fetchFromStudio(resource, options);
      };
    }
  }, {barePending});

  page.on('request', request => {
    const known = requestInfo(request);
    if (known.op) trace.http.push({...known, event: 'request'});
  });
  page.on('requestfailed', request => {
    const known = requestInfo(request);
    if (known.op) trace.http.push({...known, event: 'lost', error: request.failure()?.errorText});
  });
  page.on('response', async response => {
    const known = requestInfo(response.request());
    if (known.op) {
      try {
        const body = wireFields(await response.text());
        trace.http.push({...known, event: 'response', http: response.status(), status: body.status, code: body.code,
                         message: body.message});
      } catch (error) {
        trace.http.push({...known, event: 'unreadable', error: String(error)});
      }
    }
  });
  page.on('websocket', socket => {
    if (new URL(socket.url()).pathname === '/api/state/stream') {
      socket.on('framesent', event => {
        if (String(event.payload).includes('resync')) trace.sockets.push({event: 'resync'});
      });
      socket.on('framereceived', event => {
        const frame = String(event.payload);
        const ids = trace.http.filter(row => row.event === 'request' && row.op.startsWith('cue-stage/') && frame.includes(row.id))
                              .map(row => row.id);
        const outcomes = ['staged-command-outcomes', 'history-command-outcomes'].filter(key => frame.includes(key));
        if (ids.length && outcomes.length) trace.sockets.push({event: 'pushed', ids, outcomes});
      });
    }
  });
  page.on('pageerror', error => trace.pageErrors.push(error.message));
  return trace;
}

async function dropLaunchReply(page, trace) {
  await page.route('**/api/command', async route => {
    const request = requestInfo(route.request());
    if (request.op !== 'cue-stage/launch' || trace.dropped) return route.continue();
    trace.dropped = {id: request.id};
    const response = await route.fetch({timeout: 12000});
    trace.dropped.http = response.status();
    trace.dropped.body = wireFields(await response.text());
    // Ring has really admitted the request and returned plain pending. Drop
    // only that network response. The owner gate is released by the test.
    await route.abort('failed');
  });
}

const cardFor = (page, name) => page.getByRole('listitem', {name: 'Staged ' + name, exact: true});
const panelFor = page => page.getByRole('region', {name: 'Staged cues', exact: true});
const launchButton = (card, grid = false) => card.getByRole('button', {name: grid ? 'Launch on bar' : 'Launch now', exact: true});
const errorText = async page => (await page.locator('.cue-stage-error').allTextContents()).join(' ');
const statusText = async card => (await card.locator('.cue-stage-state').allTextContents()).join(' ');

async function openPerform(page) {
  await page.goto(studio + '/perform');
  const cues = page.getByRole('group', {name: 'Performance sections'}).getByRole('button', {name: 'Cues', exact: true});
  if (await cues.isVisible()) await cues.click();
}

async function stageAction(page, cue, label) {
  const actions = page.getByRole('dialog', {name: label, exact: true});
  if (!(await actions.isVisible())) {
    const pad = page.locator(`#cue-grid [data-cue-id="${cue}"]:enabled`);
    await pad.waitFor();
    await pad.focus();
    await page.keyboard.press('Shift+F10');
  }
  return actions.getByRole('button', {name: 'Stage and adjust', exact: true});
}

async function openStage(page, cue, label) {
  await openPerform(page);
  const button = await stageAction(page, cue, label);
  await button.click();
  await button.waitFor({state: 'hidden'});
  const card = cardFor(page, label);
  await card.waitFor();
  const id = await card.getAttribute('data-stage-id');
  const state = await until(fixture, state => stageOf(state, id), 'the owner stage');
  return {card, stage: stageOf(state, id)};
}

async function navigate(page, route) {
  const before = await page.evaluate(() => window.qaDocument);
  await page.locator(`a.nav-item[data-view="${route}"]`).click();
  await page.waitForURL('**/' + route);
  assert.equal(await page.evaluate(() => window.qaDocument), before, 'navigation stays in the same Studio document');
}

async function queued(op, stageId) {
  const state = await until(fixture, state => state.queue.some(entry => entry.op === op && entry['stage-id'] === stageId),
                            'the real owner queue to contain ' + op);
  return state.queue.find(entry => entry.op === op && entry['stage-id'] === stageId);
}

async function acknowledged(command) {
  const id = command['command-id'];
  const state = await until(fixture, state => replyFor(state, id), 'the owner reply for ' + command.op);
  return replyFor(state, id);
}

async function lostReply(trace, request) {
  await until(() => trace, trace => trace.dropped?.body &&
    trace.http.some(row => row.id === request['command-id'] && row.event === 'lost'), 'the lost HTTP response');
  assert.equal(trace.dropped.http, 200);
  assert.deepEqual(trace.dropped.body, {status: 'pending', message: 'Command remains queued'});
}

async function recordWaiting(card, result, wording) {
  // The old UI immediately treated an aborted fetch as a hard failure. Read
  // its actual label and enabled state as well as the candidate's wait state.
  await Promise.race([
    card.locator('.cue-stage-state').filter({hasText: wording}).waitFor({timeout: 2200}).catch(() => {}),
    card.page().locator('.cue-stage-error').waitFor({timeout: 2200}).catch(() => {}),
  ]);
  result.waitStatus = await statusText(card);
  result.launchEnabledWhileWaiting = await launchButton(card).isEnabled();
}

async function lateRejection(page, trace, result) {
  await dropLaunchReply(page, trace);
  const {card, stage} = await openStage(page, 'ember', 'Ember');
  await fixture('hold');
  result.revision = await fixture('revise');
  await launchButton(card).click();
  result.request = await queued('cue-stage/launch', stage['stage-id']);
  assert.equal(result.request['expected-effect-version'], stage['effect-version']);
  await lostReply(trace, result.request);
  await recordWaiting(card, result, /confirm.*launch/i);
  await navigate(page, 'develop');
  await card.waitFor({state: 'hidden'});
  await fixture('resume');
  result.owner = await acknowledged(result.request);
  assert.equal(result.owner.code, 'stage-revised');

  await navigate(page, 'perform');
  await card.waitFor();
  const expected = /cue or effect definition changed/i;
  await page.locator('.cue-stage-error').filter({hasText: expected}).waitFor({timeout: 3500}).catch(() => {});
  result.after = {status: await statusText(card), error: await errorText(page),
                  launchEnabled: await launchButton(card).isEnabled()};
  const state = await fixture();
  result.staged = stageOf(state, stage['stage-id']);
  result.instances = instancesOf(state, 'ember');
  result.receipt = state['staged-command-outcomes']?.find(row => row['command-id'] === result.request['command-id']);
  await panelFor(page).screenshot({path: join(directory, 'late-rejection.png'), animations: 'disabled'});
  assert.equal(result.launchEnabledWhileWaiting, false, 'launch stays guarded after response loss');
  assert.match(result.waitStatus, /waiting for the show to confirm the launch/i);
  assert.match(result.after.error, expected, 'late refusal reaches the remounted panel');
  assert.equal(result.receipt?.code, 'stage-revised');
  assert.equal(result.after.launchEnabled, true);
  assert.equal(result.staged['effect-version'], result.revision['effect-version']);
  assert.deepEqual(result.instances, []);
}

async function setPlaying(page, playing) {
  if ((await fixture()).transport['playing?'] !== playing) {
    await page.getByRole('button', {name: playing ? 'Play transport' : 'Pause transport', exact: true}).click();
    await until(fixture, state => state.transport['playing?'] === playing, 'the requested transport state');
  }
}

async function lateEditLaunch(page, trace, result) {
  const {card, stage} = await openStage(page, 'sage', 'Sage');
  const id = stage['stage-id'];
  await setPlaying(page, false);
  await page.locator('#launch-grid').selectOption('bar');
  const launch = launchButton(card, true);
  const slider = card.getByLabel('level for the staged cue', {exact: true});
  await fixture('hold');
  await slider.fill('0.4');
  await slider.blur();
  await launch.click();
  result.edit = await queued('cue-stage/edit', id);

  const editId = result.edit['command-id'];
  const response = await until(() => trace.http.find(row => row.id === editId && row.event === 'response'),
                               Boolean, 'Ring pending for the edit');
  assert.equal(response.http, 200);
  assert.equal(response.status, 'pending');
  assert.equal(response.message, 'Command remains queued');
  assert.ok(!trace.http.some(row => row.event === 'request' && row.op === 'cue-stage/launch' && row.stage === id),
            'no launch before an owner edit acknowledgement');
  await recordWaiting(card, result, /confirm.*edit/i);
  await navigate(page, 'develop');
  await card.waitFor({state: 'hidden'});
  await fixture('resume');
  result.owner = await acknowledged(result.edit);
  assert.equal(result.owner.status, 'accepted');
  const postEdit = await fixture();
  result.editReceipt = postEdit['history-command-outcomes']?.find(row => row['command-id'] === editId);
  result.afterEdit = stageOf(postEdit, id);
  assert.equal(result.editReceipt?.status, 'accepted');
  assert.equal(result.afterEdit.params.level, 0.4);
  const waiting = await until(fixture, state => stageOf(state, id)?.status === 'scheduled',
                              'one deferred grid launch after the pushed edit outcome', 9500);
  result.scheduled = stageOf(waiting, id);
  assert.equal(result.scheduled.params.level, 0.4);
  assert.deepEqual(instancesOf(waiting, 'sage'), []);
  await navigate(page, 'perform');
  await card.locator('.cue-stage-state').filter({hasText: 'Launches at beat'}).waitFor();
  await card.screenshot({path: join(directory, 'late-edit-grid.png'), animations: 'disabled'});
  await navigate(page, 'develop');
  await navigate(page, 'perform');
  await card.locator('.cue-stage-state').filter({hasText: 'Launches at beat'}).waitFor();
  await setPlaying(page, true);
  const finished = await until(fixture, state => !stageOf(state, id) && instancesOf(state, 'sage').length === 1,
                               'the Sage launch to commit exactly once');
  result.instances = instancesOf(finished, 'sage');
  result.launchRequests = trace.http.filter(row => row.event === 'request' && row.op === 'cue-stage/launch' && row.stage === id);
  assert.match(result.waitStatus, /waiting for the show to confirm the edit/i);
  assert.equal(result.launchRequests.length, 1);
  assert.equal(result.instances[0].params.level, 0.4);
  assert.ok(result.instances[0]['started-at-beat'] >= result.scheduled['due-beat'] - 1e-6);
}

async function checkOnly(page, trace) {
  const mutations = () => trace.http.filter(row => row.event === 'request').length;
  const checks = () => trace.sockets.filter(item => item.event === 'resync').length;
  const before = {mutations: mutations(), checks: checks()};
  await panelFor(page).getByRole('button', {name: 'Check show status', exact: true}).click();
  await until(checks, count => count > before.checks, 'an actual resync request');
  const result = {mutations: mutations() - before.mutations, resyncs: checks() - before.checks};
  assert.equal(result.mutations, 0);
  return result;
}

async function replacement(page, trace, result) {
  await dropLaunchReply(page, trace);
  const {card, stage} = await openStage(page, 'amber', 'Amber');
  const id = stage['stage-id'];
  await fixture('hold');
  result.replacement = await fixture('replace?stage=' + encodeURIComponent(id));
  await launchButton(card).click();
  result.request = await queued('cue-stage/launch', id);
  await lostReply(trace, result.request);
  await recordWaiting(card, result, /confirm.*launch/i);

  if (/waiting for the show to confirm/i.test(result.waitStatus)) {
    const discard = card.getByRole('button', {name: 'Discard stage', exact: true});
    const panel = panelFor(page);
    await discard.waitFor({timeout: 38000});
    result.expiredStatus = await statusText(card);
    assert.match(result.expiredStatus, /studio could not confirm the launch/i);
    await panel.screenshot({path: join(directory, 'confirmation-expired.png'), animations: 'disabled'});
    result.confirmationLayout = await card.locator('.cue-stage-state').evaluate(status => {
      const box = status.getBoundingClientRect();
      const header = status.closest('.cue-stage-head').getBoundingClientRect();
      const card = status.closest('.cue-stage').getBoundingClientRect();
      const panel = status.closest('.cue-staging-panel').getBoundingClientRect();
      const range = document.createRange();
      range.selectNodeContents(status);
      const lines = [...range.getClientRects()];
      const left = Math.max(box.left, header.left, card.left, panel.left);
      const right = Math.min(box.right, header.right, card.right, panel.right);
      return {lines: lines.length, width: box.width, whiteSpace: getComputedStyle(status).whiteSpace,
              overflow: Math.max(0, status.scrollWidth - status.clientWidth,
                                 ...lines.map(line => Math.max(left - line.left, line.right - right)))};
    });
    assert.ok(result.confirmationLayout.lines > 0 && result.confirmationLayout.overflow <= 1 &&
              result.confirmationLayout.whiteSpace !== 'nowrap',
              'confirmation text is visible within its card: ' + JSON.stringify(result.confirmationLayout));
    result.checkOnly = await checkOnly(page, trace);
    await discard.click();
    const state = await until(fixture, state => state.queue.some(entry =>
      entry.op === 'cue-stage/cancel' && entry['stage-id'] === id &&
      trace.http.some(row => row.event === 'request' && row.id === entry['command-id'])), 'the explicit discard');
    result.discard = state.queue.find(entry => entry.op === 'cue-stage/cancel' &&
      trace.http.some(row => row.event === 'request' && row.id === entry['command-id']));
    assert.equal(result.discard['stage-sequence'], stage.sequence);
  }

  await fixture('resume');
  result.owner = await acknowledged(result.request);
  assert.equal(result.owner.code, 'stage-replaced');
  if (result.discard) {
    result.discardOwner = await acknowledged(result.discard);
    assert.equal(result.discardOwner.code, 'stage-replaced');
  }
  const refreshed = await until(fixture, state => stageOf(state, id)?.sequence > stage.sequence, 'the new opening');
  result.current = stageOf(refreshed, id);
  assert.equal(result.current.params.level, 0.3);
  assert.deepEqual(instancesOf(refreshed, 'amber'), []);
  await card.locator('output').filter({hasText: '0.30'}).waitFor();
  result.newOpeningEnabled = await launchButton(card).isEnabled();
  result.currentError = await errorText(page);

  await launchButton(card).click();
  const finished = await until(fixture, state => !stageOf(state, id) && instancesOf(state, 'amber').length === 1,
                               'one explicit launch of the replacement stage');
  result.instances = instancesOf(finished, 'amber');
  result.requests = trace.http.filter(row => row.event === 'request' && row.op === 'cue-stage/launch' && row.stage === id);
  assert.equal(result.newOpeningEnabled, true);
  assert.equal(result.currentError, '', 'old opening replies do not leak into the replacement');
  assert.ok(result.checkOnly?.resyncs > 0, 'expired launch offers a read-only check');
  assert.equal(result.instances[0].params.level, 0.3);
  assert.deepEqual(result.requests.map(entry => entry.sequence), [stage.sequence, result.current.sequence]);
}

async function replacementResponseFirst(page, trace, result) {
  let withholding = false;
  const frames = [];
  await page.routeWebSocket(url => url.pathname === '/api/state/stream', socket => {
    const real = socket.connectToServer();
    real.onMessage(message => {
      if (withholding) frames.push([socket, message]);
      else socket.send(message);
    });
  });
  const {card, stage} = await openStage(page, 'amber', 'Amber');
  const id = stage['stage-id'];
  await fixture('hold');
  await fixture('replace?stage=' + encodeURIComponent(id));
  await launchButton(card).click();
  result.request = await queued('cue-stage/launch', id);
  withholding = true;
  await fixture('resume');
  result.owner = await acknowledged(result.request);
  result.http = await until(() => trace.http.find(row => row.id === result.request['command-id'] && row.event === 'response'),
                            Boolean, 'the real HTTP refusal');
  assert.equal(result.http.http, 422);
  assert.equal(result.owner.code, 'stage-replaced');
  const oldError = page.locator('.cue-stage-error');
  await oldError.waitFor({timeout: 3000}).catch(() => {});
  result.errorBeforeProjection = await errorText(page);
  await until(() => frames.length, Boolean, 'a real withheld owner projection');
  result.withheldFrames = frames.length;
  withholding = false;
  frames.forEach(([socket, message]) => socket.send(message));
  await card.locator('output').filter({hasText: '0.30'}).waitFor();
  result.errorAfterProjection = await errorText(page);
  result.current = stageOf(await fixture(), id);
  assert.ok(result.current.sequence > stage.sequence);
  assert.equal(await launchButton(card).isEnabled(), true);
  assert.equal(result.errorAfterProjection, '', 'old-stage HTTP refusal stays scoped after replacement');
}

async function loseBeforeEnqueue(page, trace, op) {
  await page.route('**/api/command', async route => {
    const request = requestInfo(route.request());
    if (request.op !== op || trace.neverForwarded) return route.continue();
    trace.neverForwarded = request;
    await route.abort('failed');
  });
}

async function lostBeforeQueue(trace) {
  await until(() => trace, trace => trace.neverForwarded &&
    trace.http.some(row => row.id === trace.neverForwarded.id && row.event === 'lost'), 'the unforwarded request');
  const state = await fixture();
  const request = trace.neverForwarded;
  assert.ok(!state.queue.some(entry => entry['command-id'] === request.id), 'the owner has not received the lost request');
  return request;
}

async function lostOpen(page, trace, result) {
  await loseBeforeEnqueue(page, trace, 'cue-stage/open');
  await openPerform(page);
  await fixture('hold');
  await (await stageAction(page, 'merlot', 'Merlot')).click();
  result.first = await lostBeforeQueue(trace);
  const panel = panelFor(page);
  const stop = panel.getByRole('button', {name: 'Stop waiting for stage opening', exact: true});
  await stop.waitFor({timeout: 38000});
  result.checkOnly = await checkOnly(page, trace);

  const before = trace.http.filter(row => row.event === 'request').length;
  await stop.click();
  await stop.waitFor({state: 'hidden'});
  result.afterStop = await fixture();
  assert.ok(!result.afterStop.stages.some(stage => stage['cue-id'] === 'merlot'));
  assert.equal(trace.http.filter(row => row.event === 'request').length, before, 'Stop waiting is local only');

  await (await stageAction(page, 'merlot', 'Merlot')).click();
  const received = await until(fixture, state => state.queue.some(entry => entry.op === 'cue-stage/open'),
                               'a deliberate fresh open');
  result.second = received.queue.find(entry => entry.op === 'cue-stage/open');
  assert.notEqual(result.second['command-id'], result.first.id);
  assert.notEqual(result.second['stage-id'], result.first.stage);
  await fixture('resume');
  result.owner = await acknowledged(result.second);
  assert.equal(result.owner.status, 'accepted');
  await cardFor(page, 'Merlot').waitFor();
  assert.equal((await fixture()).stages.filter(stage => stage['cue-id'] === 'merlot').length, 1);
}

async function lostCancellation(page, trace, result) {
  await loseBeforeEnqueue(page, trace, 'cue-stage/cancel');
  const {card, stage} = await openStage(page, 'ice', 'Ice');
  const id = stage['stage-id'];
  await fixture('hold');
  await card.getByRole('button', {name: 'Cancel', exact: true}).click();
  result.first = await lostBeforeQueue(trace);
  assert.equal(result.first.sequence, stage.sequence);
  const retry = card.getByRole('button', {name: 'Retry cancellation', exact: true});
  await retry.waitFor({timeout: 38000});
  result.checkOnly = await checkOnly(page, trace);
  assert.deepEqual(stageOf(await fixture(), id), stage, 'the same opening is still waiting');

  await retry.click();
  result.second = await queued('cue-stage/cancel', id);
  assert.equal(result.second['command-id'], result.first.id);
  assert.equal(result.second['stage-sequence'], result.first.sequence);
  await fixture('resume');
  result.owner = await acknowledged(result.second);
  assert.equal(result.owner.status, 'accepted');
  await card.waitFor({state: 'hidden'});
  assert.equal(stageOf(await fixture(), id), undefined);
}

const phases = {'late-rejection': lateRejection, 'late-edit-grid': lateEditLaunch, replacement,
                'replacement-response-first': replacementResponseFirst,
                'lost-open': lostOpen, 'lost-cancellation': lostCancellation};
const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
await mkdir(directory, {recursive: true});
const browser = await chromium.launch({executablePath, headless: true,
  args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
const failures = [];
try {
  for (const name of selected.length ? selected : Object.keys(phases)) {
    const page = await browser.newPage({viewport: {width: 1440, height: 900}});
    const trace = await observe(page, name === 'late-edit-grid');
    const result = {phase: name, chromium: browser.version(), trace};
    try {
      await phases[name](page, trace, result);
      assert.deepEqual(trace.pageErrors, []);
    } catch (error) {
      result.failure = String(error);
      failures.push(name);
    } finally {
      await fixture('resume');
      await page.close();
      await writeFile(join(directory, name + '.json'), JSON.stringify(result, null, 2));
      console.log(JSON.stringify({phase: name, failure: result.failure ?? null}));
    }
  }
} finally {
  await browser.close();
}
console.log(JSON.stringify({failures}));
process.exitCode = failures.length ? 1 : 0;
