import assert from 'node:assert/strict';
import {writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, mode, evidence] = process.argv.slice(2);
const opening = 'Opening review goal';
const bridge = 'Bridge review goal';
const finale = 'Finale review goal';
const edited = 'Finale review goal, edited in the second window';
const receipt = {mode, requests: [], states: {}};
const failure = [];
const isGoalPost = r => r.method() === 'POST' && new URL(r.url()).pathname === '/api/agent-goal';
const checkStatus = (response, status) => assert.equal(response.status(), status);
const panel = page => page.getByRole('region', {name: 'Agent goals'});
const card = (page, text) => panel(page).locator('li.agent-goal', {
  has: page.locator('.agent-goal-text').filter({hasText: text}),
});
const moveUp = (page, text, rank) => card(page, text).getByRole('button', {name: `Move up Goal ${rank}, Set`, exact: true}).click();
const waitForCards = (page, wanted) => page.waitForFunction(
  order => JSON.stringify([...document.querySelectorAll('li.agent-goal .agent-goal-text')].map(e => e.textContent.trim())) === JSON.stringify(order),
  wanted, {timeout: 10000});

async function visible(page, wanted) {
  await waitForCards(page, wanted);
  return panel(page).locator('li.agent-goal .agent-goal-text').allTextContents();
}

async function active(page) {
  const response = await page.request.get(origin + '/api/state', {headers: {accept: 'application/json'}});
  assert.equal(response.status(), 200);
  return (await response.json())['agent-goals'].active;
}

const ids = goals => goals.map(g => g.id);
const ranks = goals => goals.map(({id, order, revision, text}) => ({id, order, revision, text}));

function transitTopLevel(body) {
  const wire = JSON.parse(body);
  assert.ok(Array.isArray(wire) && wire[0] === '^ ', 'request uses the browser transit map');
  const result = {};
  for (let i = 1; i < wire.length; i += 2) {
    const key = wire[i], value = wire[i + 1];
    if (typeof key === 'string' && key.startsWith('~:')) {
      result[key.slice(2)] = typeof value === 'string' && value.startsWith('~:') ? value.slice(2) : value;
    }
  }
  for (const match of ['op', 'id', 'order', 'expected-revision']) assert.ok(match in result, 'missing ' + match);
  return result;
}

async function pauseOneMove(page) {
  let capture, release, completed;
  const body = new Promise(resolve => { capture = resolve; });
  const held = new Promise(resolve => { release = resolve; });
  const done = new Promise(resolve => { completed = resolve; });
  const handler = async route => {
    const request = route.request();
    if (!isGoalPost(request)) {
      await route.continue();
      return;
    }
    const fields = transitTopLevel(request.postData());
    assert.equal(fields.op, 'reorder');
    capture(fields);
    await held;
    try {
      await route.continue();
    } finally {
      completed();
    }
  };
  await page.route('**/api/agent-goal', handler, {times: 1});
  return {body, release, done};
}

function nextPost(page) {
  return page.waitForResponse(r => isGoalPost(r.request()), {timeout: 10000});
}

const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  headless: true,
  args: ['--no-sandbox', '--disable-dev-shm-usage', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
});
let gate;
try {
  const windows = await Promise.all([browser.newContext({viewport: {width: 1440, height: 1000}}),
                                     browser.newContext({viewport: {width: 1440, height: 1000}})]);
  const [a, b] = await Promise.all(windows.map(window => window.newPage()));
  receipt.chromium = browser.version();
  for (const [label, page] of [['first', a], ['second', b]]) {
    page.on('pageerror', e => failure.push([label, String(e)]));
  }
  await Promise.all([a, b].map(async page => {
    await page.goto(origin + '/perform');
    const live = page.getByRole('button', {name: /^Live/});
    if (await live.isVisible()) await live.click();
    await panel(page).waitFor();
    await visible(page, [opening, bridge, finale]);
    await panel(page).scrollIntoViewIfNeeded();
  }));
  const initial = await active(a);
  assert.deepEqual(ids(initial), ['opening', 'bridge', 'finale']);
  receipt.states.initial = ranks(initial);
  console.log(mode, 'both windows loaded opening, bridge, finale');

  gate = await pauseOneMove(a);
  const staleResponse = nextPost(a);
  await moveUp(a, bridge, 2);
  const staleRequest = await gate.body;
  assert.equal(staleRequest.id, 'bridge');
  assert.equal(staleRequest.order, 1);
  assert.equal(staleRequest['expected-order'], mode === 'candidate' ? 2 : undefined);
  assert.equal(staleRequest['expected-revision'], initial[1].revision);
  receipt.requests.push({test: 'paused stale Move up', ...staleRequest});

  const bFirst = nextPost(b);
  await moveUp(b, finale, 3);
  checkStatus(await bFirst, 200);
  await visible(b, [opening, finale, bridge]);
  const bSecond = nextPost(b);
  await moveUp(b, finale, 2);
  checkStatus(await bSecond, 200);
  const secondRequest = transitTopLevel((await bSecond).request().postData());
  assert.notDeepEqual(staleRequest.source, secondRequest.source, 'the two windows send independent session labels');
  await visible(b, [finale, opening, bridge]);
  const advanced = await active(b);
  assert.deepEqual(ids(advanced), ['finale', 'opening', 'bridge']);
  assert.equal(advanced[2].revision, initial[1].revision, 'another move shifts rank independently of the goal revision');
  receipt.states.afterSecondWindow = ranks(advanced);
  gate.release();
  const response = await staleResponse;
  await gate.done;
  gate = undefined;
  receipt.staleHttp = response.status();
  receipt.staleBody = await response.text();

  if (mode === 'baseline') {
    checkStatus(response, 200);
    await visible(a, [bridge, finale, opening]);
    const jumped = await active(a);
    assert.deepEqual(ids(jumped), ['bridge', 'finale', 'opening']);
    assert.equal(jumped[0].order, 1);
    receipt.states.afterStaleClick = ranks(jumped);
    console.log('baseline reproduced 3→1: stale Move up HTTP 200');
  } else {
    checkStatus(response, 422);
    assert.match(receipt.staleBody, /agent-goal\/stale/);
    const alert = panel(a).getByRole('alert');
    await alert.waitFor();
    assert.match(await alert.innerText(), /That goal moved since it was shown\. Check its position and retry/);
    receipt.alert = await alert.innerText();
    await visible(a, [finale, opening, bridge]);
    const same = await active(a);
    assert.deepEqual(same, advanced, 'the refusal must preserve every projected goal');
    receipt.states.afterStaleClick = ranks(same);
    await panel(a).screenshot({path: join(evidence, 'stale-move-refused.png')});
    console.log('candidate refused the stale click and preserved all goals', JSON.stringify(ids(same)));

    await a.reload();
    const live = a.getByRole('button', {name: /^Live/});
    if (await live.isVisible()) await live.click();
    await visible(a, [finale, opening, bridge]);
    const retryResponse = nextPost(a);
    await moveUp(a, bridge, 3);
    const retry = await retryResponse;
    checkStatus(retry, 200);
    const retryFields = transitTopLevel(retry.request().postData());
    assert.deepEqual([retryFields.id, retryFields['expected-order'], retryFields.order], ['bridge', 3, 2]);
    receipt.requests.push({test: 'refresh and move one position', ...retryFields});
    await visible(a, [finale, bridge, opening]);
    const retried = await active(a);
    assert.deepEqual(ids(retried), ['finale', 'bridge', 'opening']);
    receipt.states.afterRetry = ranks(retried);
    console.log('candidate refresh retry moved bridge 3→2');

    await visible(b, [finale, bridge, opening]);
    await card(b, finale).getByRole('button', {name: 'Edit Goal 1, Set', exact: true}).click();
    const editor = panel(b).getByRole('form', {name: 'Edit goal'});
    await editor.getByLabel('Goal text').fill(edited);
    const save = editor.getByRole('button', {name: 'Save goal'});
    await save.waitFor();
    console.log('candidate prepared the unrelated edit in the second window');

    gate = await pauseOneMove(a);
    await moveUp(a, bridge, 2);
    const fresh = await gate.body;
    const began = Date.now();
    assert.deepEqual([fresh.id, fresh['expected-order'], fresh.order], ['bridge', 2, 1]);
    receipt.requests.push({test: 'fresh move while an unrelated goal changes', ...fresh});

    const editedResponse = nextPost(b);
    await save.press('Enter');
    checkStatus(await editedResponse, 200);
    const editedGoals = await active(b);
    assert.deepEqual(ids(editedGoals), ['finale', 'bridge', 'opening']);
    assert.equal(editedGoals[0].text, edited);
    assert.equal(editedGoals[1].revision, retried[1].revision);
    receipt.states.afterUnrelatedEdit = ranks(editedGoals);
    receipt.freshHoldMs = Date.now() - began;

    const freshResponse = nextPost(a);
    gate.release();
    checkStatus(await freshResponse, 200);
    await gate.done;
    gate = undefined;
    await visible(a, [bridge, edited, opening]);
    const final = await active(a);
    assert.deepEqual(ids(final), ['bridge', 'finale', 'opening']);
    assert.equal(final[1].text, edited);
    receipt.states.afterFreshMove = ranks(final);
    await panel(a).screenshot({path: join(evidence, 'fresh-move-after-other-edit.png')});
    console.log('candidate accepted fresh 2→1 after unrelated text edit');
  }
  assert.deepEqual(failure, [], 'no page exceptions');
  receipt.finalBrowserOrder = await panel(a).locator('li.agent-goal .agent-goal-text').allTextContents();
  receipt.requests = receipt.requests.map(({test, op, id, order, 'expected-order': expectedOrder, 'expected-revision': expectedRevision}) => ({
    test, op, id, order, 'expected-order': expectedOrder, 'expected-revision': expectedRevision,
  }));
  await writeFile(join(evidence, 'browser.json'), JSON.stringify(receipt, null, 2) + '\n');
} finally {
  if (gate) gate.release();
  await browser.close();
}
