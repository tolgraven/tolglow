import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {setTimeout as pause} from 'node:timers/promises';
const require = createRequire(join(process.cwd(), 'package.json'));
const {chromium} = require('playwright-core');
const transit = require('transit-js');

const [lane, control, output] = process.argv.slice(2);
assert.ok(lane === 'candidate' || lane === 'baseline', 'Pass candidate or baseline.');
const fixed = lane === 'candidate';
const origin = 'http://127.0.0.1:' + (await readFile(join(control, 'port'), 'utf8')).trim();
const competitor = await readFile(join(control, 'competing.edn'), 'utf8');
const blank = '{:version 1 :id :empty-stem-test :revision 1 :sources {"qa-inactive-input" {:kind :audio :range [0.0 1.0]}} :destinations {:inactive {:knob-id "competing-knob" :range [0.0 1.0] :base 0.0 :combine :max}} :routes [{:id :inactive :source "qa-inactive-input" :destination :inactive}]}';
const reader = transit.reader('json');
const key = transit.keyword;
const decode = request => reader.read(request.postData());
const get = (body, field) => body.get(key(field));
const report = {lane, chromiumErrors: [], pageRequests: [], races: [], normal: []};
const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium', args: ['--disable-dev-shm-usage', '--hide-scrollbars']});
const page = await browser.newPage({viewport: {width: 1440, height: 1080}});
const card = page.getByRole('article', {name: 'Stem guitar'});
const panel = page.locator('.stem-panel');
const patchbay = page.locator('.patchbay-panel');
let activeRace;
let authority;

const endpoint = (name) => new URL('/api/patch' + name, origin).href;
const post = async (op, body) => {
  const response = await page.request.post(endpoint(op), {data: {...authority, ...body}, headers: {Accept: 'application/json'}});
  assert.equal(response.status(), 200, await response.text());
  const ack = await response.json();
  assert.equal(ack.status, 'accepted', JSON.stringify(ack));
};
const patch = async () => {
  const response = await page.request.get(endpoint(''), {headers: {Accept: 'application/json'}});
  assert.equal(response.status(), 200);
  return response.json();
};
const readShow = async () => {
  const response = await page.request.get(origin + '/api/state', {headers: {Accept: 'application/json'}});
  assert.equal(response.status(), 200);
  return response.json();
};
const poll = async (description, check, limit = 12000) => {
  const until = Date.now() + limit;
  do {
    const result = await check();
    if (result) return result;
    await pause(40);
  } while (Date.now() < until);
  throw new Error('Timed out waiting for ' + description);
};
const deferred = () => {
  let resolve, reject;
  const promise = new Promise((yes, no) => { resolve = yes; reject = no; });
  return {promise, resolve, reject};
};
const actions = [
  {id: 'cue', button: 'Drive with level', label: 'Level → Breathe · level', sourceText: ':cue-id :breathe', notice: 'Saved the guitar level route to breathe · level.'},
  {id: 'knob', button: 'Turn knob with level', label: 'Level → knob Stem level', sourceText: ':knob-id "stem-level-knob"', notice: 'Saved the guitar level route to knob Stem level.'},
];
const buttonFor = action => card.getByRole('button', {name: action.button, exact: true});
const routeLine = text => card.locator('.stem-route').getByText(text, {exact: true});
const choose = async action => {
  if (action.id === 'cue') {
    await card.getByRole('combobox', {name: 'guitar cue'}).selectOption('breathe');
    await card.getByRole('combobox', {name: 'guitar parameter'}).selectOption('level');
  } else {
    await card.getByRole('combobox', {name: 'guitar knob'}).selectOption({label: 'Stem level'});
  }
};
const resetPatch = async () => {
  await post('/enabled', {'enabled?': false});
  const nextRevision = 1 + ((await patch()).spec?.revision ?? 0);
  await post('/save', {source: blank.replace(':revision 1 ', `:revision ${nextRevision} `)});
  await card.getByText('Not routed yet.', {exact: true}).waitFor();
  assert.equal((await patch())['enabled?'], false);
};

page.on('pageerror', error => report.chromiumErrors.push(error.message));
page.on('request', request => {
  const path = new URL(request.url()).pathname;
  if (request.method() !== 'POST' || !['/api/patch/save', '/api/patch/enabled'].includes(path)) return;
  const body = decode(request);
  report.pageRequests.push({path, enableInSave: get(body, 'enable?') ?? null, enabled: get(body, 'enabled?') ?? null});
});
await page.route('**/*', route => new URL(route.request().url()).origin === origin ? route.fallback() : route.abort());
await page.route('**/api/patch/save', async route => {
  const race = activeRace;
  if (!race || race.claimed) return route.continue();
  race.claimed = true;
  try {
    const body = decode(route.request());
    const payload = get(body, 'source');
    assert.ok(payload.includes(race.action.sourceText), 'Studio built the intended graph');
    assert.equal(get(body, 'runtime-id'), authority['runtime-id']);
    assert.equal(get(body, 'expected-epoch'), authority['expected-epoch']);
    assert.equal(get(body, 'enable?') === true, fixed);
    const response = await route.fetch();
    assert.equal(response.status(), 200, await response.text());
    race.saved.resolve();
    await race.release.promise;
    await route.fulfill({response});
  } catch (error) {
    race.saved.reject(error);
    report.chromiumErrors.push(error.message);
    await route.abort().catch(() => {});
  }
});

try {
  await page.goto(origin + '/connections', {waitUntil: 'domcontentloaded'});
  await card.waitFor({timeout: 25000});
  const show = await readShow();
  authority = {'runtime-id': show['runtime-id'], 'expected-epoch': show.epoch};
  assert.equal(typeof authority['runtime-id'], 'string', JSON.stringify(Object.keys(show)));
  assert.equal(typeof authority['expected-epoch'], 'number');
  await poll('synthetic guitar level in Studio', () => card.getByRole('meter', {name: 'guitar level'}).evaluate(meter => meter.value > 0));
  for (const action of actions) {
    await resetPatch();
    await choose(action);
    const offset = report.pageRequests.length;
    const race = {action, saved: deferred(), release: deferred()};
    activeRace = race;
    try {
      await buttonFor(action).click();
      await Promise.race([race.saved.promise, pause(12000).then(() => {throw new Error('No captured patch save');})]);
      const committed = await patch();
      assert.ok(committed.source.includes(action.sourceText), committed.source);
      assert.equal(committed['enabled?'], fixed);
      await post('/enabled', {'enabled?': false});
      await post('/save', {source: competitor});
      const competing = await patch();
      assert.equal(competing['enabled?'], false);
      assert.ok(competing.source.includes(':id :competing-stem-route'));
      race.release.resolve();
      await poll('the Stems control to complete', () => buttonFor(action).isEnabled());
      const final = await patch();
      assert.ok(final.source.includes(':id :competing-stem-route'));
      assert.equal(final['enabled?'], !fixed);
      const requests = report.pageRequests.slice(offset);
      assert.deepEqual(requests.map(request => request.path), fixed ? ['/api/patch/save'] : ['/api/patch/save', '/api/patch/enabled']);
      await routeLine('Level → knob Competing knob').waitFor();
      report.races.push({control: action.button, initialRouteEnabledBeforeReply: committed['enabled?'], competitorEnabledAfterReply: final['enabled?'], requests});
      if (action.id === 'knob') {
        await card.screenshot({path: join(output, 'competing-route.png')});
        await patchbay.getByRole('button', {name: 'Refresh sources'}).click();
        await patchbay.getByText(fixed ? 'Routing off' : 'Routing on', {exact: true}).waitFor();
        await patchbay.locator('.panel-top').screenshot({path: join(output, 'competing-route-status.png')});
      }

    } finally {
      race.release.resolve();
      activeRace = undefined;
    }
  }

  if (fixed) {
    for (const action of actions) {
      await resetPatch();
      await choose(action);
      if (action.id === 'knob') await panel.screenshot({path: join(output, '01-stems-chosen.png')});
      const offset = report.pageRequests.length;
      await buttonFor(action).click();
      await poll('the normal Stems control to complete', () => buttonFor(action).isEnabled());
      await routeLine(action.label).waitFor();
      await panel.getByRole('status').filter({hasText: action.notice}).waitFor();
      const result = await patch();
      assert.equal(result['enabled?'], true);
      assert.ok(result.source.includes(action.sourceText));
      const requests = report.pageRequests.slice(offset);
      assert.deepEqual(requests, [{path: '/api/patch/save', enableInSave: true, enabled: null}]);
      report.normal.push({control: action.button, routingEnabled: true, requests});
      if (action.id === 'knob') {
        await panel.screenshot({path: join(output, '02-stems-routed.png')});
        await patchbay.getByText('Routing on', {exact: true}).waitFor();
        await patchbay.locator('.panel-top').screenshot({path: join(output, '03-patchbay-on.png')});
      }
    }
  }
  assert.deepEqual(report.chromiumErrors, []);
  console.log(JSON.stringify(report, null, 2));
} finally {
  await writeFile(join(output, 'report.json'), JSON.stringify(report, null, 2));
  await browser.close();
}
