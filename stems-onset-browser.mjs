import assert from 'node:assert/strict';
import {existsSync} from 'node:fs';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join} from 'node:path';
import {setTimeout as pause} from 'node:timers/promises';

const require = createRequire(join(process.cwd(), 'package.json'));
const {chromium} = require('playwright-core');
const transit = require('transit-js');
const [control, output, mode = 'candidate'] = process.argv.slice(2);
assert.ok(control && output, 'Pass the fixture control directory and output directory');
await mkdir(output, {recursive: true});

const origin = 'http://127.0.0.1:' + (await readFile(join(control, 'port'), 'utf8')).trim();
const catalogPath = '/api/event-subscribers';
const catalogUrl = origin + catalogPath;
const reader = transit.reader('json');
const key = transit.keyword;
const get = (map, name) => map?.get(key(name));
const decode = raw => reader.read(raw);
const subscriberId = key('routing/stem-kick');
const sentinelId = key('routing/parallel-flash');
const rows = catalog => get(catalog, 'subscribers');
const route = (catalog, id = subscriberId) => rows(catalog).find(row => transit.equals(get(row, 'id'), id));
const destination = row => String(get(get(get(row, 'actions')?.[0], 'select'), 'ids')?.[0] ?? '').replace(/^:/, '');
const summary = catalog => ({kick: destination(route(catalog)) || null, flash: destination(route(catalog, sentinelId)) || null});
const panel = page => page.locator('.stem-panel');
const card = page => page.getByRole('article', {name: 'Stem kick', exact: true});
const row = (page, cue) => card(page).getByText('Onset → launch ' + cue, {exact: true});
const remove = page => card(page).getByRole('button', {name: 'Remove routing/stem-kick', exact: true});
const deferred = () => {
  let resolve;
  const promise = new Promise(done => { resolve = done; });
  return {promise, resolve};
};
const waitFor = async (description, predicate, timeout = 18000) => {
  const deadline = Date.now() + timeout;
  while (Date.now() < deadline) {
    const result = await predicate();
    if (result) return result;
    await pause(40);
  }
  throw new Error('Timed out waiting for ' + description);
};

const command = async name => {
  const reply = join(control, name + '.json');
  await writeFile(join(control, name), '');
  await waitFor('owner receipt ' + name, () => existsSync(reply));
  return JSON.parse(await readFile(reply, 'utf8'));
};

const fetchCatalog = async context => {
  const response = await context.request.get(catalogUrl, {headers: {Accept: 'application/transit+json'}});
  assert.equal(response.status(), 200);
  return decode(await response.text());
};

const open = page => page.goto(origin + '/connections', {waitUntil: 'domcontentloaded'});
const capturePanel = async (page, filename) => {
  await panel(page).scrollIntoViewIfNeeded();
  await panel(page).screenshot({path: join(output, filename), animations: 'disabled'});
};

const captureRemove = async page => {
  const pending = page.waitForResponse(response => new URL(response.url()).pathname === catalogPath &&
    response.request().method() === 'POST');
  await remove(page).click();
  const result = await pending;
  return {http: result.status(), request: decode(result.request().postData()), reply: decode(await result.text())};
};

const recordedRemoval = (result, expected, epoch) => ({
  httpStatus: result.http,
  ownerStatus: String(get(result.reply, 'status')),
  message: get(result.reply, 'message') ?? null,
  target: String(get(result.request, 'id')),
  exactExpectedDefinition: transit.equals(get(result.request, 'expected-subscriber'), expected),
  submittedEpoch: get(result.request, 'expected-epoch'),
  expectedEpoch: epoch,
});

const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH ?? '/usr/bin/chromium',
  args: ['--disable-dev-shm-usage', '--hide-scrollbars'],
});
const context = await browser.newContext({viewport: {width: 1240, height: 920}});
const report = {mode, pageErrors: [], passed: false};
const interceptState = async page => {
  let holding = false;
  const deferredMessages = [];
  await page.routeWebSocket(url => url.pathname === '/api/state/stream', socket => {
    const server = socket.connectToServer();
    server.onMessage(message => {
      if (holding) deferredMessages.push(() => socket.send(message));
      else socket.send(message);
    });
  });
  return {
    hold: () => { holding = true; },
    release: () => {
      holding = false;
      const count = deferredMessages.length;
      for (const send of deferredMessages.splice(0)) send();
      return count;
    },
  };
};
const watchedPage = async () => {
  const page = await context.newPage();
  page.on('pageerror', error => report.pageErrors.push(error.message));
  return page;
};
let page;
const releaseOld = deferred();

try {
  page = await watchedPage();
  const stateGate = await interceptState(page);
  let initialStemsGets = 0;
  page.on('request', request => {
    if (new URL(request.url()).pathname === catalogPath && request.method() === 'GET') initialStemsGets++;
  });
  const emberCatalog = await fetchCatalog(context);
  const displayedEmber = route(emberCatalog);
  assert.deepEqual(summary(emberCatalog), {kick: 'ember', flash: 'flash'});
  await open(page);
  await row(page, 'Ember').waitFor();
  await capturePanel(page, '01-displayed-ember.png');

  stateGate.hold();
  const edited = await command('edit-ice');
  assert.equal(edited.show, 'show-a');
  assert.equal(edited.routes['routing/stem-kick'], 'ice');
  assert.equal(await row(page, 'Ember').count(), 1, 'the mounted row still shows the pre-edit definition');
  const staleRemoval = await captureRemove(page);
  report.sameShow = recordedRemoval(staleRemoval, displayedEmber, edited.epoch);

  if (mode === 'baseline') {
    stateGate.release();
    assert.equal(report.sameShow.ownerStatus, ':accepted');
    assert.equal(report.sameShow.exactExpectedDefinition, false);
    assert.deepEqual(summary(await fetchCatalog(context)), {kick: null, flash: 'flash'});
    report.passed = true;
  } else {
    assert.equal(report.sameShow.ownerStatus, ':rejected');
    assert.equal(report.sameShow.exactExpectedDefinition, true);
    assert.equal(report.sameShow.submittedEpoch, edited.epoch);
    assert.equal(initialStemsGets, 0, 'the Stems panel reads its catalog from the state stream');
    assert.deepEqual(summary(await fetchCatalog(context)), {kick: 'ice', flash: 'flash'});
    const refusal = panel(page).getByRole('alert');
    await refusal.waitFor();
    report.sameShow.visibleRefusal = await refusal.innerText();
    assert.match(report.sameShow.visibleRefusal, /changed|current|reopen|refused/i);
    await capturePanel(page, '02-refused-stale-remove.png');
    report.sameShow.withheldStateFrames = stateGate.release();
    assert.ok(report.sameShow.withheldStateFrames > 0, 'a real owner frame was held behind the stale row');
    await row(page, 'Ice').waitFor();
    await page.close();

    const seeded = await command('reset-ember');
    assert.equal(seeded.routes['routing/stem-kick'], 'ember');

    page = await watchedPage();
    const held = deferred(), delivered = deferred();
    const deliveredCues = [];
    let intercept = true;
    await page.route('**' + catalogPath, async request => {
      if (request.request().method() !== 'GET') {
        await request.continue();
        return;
      }
      const reply = await request.fetch();
      const cue = destination(route(decode(await reply.text())));
      const delay = intercept;
      intercept = false;
      if (delay) {
        held.resolve(cue);
        await releaseOld.promise;
      }
      await request.fulfill({response: reply});
      deliveredCues.push(cue);
      if (delay) delivered.resolve(cue);
    });

    await open(page);
    await row(page, 'Ember').waitFor();
    assert.equal(intercept, true, 'opening Stems did not request the legacy catalog');
    await page.locator('a[data-view="debug"]').click();
    assert.equal(await Promise.race([held.promise, pause(18000, 'timeout')]), 'ember',
                 'outstanding Debug GET is a real show-A Ember catalog');
    await page.locator('a[data-view="connections"]').click();
    await row(page, 'Ember').waitFor();
    const imported = await command('import-show-b');
    assert.equal(imported.show, 'show-b');
    assert.ok(imported.epoch > seeded.epoch);
    assert.equal(imported.routes['routing/stem-kick'], 'ice');
    report.importedOwner = imported;
    const capture = await command('restart-audio');
    assert.equal(capture.show, 'show-b');
    assert.deepEqual(capture.audio, {state: 'running', stems: ['kick']});
    assert.ok(capture.packets > 0, 'the fixture records output in its memory sink');
    report.restartedCapture = capture.audio;
    await row(page, 'Ice').waitFor();
    assert.deepEqual(deliveredCues, [], 'the show-B Ice row arrived on the state stream while A’s GET was held');
    await page.evaluate(() => {
      const element = document.querySelector('.stem-panel');
      window.onsetRouteAudit = [];
      const record = () => window.onsetRouteAudit.push([...element.querySelectorAll('.stem-route span')].map(node => node.textContent));
      window.onsetRouteObserver = new MutationObserver(record);
      window.onsetRouteObserver.observe(element, {childList: true, subtree: true, characterData: true});
      record();
    });
    releaseOld.resolve();
    assert.equal(await Promise.race([delivered.promise, pause(18000, 'timeout')]), 'ember');
    await page.waitForFunction(() => document.querySelector('.stem-panel')?.innerText.includes('Onset → launch Ice'));
    await pause(250);
    const paints = await page.evaluate(() => {
      window.onsetRouteObserver.disconnect();
      const recorded = window.onsetRouteAudit;
      delete window.onsetRouteObserver;
      delete window.onsetRouteAudit;
      return recorded;
    });
    assert.deepEqual(deliveredCues, ['ember'], 'the only GET was the outstanding Debug catalog');
    assert.ok(paints.every(lines => lines.includes('Onset → launch Ice') && !lines.includes('Onset → launch Ember')),
              JSON.stringify(paints));
    const currentCatalog = await fetchCatalog(context);
    assert.deepEqual(summary(currentCatalog), {kick: 'ice', flash: 'flash'});
    report.showImport = {
      from: {show: seeded.show, epoch: seeded.epoch},
      to: {show: imported.show, epoch: imported.epoch},
      oldCatalogClient: 'Studio Debug',
      catalogGetDeliveries: deliveredCues,
      stemsRequestedCatalogGet: false,
      freshRowArrivedBeforeOldReply: true,
      ignoredOldReply: true,
      routes: summary(currentCatalog),
      memoryPackets: imported.packets,
    };
    await capturePanel(page, '03-current-show-ice.png');

    const currentRemoval = await captureRemove(page);
    report.normal = recordedRemoval(currentRemoval, route(currentCatalog), imported.epoch);
    assert.equal(report.normal.ownerStatus, ':accepted');
    assert.equal(report.normal.exactExpectedDefinition, true);
    assert.equal(report.normal.submittedEpoch, imported.epoch);
    await panel(page).getByRole('status').filter({hasText: /removed/i}).waitFor();
    await row(page, 'Ice').waitFor({state: 'detached'});
    await row(page, 'Flash').waitFor();
    assert.deepEqual(summary(await fetchCatalog(context)), {kick: null, flash: 'flash'});
    report.normal.remaining = {kick: null, flash: 'flash'};
    await capturePanel(page, '04-removed-ice-kept-flash.png');
    assert.deepEqual(report.pageErrors, []);
    report.passed = true;
  }
} catch (error) {
  report.failure = String(error.message);
  if (page && !page.isClosed()) {
    report.visiblePanel = await panel(page).innerText({timeout: 3000}).catch(() => null);
    await panel(page).scrollIntoViewIfNeeded({timeout: 3000}).catch(() => {});
    await page.screenshot({path: join(output, 'failure.png')}).catch(() => {});
  }
  throw error;
} finally {
  releaseOld.resolve();
  await writeFile(join(output, 'report.json'), JSON.stringify(report, null, 2) + '\n');
  await browser.close();
}
