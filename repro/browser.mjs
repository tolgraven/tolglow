import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {existsSync, mkdirSync, readFileSync, renameSync, statSync, writeFileSync} from 'node:fs';
import {createRequire} from 'node:module';
import {join, resolve} from 'node:path';
import {setTimeout as wait} from 'node:timers/promises';

const require = createRequire(resolve('package.json'));
const {chromium} = require('playwright-core');
const [origin, controls, output] = process.argv.slice(2);
mkdirSync(output, {recursive: true});
const archive = process.env.TOLGLOW_QA_ASSET_ARCHIVE || join(output, 'optimized-assets.tgz');
if (archive && !existsSync(archive)) {
  const generated = ['airplay.js', 'preview.js', 'preview-worker.js', 'compute/dispatcher.js', 'js/main.js', 'compute/runtime/transport.js']
    .map(path => 'resources/studio/' + path);
  execFileSync('tar', ['-czf', archive + '.tmp', ...generated]);
  assert.ok(statSync(archive + '.tmp').size < 5 * 1024 * 1024);
  writeFileSync(archive + '.sha256', execFileSync('sha256sum', generated));
  renameSync(archive + '.tmp', archive);
}
const results = {};
const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium', args: ['--no-sandbox', '--enable-unsafe-swiftshader']});
const check = async (label, assertion) => {const result = await assertion(); results[label] = result ?? true; console.log('ok', label);};

async function action(name, input = '') {
  writeFileSync(join(controls, name), input);
  for (let i = 0; i < 200; i++) {
    const response = join(controls, name + '.json');
    if (existsSync(response)) {
      try { return JSON.parse(readFileSync(response, 'utf8')); } catch {}
    }
    await wait(100);
  }
  throw new Error('Show did not complete ' + name);
}

async function open(width, height, touch = false) {
  const page = await browser.newPage({viewport: {width, height}, hasTouch: touch, isMobile: touch});
  page.setDefaultTimeout(25000);
  const errors = [];
  const requests = [];
  const queryFrames = [];
  page.on('request', request => requests.push([request.method(), new URL(request.url()).pathname]));
  const commandBodies = [];
  const received = [];
  let session;
  page.on('request', request => {
    if (request.method() === 'POST' && new URL(request.url()).pathname === '/api/command') {
      commandBodies.push(request.postData());
    }
  });
  page.on('websocket', socket => {
    const url = new URL(socket.url());
    if (url.pathname !== '/api/state/stream') return;
    session = url.searchParams.get('session');
    socket.on('framesent', ({payload}) => {
      if (typeof payload === 'string' && payload.includes('~:queries')) queryFrames.push(payload);
    });
    socket.on('framereceived', ({payload}) => {
      if (typeof payload === 'string') received.push(payload);
    });
  });
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  const region = page.getByRole('region', {name: 'Signal recording', exact: true});
  await region.getByRole('button', {name: 'Signal recording', exact: true}).click();
  return {page, region, errors, requests, queryFrames, received, commandBodies, session};
}

async function status(region, text) {
  await region.getByRole('status').filter({hasText: text}).waitFor();
  return region.getByRole('status').innerText();
}

async function inspect(region, open = true) {
  if (open) await region.getByRole('button', {name: 'Saved recordings', exact: true}).click();
  await region.getByLabel('Track', {exact: true}).selectOption('control/repl/ember/level@capture-proof');
  await region.getByRole('button', {name: 'Inspect track', exact: true}).click();
  await region.getByRole('table').waitFor();
}

try {
  const desktop = await open(1280, 1000);
  const {page, region} = desktop;
  const observer = await open(1280, 850);
  const statusQuery = 'run-signals/status';
  const hasLease = tab => tab.queryFrames.at(-1)?.includes(statusQuery);
  const until = async predicate => {
    for (let i = 0; i < 80; i++) {
      if (predicate()) return;
      await wait(100);
    }
    assert.ok(predicate(), 'Expected a changed websocket query set');
  };
  await until(() => hasLease(desktop) && hasLease(observer));
  await wait(2000);
  await check('Idle Perform windows make zero signal requests', () => {
    const idle = [...desktop.requests, ...observer.requests].filter(([, path]) => path.startsWith('/api/run-signals'));
    assert.deepEqual(idle, []);
    return {getCount: 0, websocketLeases: 2};
  });
  const scrollOff = async tab => {
    await tab.region.evaluate(element => {
      window.scrollBy(0, Math.ceil(element.getBoundingClientRect().bottom + 8));
    });
    await tab.page.waitForFunction(() => document.querySelector('.run-signal-panel').getBoundingClientRect().bottom < 0);
    return tab.region.evaluate(element => ({
      panelBottom: element.getBoundingClientRect().bottom,
      viewportHeight: window.innerHeight,
      documentVisible: !document.hidden
    }));
  };
  const cue = id => page.locator(`button[data-cue-id="${id}"]`).first();
  await page.getByRole('button', {name: 'Toggle', exact: true}).click();
  await region.getByLabel('Cue', {exact: true}).selectOption('ember');
  const audioEvents = region.getByRole('checkbox', {name: 'Audio events', exact: true});
  await audioEvents.click();
  await audioEvents.and(page.locator('input:not(:checked)')).waitFor();
  await region.getByRole('button', {name: 'Arm next launch', exact: true}).click();
  await check('Armed for Ember', () => status(region, 'Armed for the next launch of Ember'));
  await check('A second window receives the armed status', () => status(observer.region, 'Another window armed capture for Ember'));
  await check('The host rejects a stale epoch without altering the arm', async () => {
    const response = await page.evaluate(async () => {
      const identity = await (await fetch('/api/identity')).json();
      return (await fetch('/api/run-signals/arm', {method: 'POST', headers: {'Content-Type': 'application/json'},
        body: JSON.stringify({...identity, epoch: identity.epoch - 1, 'cue-id': 'sage', 'session-id': 'stale', sources: ['port']})})).status;
    });
    assert.equal(response, 409);
    await status(observer.region, 'Another window armed capture for Ember');
    return {status: response};
  });
  await region.screenshot({path: join(output, 'armed-desktop.png')});
  await cue('sage').click();
  await cue('sage').waitFor();
  await check('Sage leaves Ember armed', () => status(region, 'Armed for the next launch of Ember'));
  const ownerPanel = region.getByRole('button', {name: 'Signal recording', exact: true});
  await ownerPanel.click();
  await check('A collapsed recording panel can scroll fully offscreen without losing status demand', async () => {
    const geometry = await scrollOff(desktop);
    assert.ok(geometry.documentVisible);
    assert.ok(hasLease(desktop));
    assert.equal(await ownerPanel.getAttribute('aria-expanded'), 'false');
    return geometry;
  });
  const replacement = await action('replace-arm', desktop.session);
  await until(() => desktop.received.some(frame => frame.includes(replacement['new-id'])));
  await wait(300);
  await cue('ember').click();
  await check('The ordinary pad sends the new REPL token with the panel collapsed and offscreen', async () => {
    const geometry = await region.evaluate(element => element.getBoundingClientRect().bottom);
    assert.ok(geometry < 0, 'Pad click brought recording panel into view: ' + geometry);
    const payload = desktop.commandBodies.at(-1);
    assert.ok(payload.includes('signal-capture-id') && payload.includes(replacement['new-id']));
    assert.ok(!payload.includes(replacement['old-id']));
    return {panelBottom: geometry, receivedReplacement: true, launchCarriedReplacement: true};
  });
  await ownerPanel.click();
  await check('Ordinary Ember pad starts capture', () => status(region, 'Recording Ember through the end of its run'));
  const moves = await action('move');
  await action('end');
  await check('Waited for the release tail', () => status(region, 'Ready to save · studio-signal-proof.2'));
  assert.ok(moves['instance-id']);
  const listRequests = tab => tab.requests.filter(([method, path]) => method === 'GET' && path === '/api/run-signals/recordings').length;
  async function openEmptyInspector(tab) {
    const initialList = tab.page.waitForResponse(response => new URL(response.url()).pathname === '/api/run-signals/recordings');
    await tab.region.getByRole('button', {name: 'Saved recordings', exact: true}).click();
    const initial = await initialList;
    assert.equal(initial.status(), 200);
    await initial.finished();
    await tab.region.getByText('No saved signal recordings.', {exact: true}).waitFor();
    assert.equal(listRequests(tab), 1);
  }
  await openEmptyInspector(desktop);
  await openEmptyInspector(observer);
  const observerPanel = observer.region.getByRole('button', {name: 'Signal recording', exact: true});
  const observerGeometry = await scrollOff(observer);
  await observer.page.screenshot({path: join(output, 'inspector-offscreen.png')});
  assert.ok(observerGeometry.documentVisible && hasLease(observer));
  assert.equal(await observerPanel.getAttribute('aria-expanded'), 'true');
  await wait(350);
  await region.getByRole('button', {name: 'Save recording', exact: true}).click();
  await check('Saved on the second Run Take', () => status(region, 'Saved to studio-signal-proof.2'));
  await check('A second window receives the save', () => status(observer.region, 'Saved to studio-signal-proof.2'));
  const savedOption = tab => tab.region.getByLabel('Recording', {exact: true})
    .locator('option', {hasText: 'studio-signal-proof.2'});
  await check('Save while the second expanded inspector is out of the viewport', async () => {
    await savedOption(desktop).waitFor({state: 'attached'});
    await wait(600);
    const offscreenReads = listRequests(observer) - 1;
    const geometryAfterSave = await observer.region.evaluate(element => element.getBoundingClientRect().bottom);
    assert.ok(geometryAfterSave < 0);
    assert.equal(listRequests(desktop), 2);
    assert.equal(offscreenReads, Number(process.env.TOL1055_OFFSCREEN_READS || '0'));
    return {...observerGeometry, panelBottomAfterSave: geometryAfterSave,
      visibleReadsOnSave: 1, offscreenReadsOnSave: offscreenReads, statusLease: hasLease(observer)};
  });
  await check('The second inspector is current after scrolling back', async () => {
    const readsBeforeReturn = listRequests(observer);
    await observer.region.evaluate(element => element.scrollIntoView({block: 'center'}));
    await savedOption(observer).waitFor({state: 'attached'});
    assert.equal(listRequests(observer), 2);
    await observer.region.screenshot({path: join(output, 'inspector-visible-again.png')});
    return {readsOnReturn: listRequests(observer) - readsBeforeReturn,
      totalReads: listRequests(observer), savedTake: await savedOption(observer).innerText()};
  });
  await inspect(region, false);
  const receipt = await action('inspect');
  const [recording] = receipt.recordings;
  assert.equal(receipt.recordings.length, 1);
  assert.equal(recording['attached-to']['instance-id'], moves['instance-id']);
  assert.equal(recording['attached-to']['take-id'], 'studio-signal-proof.2');
  assert.equal(recording['frames-dropped'], 0);
  assert.ok(recording.tracks.some(track => track.id === 'audio/rms' && track.rows >= 2));
  assert.ok(recording.tracks.some(track => track.id === 'control/repl/ember/level@capture-proof' && track.rows === 3));
  assert.ok(receipt['distinct-dmx-packets'] >= 4);
  await check('Studio preview and REPL inspect the same recording', async () => ({...receipt, table: await region.getByRole('table').innerText()}));
  await region.screenshot({path: join(output, 'saved-desktop.png')});
  assert.deepEqual(desktop.errors, []);

  await check('A detached Perform window loads the saved list in its own viewport', async () => {
    const source = await open(1280, 1000);
    const opened = source.page.waitForEvent('popup');
    await source.page.getByRole('button', {name: 'Open Perform in its own window', exact: true}).click();
    const popup = await opened;
    const region = popup.getByRole('region', {name: 'Signal recording', exact: true});
    await region.getByRole('button', {name: 'Signal recording', exact: true}).click();
    await region.getByRole('button', {name: 'Saved recordings', exact: true}).click();
    const option = savedOption({region});
    await option.waitFor({state: 'attached'});
    const savedTake = await option.innerText();
    await popup.close();
    await source.page.close();
    return {savedTake};
  });

  const phone = await open(390, 844, true);
  await inspect(phone.region);
  const tablet = await open(820, 1180, true);
  await inspect(tablet.region);
  for (const [label, {page, region, errors}] of [['phone', phone], ['tablet', tablet]]) {
    await check(`${label} inspection fits without horizontal scrolling`, async () => {
      const pageOverflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
      const panelOverflow = await region.evaluate(element => element.scrollWidth - element.clientWidth);
      assert.equal(pageOverflow, 0);
      assert.equal(panelOverflow, 0);
      assert.deepEqual(errors, []);
      return {pageOverflow, panelOverflow};
    });
    await region.screenshot({path: join(output, `saved-${label}.png`)});
    await page.close();
  }

  await check('A restored show clears the prior epoch’s saved status in both windows', async () => {
    const result = await action('restore');
    assert.ok(result.epoch > result['old-epoch']);
    for (const tab of [desktop, observer]) {
      await tab.region.getByRole('status').waitFor({state: 'detached'});
      await tab.region.getByRole('button', {name: 'Arm next launch', exact: true}).waitFor();
    }
    return result;
  });
  await action('pause');
  await page.locator('#launch-grid').selectOption('bar');
  await region.getByRole('button', {name: 'Arm next launch', exact: true}).click();
  await status(region, 'Armed for the next launch of Ember');
  await cue('ember').click();
  await check('Quantized capture waits for its ordinary launch', () => status(region, 'Ember is queued'));
  await page.getByRole('button', {name: 'Cancel queued Ember'}).click();
  await check('Cancel a queued cue and show the capture failure', () => status(region, 'The queued cue launch was cancelled'));
  await status(observer.region, 'The queued cue launch was cancelled');
  await region.screenshot({path: join(output, 'cancelled-desktop.png')});
  await check('Leaving Perform releases the second window’s query', async () => {
    const previous = observer.queryFrames.length;
    await observer.page.getByText('Connections', {exact: true}).first().click();
    await until(() => observer.queryFrames.length > previous && !hasLease(observer));
    assert.ok(hasLease(desktop));
    assert.deepEqual(observer.errors, []);
    return {disposed: true, remainingLease: true};
  });
  assert.deepEqual(desktop.errors, []);
  await check('Status never uses a GET on either window', () => {
    const polled = [...desktop.requests, ...observer.requests].filter(([method, path]) => method === 'GET' && path === '/api/run-signals');
    assert.deepEqual(polled, []);
    return {getCount: 0};
  });
  results.result = 'pass';
} catch (error) {
  results.result = 'fail';
  results.error = String(error.stack || error);
  console.error(error);
  const pages = browser.contexts().flatMap(context => context.pages());
  if (pages.length) {
    results.body = (await pages[0].locator('body').innerText()).slice(0, 3500);
    results.panel = await pages[0].locator('.run-signal-panel').first().ariaSnapshot().catch(() => null);
    await pages[0].screenshot({path: join(output, 'failure.png')}).catch(() => null);
  }
  process.exitCode = 1;
} finally {
  writeFileSync(join(controls, 'stop'), '');
  try {
    await browser.close();
    results['Browser shutdown'] = 'complete';
  } catch (error) {
    results.result = 'fail';
    results.shutdownError = String(error.stack || error);
    console.error(error);
    process.exitCode = 1;
  }
  writeFileSync(join(output, 'browser-report.json'), JSON.stringify(results, null, 2));
}
