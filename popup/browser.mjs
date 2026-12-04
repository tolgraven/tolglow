import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {existsSync, readFileSync, renameSync, writeFileSync} from 'node:fs';
import {createRequire} from 'node:module';
import {join, resolve} from 'node:path';
import {setTimeout as wait} from 'node:timers/promises';

const require = createRequire(resolve('package.json'));
const {chromium} = require('playwright-core');
const [origin, controls, output] = process.argv.slice(2);
const assets = ['airplay.js', 'preview.js', 'preview-worker.js', 'compute/dispatcher.js', 'js/main.js', 'compute/runtime/transport.js']
  .map(path => 'resources/studio/' + path);
const archive = join(output, 'optimized-assets.tgz');
if (!existsSync(archive)) {
  execFileSync('tar', ['-czf', archive, ...assets]);
  writeFileSync(archive + '.sha256', execFileSync('sha256sum', assets));
}
const results = {
  visibility: 'Chromium drove the real popup, socket and show. Document hidden inputs were simulated because headless Chromium keeps both windows visible.'
};
const browser = await chromium.launch({executablePath:process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args:['--no-sandbox','--enable-unsafe-swiftshader']});

async function until(test, label) {
  for (let count = 0; count < 90; count++) {
    if (await test()) return;
    await wait(100);
  }
  throw new Error(label);
}

async function action(name, input = '') {
  const staged = join(controls, name + '.pending');
  writeFileSync(staged, input);
  renameSync(staged, join(controls, name));
  let response;
  await until(() => {
    const path = join(controls, name + '.json');
    if (!existsSync(path)) return false;
    try { response = JSON.parse(readFileSync(path)); return true; } catch { return false; }
  }, 'Show action failed: ' + name);
  return response;
}

async function setHidden(page, hidden) {
  await page.evaluate(hidden => {
    if (hidden) Object.defineProperty(document, 'hidden', {configurable:true, get:() => true});
    else delete document.hidden;
    document.dispatchEvent(new Event('visibilitychange'));
  }, hidden);
}

async function check(name, run) {
  results[name] = await run() ?? true;
  console.log('ok', name);
}

try {
  const page = await browser.newPage({viewport:{width:1280,height:1000}});
  page.setDefaultTimeout(11000);
  const queries = [];
  const messages = [];
  const requests = [];
  const commands = [];
  let session;
  page.context().on('request', request => {
    const path = new URL(request.url()).pathname;
    requests.push([request.method(), path]);
    if (request.method() === 'POST' && path === '/api/command') commands.push(request.postData());
  });
  page.on('websocket', socket => {
    const url = new URL(socket.url());
    if (url.pathname !== '/api/state/stream') return;
    session = url.searchParams.get('session');
    socket.on('framesent', ({payload}) => {
      if (typeof payload === 'string' && payload.includes('~:queries')) queries.push(payload);
    });
    socket.on('framereceived', ({payload}) => {
      if (typeof payload === 'string') messages.push(payload);
    });
  });

  await page.goto(origin + '/perform');
  function runPanel(tab) { return tab.getByRole('region', {name:'Signal recording', exact:true}); }
  function status(panel, text) { return panel.getByRole('status').filter({hasText:text}); }
  const main = runPanel(page);
  await page.getByRole('button', {name:'Toggle', exact:true}).click();
  await main.getByRole('button', {name:'Signal recording', exact:true}).click();
  await main.getByLabel('Cue', {exact:true}).selectOption('ember');
  await main.getByRole('button', {name:'Arm next launch', exact:true}).click();
  await status(main, 'Armed for the next launch of Ember').waitFor();

  const opening = page.waitForEvent('popup');
  await page.getByRole('button', {name:'Open Perform in its own window', exact:true}).click();
  const popup = await opening;
  popup.setDefaultTimeout(11000);
  const panel = runPanel(popup);
  await panel.getByRole('button', {name:'Signal recording', exact:true}).click();
  await status(panel, 'Armed for the next launch of Ember').waitFor();
  await panel.getByRole('button', {name:'Saved recordings', exact:true}).click();
  const hasLease = () => queries.at(-1)?.includes('run-signals/status');
  const otherQueries = ['timeline/view', 'visualization/cue-pads', 'studio/observation-demand'];
  const hasUnrelated = () => otherQueries.some(query => queries.at(-1)?.includes(query));
  const listRequests = () => requests.filter(([method,path]) => method === 'GET' && path === '/api/run-signals/recordings').length;
  const statusGets = () => requests.filter(([method,path]) => method === 'GET' && path === '/api/run-signals').length;
  await until(() => listRequests() === 1 && hasLease() && hasUnrelated(), 'Expected initial status, unrelated demand and list read');
  await panel.getByText('No saved signal recordings.', {exact:true}).waitFor();
  const visibility = await popup.locator('.run-signal-inspector').evaluate(el => {
    const rect = el.getBoundingClientRect();
    return {hidden:document.hidden, top:rect.top, bottom:rect.bottom, height:innerHeight};
  });
  assert.equal(visibility.hidden, false);
  assert.ok(visibility.bottom > 0 && visibility.top < visibility.height);

  await check('Hiding the opener keeps status and suspends unrelated query demand', async () => {
    const before = queries.at(-1);
    await setHidden(page, true);
    await until(() => hasLease() && !hasUnrelated(), 'Expected targeted popup status demand');
    return {before, after:queries.at(-1), popup:visibility};
  });

  await check('The ordinary popup pad picks up the replacement JVM arm', async () => {
    const arm = await action('replace-arm', session);
    await until(() => messages.some(payload => payload.includes(arm['new-id'])), 'Popup did not receive the replacement arm');
    await wait(250);
    await popup.locator('button[data-cue-id=ember]').first().click();
    await status(panel, 'Recording Ember').waitFor();
    assert.ok(commands.at(-1)?.includes('signal-capture-id'));
    assert.ok(commands.at(-1)?.includes(arm['new-id']));
    assert.ok(!commands.at(-1)?.includes(arm['old-id']));
    return {receivedReplacement:true, launchCarriedReplacement:true};
  });

  await action('move');
  await action('end');
  await status(panel, 'Ready to save').waitFor();
  await check('The visible popup receives save status and refreshes once with the opener hidden', async () => {
    const finishing = page.context().waitForEvent('response', {predicate: response => new URL(response.url()).pathname === '/api/run-signals/finish'});
    await panel.getByRole('button', {name:'Save recording', exact:true}).click();
    const finish = await finishing;
    assert.equal(finish.status(), 200);
    const finishBody = await finish.text();
    console.log('finish response', finishBody.slice(0, 3500));
    await status(panel, 'Saved to studio-signal-proof.1').waitFor();
    const saved = await action('inspect');
    console.log('owner inspect', JSON.stringify(saved));
    assert.equal(saved.recordings.length, 1);
    await panel.getByLabel('Recording', {exact:true}).locator('option', {hasText:'studio-signal-proof.1'}).waitFor({state:'attached'});
    assert.equal(listRequests(), 2);
    assert.ok(hasLease() && !hasUnrelated());
    await panel.screenshot({path:join(output, 'saved-in-visible-popup.png')});
    return {httpStatus:finish.status(), savedRecordings:saved.recordings.length, popupStatus:await panel.getByRole('status').innerText(), listReadsOnSave:1};
  });

  await check('The detached Room leases pixels only while the canvas is in view', async () => {
    const canvas = popup.locator('#preview');
    await popup.bringToFront();
    await popup.setViewportSize({width:1180, height:680});
    const geometry = () => canvas.evaluate(el => {
      const {top, bottom} = el.getBoundingClientRect();
      const host = el.ownerDocument.defaultView;
      return {top, bottom, height:host.innerHeight, scrollY:host.scrollY,
        visibleDocument:!el.ownerDocument.hidden, active:el.tolglowPreview?.getTelemetry().visible};
    });
    const hasPixels = () => queries.at(-1)?.includes('room/pixels');
    const scrollTop = () => popup.evaluate(() => window.scrollTo({top:0, behavior:'instant'}));
    const waitOffscreen = async () => {
      let sample;
      await until(async () => {
        sample = await geometry();
        return sample.scrollY === 0 && sample.top >= sample.height && sample.visibleDocument && sample.active === false && !hasPixels();
      }, 'The detached Room held the pixel stream below the viewport');
      return sample;
    };
    assert.equal(await page.evaluate(() => document.hidden), true);
    await scrollTop();
    const initialOffscreen = await waitOffscreen();
    await canvas.scrollIntoViewIfNeeded();
    await until(() => hasPixels(), 'The visible detached Room did not retain its pixel stream');
    assert.ok(!hasUnrelated());
    const visible = await geometry();
    assert.ok(visible.top < visible.height && visible.bottom > 0 && visible.active);
    const showing = queries.at(-1);
    await setHidden(popup, true);
    await until(() => !hasPixels(), 'A hidden Room retained its pixel stream');
    const hidden = queries.at(-1);
    await setHidden(popup, false);
    await until(() => hasPixels(), 'The visible Room did not reacquire its pixel stream');
    await scrollTop();
    const scrolledOffscreen = await waitOffscreen();
    const released = queries.at(-1);
    await canvas.scrollIntoViewIfNeeded();
    await until(() => hasPixels(), 'Scrolling back did not reacquire the pixel stream');
    await canvas.screenshot({path:join(output, 'room-in-detached-perform.png')});
    const resumed = queries.at(-1);
    await panel.scrollIntoViewIfNeeded();
    return {initialOffscreen,visible,scrolledOffscreen,showing,hidden,released,resumed};
  });

  await check('Hiding or closing the detached view withdraws its demand', async () => {
    const beforeHide = queries.length;
    await setHidden(popup, true);
    await until(() => queries.length > beforeHide && !hasLease(), 'Expected no status demand while both documents are hidden');
    const bothHidden = queries.at(-1);
    assert.ok(!hasUnrelated());
    await setHidden(popup, false);
    await until(() => hasLease() && !hasUnrelated(), 'Expected popup status to resume without opener queries');
    const popupVisibleAgain = queries.at(-1);
    const beforeClose = queries.length;
    await popup.close();
    await until(() => queries.length > beforeClose && !hasLease(), 'Expected closed popup to release status');
    const popupClosed = queries.at(-1);
    assert.ok(!popupClosed.includes('room/pixels'));
    await setHidden(page, false);
    await until(() => hasLease() && hasUnrelated(), 'Expected visible docked Perform queries to resume');
    return {bothHidden, popupVisibleAgain, popupClosed, openerVisible:queries.at(-1)};
  });

  await check('Status uses the shared socket without HTTP polling', () => {
    assert.equal(statusGets(), 0);
    return {statusGets:statusGets()};
  });
  results.result = 'pass';
} catch (error) {
  results.result = 'fail';
  results.error = String(error.stack || error);
  console.error(error);
  process.exitCode = 1;
} finally {
  writeFileSync(join(controls, 'stop'), '');
  await browser.close();
  writeFileSync(join(output, 'browser-report.json'), JSON.stringify(results, null, 2));
}
