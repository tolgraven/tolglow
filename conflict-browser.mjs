import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {createRequire} from 'node:module';
import {join} from 'node:path';
import {writeFile} from 'node:fs/promises';

const require = createRequire(import.meta.url);
const {chromium} = require('playwright-core');
const [origin, control, output] = process.argv.slice(2);
const clipFrames = process.env.TOLGLOW_510_FRAMES;
const feedbackText = 'A parameter changed after this edit was recorded. History kept the current value.';
const revisions = Object.fromEntries(['TOLGLOW_510_SOURCE_SHA', 'TOLGLOW_510_AFTERGLOW_SHA', 'TOLGLOW_510_COMPILED_SHA']
  .map(key => [key, process.env[key]]));
assert(Object.values(revisions).every(value => /^[a-f0-9]{40}$/.test(value)));
const bundleHash = '29465f3b2e65f3eec2434e061e4fc59f4b11b5736a1e8a03e30acb1a12e9940d';
const browser = await chromium.launch({executablePath:'/usr/bin/chromium', args:['--no-sandbox', '--enable-unsafe-swiftshader']});
const pageErrors = [];

async function qa(path) {
  const response = await fetch(`${control}/${path}`);
  assert.equal(response.status, 200, await response.clone().text());
  return response.json();
}

function committed(trace) {
  return [trace.cursor, trace.position, trace.nodes, trace.levels, trace.instances, trace.emitted, trace.output.changes];
}

async function captured() {
  const deadline = Date.now() + 15000;
  do {
    const trace = await qa('state');
    const [ember, ice] = trace.output.changes.at(-1)?.dimmers ?? [];
    if (ember === 112 && ice === 59) return trace;
    await new Promise(resolve => setTimeout(resolve, 50));
  } while (Date.now() < deadline);
  throw Error('Expected captured dimmers [112, 59]');
}

async function open(page) {
  page.on('pageerror', error => pageErrors.push(error.message));
  page.setDefaultTimeout(20000);
  const loaded = page.waitForResponse(response => new URL(response.url()).pathname === '/studio/js/main.js');
  await page.goto(`${origin}/perform`, {waitUntil:'domcontentloaded'});
  assert.equal(createHash('sha256').update(await (await loaded).body()).digest('hex'), bundleHash);
  await page.locator('#connection-dot.connected').waitFor({state:'attached'});
  await page.getByRole('button', {name:'Open operator history'}).click();
  await page.locator('[data-history-node="1"][aria-current="true"]').waitFor();
}

function commandResponse(response) {
  return response.request().method() === 'POST' && new URL(response.url()).pathname === '/api/command';
}

function assertWireReceipt(status, wire) {
  assert.equal(status, 422);
  assert.match(wire, /"(?:~:)?history-conflict"/);
  assert(wire.includes(feedbackText), wire);
  const id = wire.match(/[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}/)?.[0];
  assert(id, wire);
  return {status, code:'history-conflict', message:feedbackText, id};
}

async function readFeedback(page) {
  const feedback = page.locator('.operator-history-feedback[data-error="true"]');
  await feedback.waitFor();
  assert.equal(await feedback.textContent(), feedbackText);
}

try {
  await qa('launch-ice');
  await qa('auto-ice');
  await qa('launch-ember');
  const edited = await qa('edit-ember');
  assert.equal(edited.device.released.ack.status, 'accepted');
  assert.equal(edited.nodes.length, 2);
  assert.equal(edited.nodes[1].actor, 'Push 2');
  await qa('auto-ember');
  const before = await captured();
  assert.deepEqual(before.nodes, edited.nodes);
  assert.deepEqual(before.levels, [0.44, 0.23]);

  const repl = await qa('repl-conflict');
  assert.deepEqual(repl, {status:'rejected', code:'history-conflict', message:feedbackText});
  assert.deepEqual(committed(await qa('state')), committed(before));

  const page = await browser.newPage({viewport:{width:1160, height:760}});
  await open(page);
  const response = page.waitForResponse(commandResponse);
  await page.getByRole('button', {name:'Undo', exact:true}).click();
  const received = await response;
  const http = assertWireReceipt(received.status(), await received.text());
  await readFeedback(page);
  assert.deepEqual(committed(await qa('state')), committed(before));
  await page.close();

  const streamPage = await browser.newPage({viewport:{width:1160, height:760}});
  const frames = [];
  streamPage.on('websocket', socket => {
    if (new URL(socket.url()).pathname === '/api/state/stream') socket.on('framereceived', frame => frames.push(String(frame.payload)));
  });
  await open(streamPage);
  const cdp = clipFrames && await streamPage.context().newCDPSession(streamPage);
  const clipWrites = [];
  if (cdp) {
    cdp.on('Page.screencastFrame', ({data, sessionId}) => {
      void cdp.send('Page.screencastFrameAck', {sessionId}).catch(() => {});
      const file = String(clipWrites.length + 1).padStart(4, '0') + '.jpg';
      clipWrites.push(writeFile(join(clipFrames, file), Buffer.from(data, 'base64')));
    });
    await cdp.send('Page.startScreencast', {format:'jpeg', quality:87, maxWidth:1160, maxHeight:760});
    await streamPage.waitForTimeout(800);
  }
  let releaseResponse;
  const deferHttp = new Promise(resolve => { releaseResponse = resolve; });
  let observeHttp;
  let upstreamFailure;
  const receivedServerResponse = new Promise((resolve, reject) => {
    observeHttp = resolve;
    upstreamFailure = reject;
  });
  let deliveredToBrowser = false;
  await streamPage.route('**/api/command', async route => {
    try {
      const upstream = await route.fetch({timeout:15000});
      observeHttp({status:upstream.status(), text:await upstream.text()});
      await deferHttp;
      await route.fulfill({response:upstream});
      deliveredToBrowser = true;
    } catch (error) {
      upstreamFailure(error);
      throw error;
    }
  });
  try {
    await streamPage.getByRole('button', {name:'Undo', exact:true}).click();
    const outcome = await receivedServerResponse;
    const queuedHttp = assertWireReceipt(outcome.status, outcome.text);
    assert.notEqual(queuedHttp.id, http.id);
    await readFeedback(streamPage);
    assert.equal(deliveredToBrowser, false);
    await streamPage.screenshot({path:join(output, 'studio-history-conflict.png')});
    if (cdp) {
      await streamPage.waitForTimeout(850);
      await cdp.send('Page.stopScreencast');
      await Promise.all(clipWrites);
      assert(clipWrites.length >= 5, 'Expected live Studio frames around the Undo press');
    }
    const update = frames.find(frame => frame.includes(queuedHttp.id) && frame.includes(feedbackText));
    assert(update && update.includes('history-conflict'), `Expected the matching typed outcome across ${frames.length} WebSocket frames`);
    const after = await qa('state');
    assert.deepEqual(committed(after), committed(before));
    assert(after.output.packets > before.output.packets);
    assert.deepEqual(pageErrors, []);
    await writeFile(join(output, 'receipt.json'), JSON.stringify({
      revisions, chromium:await browser.version(), bundleHash, repl, http,
      websocket:{id:queuedHttp.id, code:'history-conflict', feedback:feedbackText, arrivedBeforeHttp:true},
      cursor:after.cursor, position:after.position, nodes:after.nodes,
      values:{ember:after.levels[0], ice:after.levels[1]}, dimmers:after.output.changes.at(-1).dimmers,
      capturedPacketsDuringRejections:after.output.packets - before.output.packets, pageErrors,
    }, null, 2) + '\n');
    console.log('REPL, HTTP and WebSocket preserved the same show values and history.');
  } finally {
    releaseResponse();
    await streamPage.unrouteAll({behavior:'wait'});
  }
} finally {
  await browser.close();
}
