import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile, readdir, unlink, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join} from 'node:path';
const require = createRequire(import.meta.url);
const {chromium} = require('playwright-core');
const [origin, control, output, frames] = process.argv.slice(2);
const optimizedAsset = '/studio/js/main.js';
const hash = data => createHash('sha256').update(data).digest('hex');
const sourceRevisions = {
  tolglow: process.env.TOLGLOW_510_SOURCE_SHA,
  afterglow: process.env.TOLGLOW_510_AFTERGLOW_SHA,
  compiledStudio: process.env.TOLGLOW_510_COMPILED_SHA,
};
assert.ok(Object.values(sourceRevisions).every(sha => /^[a-f0-9]{40}$/.test(sha)));
const optimizedAssetSha256 = hash(await readFile(join(process.cwd(), 'resources', optimizedAsset)));
const browser = await chromium.launch({
  executablePath: '/usr/bin/chromium',
  args: ['--no-sandbox', '--enable-unsafe-swiftshader'],
});
const viewport = {width: 1240, height: 820};
const page = await browser.newPage({viewport});
const peer = await browser.newPage({viewport});
const errors = [];
const timeline = [];
const post = [];
const stream = [];
let frame = 0;
let filming = false;
let movieStarted;
let lastFrameTime = 0;
const frameWrites = [];
const cdp = await page.context().newCDPSession(page);
cdp.on('Page.screencastFrame', ({data, sessionId}) => {
  void cdp.send('Page.screencastFrameAck', {sessionId}).catch(() => {});
  const now = Date.now();
  if (!filming || now - lastFrameTime < 100) return;
  lastFrameTime = now;
  const filename = String(++frame).padStart(4, '0') + '.jpg';
  frameWrites.push(writeFile(join(frames, filename), Buffer.from(data, 'base64')).catch(error => error));
});
for (const [name, tab] of [['desktop', page], ['observer', peer]]) {
  tab.setDefaultTimeout(20000);
  tab.on('pageerror', error => errors.push({tab: name, message: error.message}));
}
page.on('request', request => {
  if (request.method() === 'POST' && new URL(request.url()).pathname === '/api/command') {
    post.push({body:request.postData(), contentType:request.headers()['content-type']});
  }
});
page.on('websocket', socket => stream.push(socket.url()));

const delay = ms => new Promise(resolve => setTimeout(resolve, ms));
async function until(predicate, label) {
  const end = Date.now() + 20000;
  do {
    const value = await predicate();
    if (value) return value;
    await delay(50);
  } while (Date.now() < end);
  throw Error('Timed out waiting for ' + label);
}
async function qa(path = 'state') {
  const res = await fetch(control + '/' + path);
  assert.equal(res.status, 200, await res.clone().text());
  return res.json();
}
async function state(tab = page) {
  const res = await tab.request.get(origin + '/api/state');
  assert.equal(res.status(), 200);
  return res.json();
}
const record = (step, details = {}) => {
  timeline.push({step, seconds: movieStarted ? Math.round((Date.now() - movieStarted) / 100) / 10 : null, ...details});
  console.log(JSON.stringify(timeline.at(-1)));
};
const screenshot = (filename, tab = page) => tab.screenshot({path: join(output, filename), timeout: 25000});
const row = (id, tab = page) => tab.locator('[data-history-node="' + id + '"]');
const undo = page.getByRole('button', {name:'Undo', exact:true});
const redo = page.getByRole('button', {name:'Redo', exact:true});
const apply = page.getByRole('button', {name:'Apply to show', exact:true});
async function open(tab) {
  await tab.goto(origin + '/perform', {waitUntil:'domcontentloaded'});
  await tab.locator('#connection-dot.connected').waitFor({state:'attached'});
  await tab.getByRole('button', {name:'Open operator history'}).click();
  await tab.getByRole('dialog', {name:'Operator history'}).waitFor();
}
async function current(id, tab = page) {
  await row(id, tab).and(tab.locator('[aria-current="true"]')).waitFor();
  const projection = await state(tab);
  assert.equal(projection['operator-history']['current-id'], id);
}
async function turn(path, cursor) {
  const response = await qa(path);
  const {device, output, ...show} = response;
  assert.equal(response.cursor, cursor, JSON.stringify({show, device}));
  assert.equal(device.released.ack.status, 'accepted', JSON.stringify(device));
  return response;
}
function dimmers(t) { return t.output.changes.at(-1)?.dimmers; }
async function capturedAt(levels, cursor, knownDimmers) {
  const trace = await until(async () => {
    const t = await qa();
    return t.cursor === cursor && levels.every((level, i) => level === t.levels[i])
      && (!knownDimmers || knownDimmers.every((value, i) => value === dimmers(t)?.[i])) && t;
  }, 'committed levels and captured output at cursor ' + cursor);
  return trace;
}
async function capturedChange(previous, cursor) {
  return until(async () => {
    const t = await qa();
    return t.cursor === cursor && dimmers(t)?.some((d, i) => d !== dimmers(previous)?.[i]) && t;
  }, 'a new captured dimmer value at cursor ' + cursor);
}
function tokens(tab = page) {
  return tab.locator('[data-history-node]').evaluateAll(elements => elements.map(el => Number(el.dataset.historyNode)));
}
const focused = () => page.evaluate(() => Number(document.activeElement.dataset.historyNode));
async function assertPreviewNoOutput(target) {
  const before = await qa();
  const sent = post.length;
  await target();
  await page.getByRole('heading', {name:'Preview · level'}).waitFor();
  const after = await until(async () => {
    const t = await qa();
    return t.output.packets >= before.output.packets + 20 && t;
  }, '20 more output packets');
  assert.deepEqual([after.cursor, after.levels, after.emitted, after.output.changes],
                   [before.cursor, before.levels, before.emitted, before.output.changes]);
  assert.equal(post.length, sent);
  return {cursor: before.cursor, levels: before.levels, dimmers: dimmers(before),
          unchangedPackets: after.output.packets - before.output.packets, commands: post.length - sent};
}

try {
  for (const file of await readdir(frames)) {
    if (/^\d+\.jpg$/.test(file)) await unlink(join(frames, file));
  }
  const loadedAsset = page.waitForResponse(response =>
    response.request().resourceType() === 'script' && new URL(response.url()).pathname === optimizedAsset,
  );
  const [asset] = await Promise.all([loadedAsset, open(page), open(peer)]);
  assert.equal(asset.status(), 200);
  assert.equal(hash(await asset.body()), optimizedAssetSha256);
  await page.getByText('No operator history recorded.').waitFor();
  assert.equal(stream.filter(url => url.includes('/api/state')).length, 1);
  await page.bringToFront();
  filming = true;
  movieStarted = Date.now();
  await cdp.send('Page.startScreencast', {format:'jpeg', quality:82, maxWidth:1240, maxHeight:820});
  await delay(530);

  const launch = await qa('launch-ember');
  assert.equal(launch.levels[0], 0.5);
  const initial = await until(async () => {
    const t = await qa();
    return t.levels[0] === launch.levels[0] && dimmers(t)?.[0] > 0 && t;
  }, 'live Ember dimmer');
  const detents = await qa('first-detents');
  assert(detents.levels[0] > initial.levels[0]);
  assert(!detents.nodes.some(n => n['parent-id'] != null));
  await row(0).getByText('History start').waitFor();
  assert.deepEqual(await tokens(), [0]);
  record('Five captured MIDI detents changed the live level during touch', {
    initial:initial.levels[0], sampled:detents.levels[0], committedEdits:0,
  });
  await delay(520);
  await qa('release');
  await Promise.all([current(1), current(1, peer)]);
  const first = await capturedChange(initial, 1);
  assert.equal(first.nodes.length, 2);
  assert.deepEqual(first.nodes[1], {
    id: 1, 'parent-id': 0, sequence: 1, actor: 'Push 2', parameter: 'level',
    before: initial.levels[0], after: detents.levels[0],
    'cue-id':'ember', 'cue-label':'Ember', 'effect-id':'ember', 'effect-label':'Ember',
  });
  record('Knob release grouped five samples into one Studio-visible edit', {node:first.nodes[1], dimmers:dimmers(first), observer:true});
  await screenshot('01-grouped-push-edit.png');
  await delay(880);

  await turn('second-turn', 2);
  await current(2);
  const second = await capturedChange(first, 2);
  assert(second.levels[0] > first.levels[0]);
  record('Second Push turn committed an independent edit', {node:second.nodes[2], dimmers:dimmers(second)});
  await delay(780);

  await undo.click();
  await Promise.all([current(1), current(1, peer)]);
  const undone = await capturedAt(first.levels, 1, dimmers(first));
  record('Undo restored the first turn', {cursor:undone.cursor, levels:undone.levels, dimmers:dimmers(undone), observer:true});
  await delay(820);

  await redo.click();
  await current(2);
  const redone = await capturedAt(second.levels, 2, dimmers(second));
  record('Redo restored the original second turn', {cursor:redone.cursor, levels:redone.levels, dimmers:dimmers(redone)});
  await delay(700);

  await undo.click();
  await current(1);
  await capturedAt(first.levels, 1, dimmers(first));
  await turn('fork-turn', 3);
  await Promise.all([current(3), current(3, peer)]);
  const fork = await capturedChange(first, 3);
  assert.equal(fork.nodes[2]['parent-id'], 1);
  assert.equal(fork.nodes[3]['parent-id'], 1);
  assert(fork.levels[0] < first.levels[0]);
  assert.equal(await row(2).getAttribute('data-state'), 'Alternate');
  assert.equal(await row(1).locator('.operator-history-fork').count(), 1);
  record('A new Push turn forked history and kept the original branch', {parents:fork.nodes.map(n => n['parent-id']), levels:fork.levels, dimmers:dimmers(fork)});
  await delay(800);

  await turn('ice-turn', 4);
  await current(4);
  const ice = await capturedChange(fork, 4);
  assert.equal(ice.nodes[4]['cue-id'], 'ice');
  assert.equal(ice.nodes[4]['parent-id'], 3);
  assert.equal(ice.nodes[4].before, 0.5);
  assert(ice.levels[1] > 0.5);
  await screenshot('02-branch-tree.png');
  const filter = page.getByRole('combobox', {name:'Filter history'});
  const iceCue = filter.locator('optgroup[label="Cues"] option').filter({hasText:'Ice'});
  await filter.selectOption(await iceCue.getAttribute('value'));
  await until(async () => (await tokens()).join(',') === '0,1,3,4', 'Ice cue filter with ancestor context');
  assert.match(await row(3).innerText(), /Context/);
  record('Cue filtering retained branch ancestors', {visible:await tokens()});
  await delay(780);
  await filter.selectOption('');
  await until(async () => (await tokens()).join(',') === '0,1,2,3,4', 'all edits');
  await row(4).focus();
  const nav = [];
  for (const [key, id] of [['Home',0],['ArrowDown',1],['ArrowRight',2],['ArrowLeft',1],['End',4],['ArrowUp',3],['ArrowUp',2]]) {
    await page.keyboard.press(key);
    assert.equal(await focused(), id, key);
    nav.push([key, id]);
  }
  const preview = await assertPreviewNoOutput(async () => {
    await page.keyboard.press('Enter');
    await row(2).and(page.locator('[aria-pressed=true]')).waitFor();
  });
  assert.equal(await row(4).getAttribute('aria-current'), 'true');
  const beforeAfter = await page.locator('.operator-history-values dd').allTextContents();
  assert.deepEqual(beforeAfter.map(Number), [second.nodes[2].before, second.nodes[2].after]);
  record('Keyboard selected a read-only alternate preview', {navigation:nav, beforeAfter, ...preview});
  await screenshot('03-alternate-preview.png');
  await delay(1300);

  await apply.click();
  await Promise.all([current(2), current(2, peer)]);
  const selected = await capturedChange(ice, 2);
  assert.deepEqual(selected.levels, [second.levels[0], ice.nodes[4].before]);
  assert.equal(dimmers(selected)[0], dimmers(second)[0]);
  assert(dimmers(selected)[1] < dimmers(ice)[1]);
  await page.getByText('History step applied.', {exact:true}).waitFor();
  record('Apply traversed both sides of the fork and committed captured output', {
    cursor:selected.cursor, levels:selected.levels, dimmers:dimmers(selected), observer:true,
  });
  await screenshot('04-alternate-applied.png');
  await delay(850);

  await undo.click();
  await current(1);
  const hint = page.getByText('Preview a child of the current step to choose a redo branch.', {exact:true});
  await hint.waitFor({state:'visible'});
  assert.equal(await redo.isDisabled(), true);
  await screenshot('06-redo-branch-hint.png');
  await delay(650);
  await row(3).click();
  await row(3).and(page.locator('[aria-pressed="true"]')).waitFor();
  await until(() => redo.isEnabled(), 'Redo for a selected child');
  await redo.click();
  await current(3);
  const branchRedo = await capturedAt([fork.levels[0], ice.nodes[4].before], 3);
  record('Redo at the fork required choosing a child', {hintAfterUndo:true, selected:3, dimmers:dimmers(branchRedo)});
  await delay(650);
  await page.keyboard.press('Escape');
  await page.getByRole('dialog', {name:'Operator history'}).waitFor({state:'hidden'});
  assert.equal(await page.evaluate(() => document.activeElement.id), 'open-operator-history');
  record('Escape closed the modal and restored launcher focus');
  await delay(480);

  const phone = await browser.newPage({viewport:{width:390,height:844}, deviceScaleFactor:1, isMobile:true, hasTouch:true});
  phone.on('pageerror', error => errors.push({tab:'390px', message:error.message}));
  try {
    await open(phone);
    await row(2, phone).tap();
    await phone.getByRole('heading', {name:'Preview · level'}).waitFor();
    const mobile = await phone.evaluate(() => {
      const dialog = document.querySelector('.operator-history');
      const scroll = dialog.querySelector('.operator-history-scroll');
      const details = dialog.querySelector('.operator-history-details');
      const rect = element => {
        const {x,y,width,height} = element.getBoundingClientRect();
        return {x,y,width,height};
      };
      return {
        viewport: [innerWidth, innerHeight],
        document: [document.documentElement.clientWidth, document.documentElement.scrollWidth],
        dialog: rect(dialog),
        widths: [dialog, scroll, details].map(element => [element.clientWidth, element.scrollWidth]),
        controls: Array.from(dialog.querySelectorAll('button, select')).map(rect),
      };
    });
    assert.deepEqual(mobile.viewport, [390, 844]);
    assert.deepEqual(mobile.document, [390, 390]);
    assert(mobile.widths.every(([client, scroll]) => client === scroll));
    assert(mobile.dialog.x >= 0 && mobile.dialog.x + mobile.dialog.width <= 390);
    assert(mobile.dialog.y >= 0 && mobile.dialog.y + mobile.dialog.height <= 844);
    assert(mobile.controls.every(({x,y,width,height}) => x >= 0 && x + width <= 390 && y >= 0 && y + height <= 844 && height >= 44));
    record('390px touch view kept the branch, preview and controls within the viewport', mobile);
    await screenshot('05-history-390px.png', phone);
    await phone.getByRole('button', {name:'Apply to show', exact:true}).tap();
    await current(2, phone);
    await phone.getByRole('button', {name:'Close operator history'}).tap();
    await phone.getByRole('dialog', {name:'Operator history'}).waitFor({state:'hidden'});
    record('390px touch applied the alternate branch and closed the modal');
  } finally {
    await phone.close();
  }

  await open(page);
  await page.bringToFront();
  await current(2);
  const beforeAuto = await qa();
  const unattended = await qa('auto-ice');
  assert.equal(unattended.ack.status, 'accepted');
  assert.deepEqual([unattended.cursor, unattended.position, unattended.nodes],
                   [beforeAuto.cursor, beforeAuto.position, beforeAuto.nodes]);
  assert.deepEqual(unattended.levels, [second.levels[0], 0.23]);
  const saved = await qa('save');
  assert.deepEqual([saved.cursor, saved.nodes, saved.levels], [unattended.cursor, unattended.nodes, unattended.levels]);
  record('Unattended Ice write changed output without recording a history node',
    {cursor:saved.cursor, position:saved.position, levels:saved.levels});

  const conflicting = await qa('auto-ember');
  assert.equal(conflicting.ack.status, 'accepted');
  assert.deepEqual([conflicting.cursor, conflicting.position, conflicting.nodes],
                   [saved.cursor, saved.position, saved.nodes]);
  await current(2);
  const refusalResponse = page.waitForResponse(response =>
    new URL(response.url()).pathname === '/api/command' && response.request().method() === 'POST');
  await undo.click();
  const refusal = await refusalResponse;
  const refusalBody = await refusal.text();
  assert.equal(refusal.status(), 422);
  assert.match(refusalBody, /"(?:~:)?history-conflict"/);
  const feedback = page.locator('.operator-history-feedback[data-error="true"]');
  await feedback.waitFor();
  assert.ok((await feedback.textContent()).trim());
  const afterRefusal = await qa();
  assert.deepEqual([afterRefusal.cursor, afterRefusal.position, afterRefusal.levels],
                   [conflicting.cursor, conflicting.position, conflicting.levels]);
  record('Undo refused a later same-target unattended write',
    {cursor:afterRefusal.cursor, levels:afterRefusal.levels, status:refusal.status(),
      code:'history-conflict', feedback:await feedback.textContent()});
  await screenshot('07-autonomous-write-conflict.png');

  const deviceBeforeRestore = await qa('device');
  assert(deviceBeforeRestore['led-replies'] > 0);
  assert.deepEqual(deviceBeforeRestore.errors, []);
  const restored = await qa('restore');
  assert.equal(restored.restore.status, 'accepted');
  assert.notDeepEqual(restored.identity, saved.identity);
  assert.deepEqual([restored.cursor, restored.position, restored.nodes, restored.levels],
                   [saved.cursor, saved.position, saved.nodes, saved.levels]);
  await open(page);
  await current(2);
  const restoredPreview = await assertPreviewNoOutput(async () => {
    await row(3).click();
    await row(3).and(page.locator('[aria-pressed=true]')).waitFor();
  });
  record('Reloaded show kept both branches and their read-only preview',
    {epoch:restored.identity[2], parents:restored.nodes.map(n => n['parent-id']), ...restoredPreview});
  await screenshot('08-reloaded-branch-preview.png');
  await delay(750);
  await apply.click();
  await current(3);
  const final = await capturedAt([fork.levels[0], 0.23], 3);
  assert.equal(final.nodes.length, 5);
  record('Applying a restored alternate branch preserved the unrelated unattended value',
    {cursor:final.cursor, position:final.position, levels:final.levels, dimmers:dimmers(final)});
  await screenshot('09-restored-branch-applied.png');
  const duplicate = await page.evaluate(async command => {
    const response = await fetch('/api/command', {
      method:'POST', headers:{'Content-Type':command.contentType}, body:command.body,
    });
    return {status:response.status, body:await response.json()};
  }, post.at(-1));
  const repeated = await qa();
  assert.equal(duplicate.status, 200);
  assert.equal(duplicate.body.status, 'accepted');
  assert.deepEqual([repeated.cursor, repeated.position, repeated.nodes, repeated.levels],
                   [final.cursor, final.position, final.nodes, final.levels]);
  record('Repeating the exact Studio command returned the original result',
    {cursor:repeated.cursor, position:repeated.position, status:duplicate.body.status});
  await delay(650);
  filming = false;
  await cdp.send('Page.stopScreencast');
  assert((await Promise.all(frameWrites)).every(result => result === undefined));
  assert(frame > 10, `Expected browser footage, got ${frame} frames`);

  const retiredDevice = await qa('device');
  assert(retiredDevice.errors.every(message => message === 'Device belongs to a previous show epoch'));
  assert.deepEqual(errors, []);
  assert.equal(post.length, 9);
  await writeFile(join(output, 'browser-receipt.json'), JSON.stringify({
    chrome: await browser.version(), timeline, movieStarted, browserErrors:errors, studioCommandPosts:post.length,
    sourceRevisions, optimizedAsset, optimizedAssetSha256, stateSocket: stream.map(url => new URL(url).pathname),
    transport:{midi:'simulated Push 2 with SysEx LED replies', dmx:'in-process capture sink'},
    deviceErrors:deviceBeforeRestore.errors, retiredDeviceErrors:retiredDevice.errors,
    ledReplies:deviceBeforeRestore['led-replies'], frameCount:frame, capturedOutput:(await qa()).output,
  }, null, 2) + '\n');
  console.log(JSON.stringify({passed:true, frameCount:frame, browserErrors:errors}));
} catch (error) {
  console.error(error);
  await screenshot('failure-last-screen.png').catch(() => {});
  process.exitCode = 1;
} finally {
  filming = false;
  await Promise.all(frameWrites);
  await browser.close();
}
