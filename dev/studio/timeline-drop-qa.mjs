// Browser check for dragging cues onto the musical timeline against tolglow.qa.timeline.
//
//   lein run -m tolglow.qa.timeline 4191 target/drop-qa/control
//   CHROMIUM_PATH=... node dev/studio/timeline-drop-qa.mjs http://127.0.0.1:4191 target/drop-qa/out
//
// Uses the production Studio build. It drags a cue pad ahead of now and checks
// that the show scheduled it there, drags one behind now and checks that
// nothing was posted, moves the scheduled event by dragging and with
// Alt+ArrowRight, then drags it off the timeline and checks it was cancelled.
// Writes stills of each drag in progress and report.json.
import assert from 'node:assert/strict';
import {mkdirSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin = 'http://127.0.0.1:4191', output = 'target/drop-qa/out'] = process.argv.slice(2);
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
mkdirSync(output, {recursive: true});
const report = {origin, startedAt: new Date().toISOString(), checks: {}};
const pass = (name, detail = true) => { report.checks[name] = detail; console.log('ok', name); };
const sleep = ms => new Promise(done => setTimeout(done, ms));

const browser = await chromium.launch({executablePath, headless: true, args: ['--hide-scrollbars']});
const page = await browser.newPage({viewport: {width: 1440, height: 1000}, deviceScaleFactor: 2});
const problems = [];
page.on('pageerror', error => problems.push(error.message));
page.on('console', message => { if (message.type() === 'error') problems.push('console: ' + message.text()); });

const box = async locator => {
  const b = await locator.boundingBox();
  assert.ok(b, 'element has a box');
  return {...b, cx: b.x + b.width / 2, cy: b.y + b.height / 2};
};

// Press at `from`, travel to `to` in small steps, run `during` with the drag
// held, then release.
async function drag(from, to, during) {
  await page.mouse.move(from.x, from.y);
  await page.mouse.down();
  const steps = 16;
  for (let i = 1; i <= steps; i++) {
    await page.mouse.move(from.x + (to.x - from.x) * i / steps, from.y + (to.y - from.y) * i / steps);
    await sleep(15);
  }
  await sleep(120);
  const result = during ? await during() : null;
  await page.mouse.up();
  return result;
}

const dragState = () => page.evaluate(() => {
  const ghost = document.querySelector('.timeline-drag-ghost');
  const marker = document.querySelector('.timeline-drop-marker');
  return {ghost: ghost && {state: ghost.dataset.state, text: ghost.textContent},
          marker: marker && {state: marker.dataset.state, width: marker.getBoundingClientRect().width},
          dragging: document.querySelector('.timeline-lanes')?.classList.contains('dragging')};
});

try {
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  await page.locator('#timeline-panel .timeline-lane[data-lane=events] .timeline-lane-body').waitFor({timeout: 60000});
  const cell = page.locator('.cue-cell:not(.empty)').first();
  await cell.waitFor({timeout: 60000});
  await page.waitForFunction(() => !document.querySelector('.cue-cell:not(.empty)')?.disabled, null, {timeout: 60000});
  const cueName = (await cell.locator('.cue-name').textContent()).trim();
  const lane = page.locator('#timeline-panel .timeline-lane[data-lane=events] .timeline-lane-body');
  const lanes = await box(lane);
  const centre = lanes.x + lanes.width / 2;
  const scheduled = () => page.locator(`#timeline-panel .timeline-event[data-state=pending][aria-label^="${cueName},"]`);
  const before = await scheduled().count();

  // 1. Ahead of now: the show schedules it where the marker was.
  const pad = await box(cell);
  const ahead = {x: centre + lanes.width * 0.3, y: lanes.cy};
  const seen = await drag({x: pad.cx, y: pad.cy}, ahead, async () => {
    await page.screenshot({path: join(output, 'drag-ahead.png')});
    return dragState();
  });
  assert.equal(seen.ghost?.state, 'future', 'the ghost reads a future drop');
  assert.match(seen.ghost.text, new RegExp(cueName));
  assert.match(seen.ghost.text, /bar \d+ · beat \d+ · in /);
  assert.equal(seen.marker?.state, 'future');
  assert.ok(seen.dragging, 'the lanes show the drop area');
  await scheduled().nth(before).waitFor({timeout: 5000});
  const event = scheduled().nth(before);
  const eventId = await event.getAttribute('data-event-id');
  const placed = await event.getAttribute('aria-label');
  pass('drop-ahead-schedules', {cueName, ghost: seen.ghost.text, eventId, placed});
  assert.equal(await page.locator('.timeline-drag-ghost').count(), 0, 'the ghost goes away on release');

  // 2. Behind now: refused, nothing posted.
  const behind = {x: centre - lanes.width * 0.25, y: lanes.cy};
  const refused = await drag({x: pad.cx, y: pad.cy}, behind, async () => {
    await page.screenshot({path: join(output, 'drag-past.png')});
    return dragState();
  });
  assert.equal(refused.ghost?.state, 'past');
  assert.match(refused.ghost.text, /Past: drop ahead of now/);
  assert.equal(refused.marker?.state, 'past');
  await sleep(1500);
  assert.equal(await scheduled().count(), before + 1, 'a drop behind now posts nothing');
  pass('drop-behind-refused', refused.ghost.text);

  // 3. Drag the scheduled event further along.
  const mine = page.locator(`#timeline-panel .timeline-event[data-event-id="${eventId}"][data-state=pending]`);
  const at = await box(mine);
  await drag({x: at.x + 20, y: at.cy}, {x: at.x + 20 + lanes.width * 0.08, y: at.cy});
  await page.waitForFunction(([id, label]) => {
    const el = document.querySelector(`#timeline-panel .timeline-event[data-event-id="${id}"][data-state=pending]`);
    return el && el.getAttribute('aria-label') !== label;
  }, [eventId, placed], {timeout: 5000});
  const moved = await mine.getAttribute('aria-label');
  pass('drag-moves-event', {from: placed, to: moved});
  assert.equal(await page.locator('#timeline-panel .timeline-detail').count(), 0, 'a drag does not also select the event');

  // 4. Alt+ArrowRight nudges it by one snap step.
  await mine.focus();
  await page.keyboard.press('Alt+ArrowRight');
  await page.waitForFunction(([id, label]) => {
    const el = document.querySelector(`#timeline-panel .timeline-event[data-event-id="${id}"][data-state=pending]`);
    return el && el.getAttribute('aria-label') !== label;
  }, [eventId, moved], {timeout: 5000});
  const nudged = await mine.getAttribute('aria-label');
  pass('alt-arrow-nudges', {from: moved, to: nudged});

  // 5. Drag it off the timeline to cancel.
  const now = await box(mine);
  const off = await drag({x: now.x + 20, y: now.cy}, {x: now.x + 20, y: lanes.y - 160}, async () => {
    await page.screenshot({path: join(output, 'drag-cancel.png')});
    return dragState();
  });
  assert.equal(off.ghost?.state, 'cancel');
  await page.waitForFunction(id => !document.querySelector(`#timeline-panel .timeline-event[data-event-id="${id}"][data-state=pending]`),
                             eventId, {timeout: 5000});
  pass('drag-off-cancels', off.ghost.text);

  // 6. A plain click on a pad still launches it (no drag).
  const running = await cell.getAttribute('aria-pressed');
  await cell.click();
  await page.waitForFunction(was => document.querySelector('.cue-cell:not(.empty)')?.getAttribute('aria-pressed') !== was,
                             running, {timeout: 5000});
  await cell.click();
  pass('click-still-launches');

  await page.locator('#timeline-panel').screenshot({path: join(output, 'timeline.png')});
  assert.deepEqual(problems, [], 'no page errors');
  report.ok = true;
} catch (error) {
  report.ok = false;
  report.error = String(error.stack || error);
  report.problems = problems;
  await page.screenshot({path: join(output, 'failure.png')}).catch(() => {});
  console.error(error);
  process.exitCode = 1;
} finally {
  writeFileSync(join(output, 'report.json'), JSON.stringify(report, null, 2));
  await browser.close();
}
