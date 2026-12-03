// Browser check for the musical timeline (#646) against tolglow.qa.timeline.
//
//   lein run -m tolglow.qa.timeline 4191 target/timeline-qa/control
//   CHROMIUM_PATH=... node dev/studio/timeline-browser-qa.mjs http://127.0.0.1:4191 target/timeline-qa/out target/timeline-qa/control
//
// Uses the production Studio build and headless Chrome. It
// asserts the layout and behaviour, writes stills, a recording (timeline.mp4,
// through the system ffmpeg; FFMPEG_PATH overrides it) and report.json.
// TIMELINE_QA_ONLY=budget measures summed main-thread rAF callback time and Room presentations.
// TIMELINE_QA_ONLY=matched-budget runs hidden / open / hidden on a static lit
// Room. Create the matched-budget flag in the control directory before starting
// the host. The fixed tier defaults to desktop (TIMELINE_QA_MATCHED_QUALITY).
// Set TIMELINE_QA_HEADED=1 for a visible budget run on an available physical display.
// Set TIMELINE_QA_MATCHED_DISPLAY=physical to request numerical attribution on
// an independently calibrated foreground display. The observer reads
// matched-budget-profile.json in the control directory and appends JSON lines
// to TIMELINE_QA_MATCHED_DISPLAY_RECEIPT while the browser is running.
// TIMELINE_QA_ONLY=zoom runs the Perform zoom round trip and writes its stills.
// TIMELINE_QA_ONLY=zoom-accessibility checks keyboard focus and the zoom status on a live show.
// TIMELINE_QA_ONLY=desktop-diagnostics records acknowledged owner samples,
// section geometry and raw display-frame motion without running stock scenarios.
// For TIMELINE_QA_ONLY=waveform,recording, create the waveform-study file in
// the control directory before starting the fixture host.
// Headless desktop Chrome is not evidence for a foreground display or iPad Safari.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {existsSync, mkdirSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {join, resolve} from 'node:path';
import {chromium} from 'playwright-core';
import {measureRoom} from '../preview/room-cadence.mjs';
import {compareTimelineBudget, frameCostSummary, installCallbackMeter,
  installTimelineBudgetControls, timelineBudgetOrder} from './timeline-frame-cost.mjs';
import {observeState, captureGeometry, captureMotion, compareGeometry, compareMotion} from './timeline-desktop-diagnostics.mjs';

const [origin = 'http://127.0.0.1:4191', output = 'target/timeline-qa/out', control = 'target/timeline-qa/control'] = process.argv.slice(2);
const only = process.env.TIMELINE_QA_ONLY;
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const ffmpeg = process.env.FFMPEG_PATH || '/opt/homebrew/bin/ffmpeg';
mkdirSync(output, {recursive: true});
mkdirSync(control, {recursive: true});
const waveformStudy = existsSync(join(control, 'waveform-study'));
const report = {origin, startedAt: new Date().toISOString(), checks: {}, measurements: {}};
const sleep = ms => new Promise(done => setTimeout(done, ms));
const flag = (name, on) => {
  const file = join(control, name);
  if (on) writeFileSync(file, '');
  else if (existsSync(file)) rmSync(file);
};
const pass = (name, detail = true) => { report.checks[name] = detail; console.log('ok', name); };

async function state() {
  const response = await fetch(origin + '/api/state', {headers: {Accept: 'application/json'}});
  assert.equal(response.status, 200);
  return response.json();
}

async function launch(name, {width, height, touch = false, scale = 1, headed = false, reducedMotion}) {
  const profile = resolve(output, '..', 'chrome-profile-' + name + '-' + Date.now());
  const context = await chromium.launchPersistentContext(profile, {
    executablePath, headless: !headed,
    args: [...(headed ? [] : ['--headless=new']), ...(process.platform === 'darwin' ? ['--use-angle=metal'] : []),
           '--enable-gpu', '--ignore-gpu-blocklist', '--hide-scrollbars',
           '--autoplay-policy=no-user-gesture-required'],
    viewport: {width, height}, deviceScaleFactor: scale, hasTouch: touch, isMobile: false, reducedMotion,
  });
  const page = context.pages()[0] || await context.newPage();
  const problems = [];
  page.on('pageerror', error => problems.push(error.message));
  page.on('console', message => { if (message.type() === 'error') problems.push('console: ' + message.text()); });
  return {context, page, problems, profile};
}

// Geometry of everything the timeline draws, in viewport pixels, from one frame.
const snapshot = page => page.evaluate(() => {
  const box = el => { const r = el.getBoundingClientRect(); return {x: r.x, y: r.y, w: r.width, h: r.height, cx: r.x + r.width / 2}; };
  const all = selector => [...document.querySelectorAll('#timeline-panel ' + selector)];
  const viewport = document.querySelector('#timeline-panel .timeline-viewport');
  const now = document.querySelector('#timeline-panel .timeline-now');
  const canvas = document.querySelector('#timeline-panel canvas');
  let audio = null;
  if (canvas && canvas.width) {
    const data = canvas.getContext('2d').getImageData(0, 0, canvas.width, canvas.height).data;
    const half = Math.floor(canvas.width / 2) + 2;
    let left = 0, right = 0, firstX = canvas.width, lastX = 0;
    let pastAlpha = 0, futureAlpha = 0, lastFutureX = null;
    for (let y = 0; y < canvas.height; y += 2) for (let x = 0; x < canvas.width; x++) {
      const alpha = data[(y * canvas.width + x) * 4 + 3];
      if (alpha > 0) {
        if (x < half) {
          left++;
          pastAlpha = Math.max(alpha, pastAlpha);
        } else {
          right++;
          futureAlpha = Math.max(alpha, futureAlpha);
          lastFutureX = Math.max(lastFutureX ?? 0, x);
        }
        firstX = Math.min(firstX, x);
        lastX = Math.max(lastX, x);
      }
    }
    audio = {left, right, pastAlpha, futureAlpha, firstX: firstX / canvas.width, lastX: lastX / canvas.width,
      lastFutureX: lastFutureX === null ? null : lastFutureX / canvas.width, width: canvas.width, height: canvas.height};
  }
  return {
    width: innerWidth, overflow: document.documentElement.scrollWidth - innerWidth,
    panel: box(document.querySelector('#timeline-panel')),
    viewport: viewport && box(viewport), now: now && box(now),
    readout: document.querySelector('#timeline-panel .timeline-readout')?.textContent,
    zoom: document.querySelector('#timeline-panel .timeline-zoom')?.textContent,
    events: all('.timeline-event:not([data-overflow])').map(el => ({id: el.dataset.eventId, category: el.dataset.category, state: el.dataset.state,
      label: el.getAttribute('aria-label'), colour: getComputedStyle(el).color, ...box(el),
      chip: box(el.querySelector('.timeline-chip'))})),
    ramps: all('.timeline-ramp').map(el => ({id: el.dataset.eventId, state: el.dataset.state, ...box(el),
      span: box(el.querySelector('.timeline-ramp-span')), points: el.querySelector('polyline')?.getAttribute('points')})),
    fills: all('.timeline-past .timeline-ramp-fill').map(el => ({state: el.dataset.state, ...box(el)})),
    sections: all('.timeline-section').map(el => ({source: el.dataset.source, state: el.dataset.state, text: el.textContent, ...box(el),
      opacity: getComputedStyle(el).color})),
    match: document.querySelector('#timeline-panel .timeline-sections .timeline-match')?.textContent || null,
    waveMatch: document.querySelector('#timeline-panel .timeline-wave-match')?.textContent || null,
    ticks: all('.timeline-grid .timeline-tick').map(el => ({kind: el.dataset.kind, label: el.querySelector('span')?.textContent || null, x: el.getBoundingClientRect().x})),
    meters: all('[role=meter]').map(el => ({id: el.dataset.meter, now: Number(el.getAttribute('aria-valuenow')), text: el.getAttribute('aria-valuetext'),
      unavailable: el.classList.contains('unavailable'), targets: el.querySelectorAll('.timeline-meter-mark.target').length})),
    feel: document.querySelector('#timeline-panel .timeline-feel')?.getAttribute('aria-label'),
    lanes: all('.timeline-lane').map(el => ({lane: el.dataset.lane, collapsed: el.classList.contains('collapsed'), h: el.getBoundingClientRect().height})),
    audio,
    targets: all('.timeline-event,.timeline-ramp,.timeline-cancel,.timeline-tools button,.timeline-detail-actions button')
      .map(el => ({tag: el.className, ...box(el)})),
  };
});

// Positions of the scrolling layer on consecutive display frames.
const scroll = (page, ms) => page.evaluate(ms => new Promise(done => {
  const layer = document.querySelector('#timeline-panel .timeline-grid .timeline-layer');
  const frames = [];
  const read = time => {
    frames.push([time, new DOMMatrixReadOnly(getComputedStyle(layer).transform).m41]);
    if (time - frames[0][0] < ms) requestAnimationFrame(read); else done(frames);
  };
  requestAnimationFrame(read);
}), ms);

function motion(frames) {
  const steps = frames.slice(1).map(([time, x], index) => ({dt: time - frames[index][0], dx: x - frames[index][1]}));
  const moved = steps.filter(step => step.dx !== 0);
  const sorted = moved.map(step => -step.dx).sort((a, b) => a - b);
  // Speed per step, so a late display frame is not mistaken for a jump.
  const speeds = steps.filter(step => step.dt > 0).map(step => -step.dx / step.dt * 1000).sort((a, b) => a - b);
  const seconds = (frames.at(-1)[0] - frames[0][0]) / 1000;
  const intervals = steps.map(step => step.dt).sort((a, b) => a - b);
  return {frames: frames.length, seconds, movedFraction: moved.length / steps.length,
    forward: steps.every(step => step.dx <= 0.01), pixelsPerSecond: -(frames.at(-1)[1] - frames[0][1]) / seconds,
    medianStep: sorted[Math.floor(sorted.length / 2)], maxStep: sorted.at(-1),
    speed: {median: speeds[Math.floor(speeds.length / 2)], p95: speeds[Math.floor(speeds.length * 0.95)], max: speeds.at(-1)},
    frameMs: {median: intervals[Math.floor(intervals.length / 2)], p95: intervals[Math.floor(intervals.length * 0.95)]}};
}

// Timeline items move every frame, so Playwright never sees them as "stable".
// Send a real pointer press at the item's current position instead, after
// checking that the point really hits it.
async function press(page, selector, touch) {
  const point = await page.evaluate(selector => {
    const el = document.querySelector(selector);
    if (!el) return null;
    const r = el.getBoundingClientRect();
    const x = r.x + Math.min(22, r.width / 2), y = r.y + r.height / 2;
    const hit = document.elementFromPoint(x, y);
    return {x, y, hit: !!hit && (hit === el || el.contains(hit))};
  }, selector);
  assert.ok(point, 'found ' + selector);
  assert.ok(point.hit, 'nothing covers ' + selector);
  if (touch) await page.touchscreen.tap(point.x, point.y); else await page.mouse.click(point.x, point.y);
}

// Studio posts commands as Transit JSON: ["^ ", "~:op", "schedule/cancel", ...].
function plain(value) {
  if (typeof value === 'string') return value.startsWith('~:') ? value.slice(2) : value;
  if (!Array.isArray(value)) return value;
  if (value[0] !== '^ ') return value.map(plain);
  const out = {};
  for (let i = 1; i < value.length; i += 2) out[plain(value[i])] = plain(value[i + 1]);
  return out;
}

const nearest = (xs, x) => xs.reduce((best, value) => Math.abs(value - x) < Math.abs(best - x) ? value : best, Infinity);

// The scenario has short stretches with no ramp running. Take the snapshot
// while one is under the centre line with room on both sides.
// The error says which half never appeared: a host whose synthetic recording
// has ended has ramps but no forecast (#801).
async function snapshotWithRunningRamp(page) {
  const seen = {rampUnderNow: 0, predicted: 0, attempts: 0};
  for (let attempt = 0; attempt < 120; attempt++) {
    const shot = await snapshot(page);
    const under = r => r.state === 'running' && shot.now.x - r.span.x > 8 && r.span.x + r.span.w - shot.now.x > 30;
    const ramp = shot.ramps.some(under), predicted = shot.sections.some(s => s.state === 'predicted');
    seen.attempts++; if (ramp) seen.rampUnderNow++; if (predicted) seen.predicted++;
    if (ramp && predicted) return shot;
    await sleep(250);
  }
  throw new Error('no running ramp reached the centre line while a section was predicted: ' + JSON.stringify(seen));
}

async function waitForTimeline(page) {
  await page.locator('#timeline-panel .timeline-event').first().waitFor({timeout: 30000});
  await page.locator('#timeline-panel .timeline-section[data-source=causal]').first().waitFor({timeout: 90000});
  await page.locator('#timeline-panel .timeline-ramp[data-state=running]').first().waitFor({timeout: 90000});
}

async function ready(page) {
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  await waitForTimeline(page);
}

// A failed run can leave the host at another tempo. Every run starts from 120
// BPM so the tempo step really changes the tempo.
async function setTempo(page, bpm) {
  await page.locator('#bpm').fill(String(bpm));
  await page.locator('#bpm').press('Enter');
  await page.waitForFunction(bpm => new RegExp(bpm.toFixed(1).replace('.', '\\.') + ' BPM')
    .test(document.querySelector('#timeline-panel .timeline-readout')?.textContent || ''), bpm, {timeout: 10000});
  await page.locator('#bpm').blur();
  for (let attempt = 0; attempt < 40 && (await state()).transport.bpm !== bpm; attempt++) await sleep(100);
  assert.equal((await state()).transport.bpm, bpm, 'the owner transport is at ' + bpm + ' BPM');
}

async function cancelFromTimeline(page, touch) {
  // A scheduled event at least two beats ahead, so it cannot fire mid-test.
  const before = await snapshot(page);
  const beat = (before.viewport.w / 2) / 32; // only to pick a margin in pixels: the default window is 32 beats a side
  const candidate = before.events.filter(e => e.state === 'pending' && /-(spot|slow|period|accent|wash)$/.test(e.id) && e.chip.cx - before.now.x > 2.5 * beat)
    .sort((a, b) => a.chip.cx - b.chip.cx)[0];
  assert.ok(candidate, 'a scheduled, cancellable event is upcoming');
  const commands = [];
  const listen = request => { if (request.url().endsWith('/api/command') && request.method() === 'POST') commands.push(plain(JSON.parse(request.postData()))); };
  page.on('request', listen);
  await press(page, `#timeline-panel .timeline-event[data-event-id="${candidate.id}"]`, touch);
  const detail = page.locator('#timeline-panel .timeline-detail');
  await detail.waitFor();
  assert.equal(await detail.getAttribute('data-event-id'), candidate.id);
  const detailText = await detail.textContent();
  const cancel = detail.getByRole('button', {name: /^Cancel event /});
  const cancelBox = await cancel.boundingBox();
  assert.ok(cancelBox.width >= 44 && cancelBox.height >= 44, 'cancel is a 44 px target');
  await (touch ? cancel.tap() : cancel.click());
  await page.locator(`#timeline-panel .timeline-event[data-event-id="${candidate.id}"][data-state=cancelled]`).waitFor({timeout: 5000});
  page.off('request', listen);
  const command = commands.find(c => c.op === 'schedule/cancel');
  assert.ok(command, 'the timeline posted schedule/cancel: ' + JSON.stringify(commands));
  assert.deepEqual(command['event-ids'], [candidate.id], 'the timeline sent schedule/cancel for that event ID');
  const {schedule} = await state();
  assert.ok(!schedule.upcoming.some(e => e['event-id'] === candidate.id), 'gone from the owner queue');
  const outcome = schedule.recent.find(e => e['event-id'] === candidate.id);
  assert.equal(outcome.status, 'cancelled');
  assert.equal(outcome.reason, 'operator-cancel');
  // The playhead never passes the newest committed sample and covers each step
  // over one sample period (at most 250 ms), so the marker of a just-cancelled
  // event can sit up to one delivered step right of now. Wait longer than one
  // such step before asserting where it ended up (#801).
  await page.waitForFunction(id => {
    const now = document.querySelector('#timeline-panel .timeline-now')?.getBoundingClientRect();
    const chip = document.querySelector(`#timeline-panel .timeline-event[data-event-id="${id}"] .timeline-chip`)?.getBoundingClientRect();
    return now && chip && chip.x + chip.width / 2 <= now.x + 2;
  }, candidate.id, {timeout: 1000, polling: 'raf'}).catch(() => {});
  const after = await snapshot(page);
  const marker = after.events.find(e => e.id === candidate.id);
  assert.ok(marker.chip.cx <= after.now.x + 2,
    `the cancelled marker is in the past half: ${(marker.chip.cx - after.now.x).toFixed(2)} px right of now, at ${outcome['at-beat']}`);
  assert.match(await detail.textContent(), /Cancelled/);
  assert.equal(await detail.getByRole('button', {name: /^Cancel event /}).count(), 0, 'nothing left to cancel');
  return {eventId: candidate.id, command: {op: command.op, 'event-ids': command['event-ids'], source: command.source},
    outcome: {status: outcome.status, reason: outcome.reason, 'at-beat': outcome['at-beat']}, detailBefore: detailText};
}

function layoutChecks(name, shot) {
  assert.ok(shot.overflow <= 0, name + ': no horizontal overflow');
  assert.ok(Math.abs(shot.now.x - shot.viewport.cx) <= 1.5, name + ': now is the centre of the lanes');
  const small = shot.targets.filter(t => t.w < 43.5 || t.h < 43.5);
  assert.deepEqual(small, [], name + ': every event action is at least 44 px');
  const tolerance = shot.viewport.w / 64 * 0.35; // a third of a beat at the default zoom
  for (const event of shot.events) {
    if (event.state === 'pending') assert.ok(event.chip.cx >= shot.now.x - tolerance, `${name}: pending ${event.id} is right of now`);
    else assert.ok(event.chip.cx <= shot.now.x + tolerance, `${name}: ${event.state} ${event.id} is left of now`);
  }
  assert.ok(shot.audio && shot.audio.left > 200, name + ': the waveform is drawn in the past half');
  if (!waveformStudy) {
    assert.equal(shot.audio.right, 0, name + ': no live audio is drawn right of now');
    assert.equal(shot.waveMatch, null, name + ': an older profile has no waveform confidence');
  }
  return {viewport: shot.viewport, now: shot.now.x, events: shot.events.length, ramps: shot.ramps.length, smallestTarget:
    shot.targets.reduce((least, t) => Math.min(least, t.w, t.h), Infinity)};
}

async function checkSectionPositions(page, observer, bpm) {
  report.measurements.sectionPositions ??= {};
  for (let attempt = 1; attempt <= 20; attempt++) {
    const probe = await captureGeometry(page);
    await sleep(75);
    const {samples, faults} = await observer.evidence();
    const bracket = samples.filter(sample => sample.at >= probe.at - 120 && sample.at <= probe.at + 35);
    const geometry = compareGeometry(probe, bracket);
    report.measurements.sectionPositions[bpm] = {attempt, probe, bracket, geometry, faults};
    assert.deepEqual(faults, [], 'the observer reconstructed the acknowledged Timeline projections');
    assert.notEqual(geometry.status, 'mismatch', `section or ruler position disagrees with the owner at ${bpm} BPM: ${geometry.mismatches}`);
    if (geometry.visible?.length && geometry.predictedVisible.length) return geometry;
  }
  assert.fail(`no stable owner view with a visible confirmed and predicted section start at ${bpm} BPM`);
}

async function desktop() {
  const {context, page, problems} = await launch('desktop', {width: 1440, height: 900, scale: 2});
  try {
    const observer = await observeState(page, context);
    await ready(page);
    await setTempo(page, 120);
    report.measurements.gpu = await page.evaluate(() => {
      const gl = document.createElement('canvas').getContext('webgl2');
      const info = gl && gl.getExtension('WEBGL_debug_renderer_info');
      return {userAgent: navigator.userAgent, renderer: info && gl.getParameter(info.UNMASKED_RENDERER_WEBGL)};
    });
    await sleep(1500);
    const shot = await snapshotWithRunningRamp(page);
    report.measurements.desktop = layoutChecks('desktop', shot);
    pass('past and future split at the centre line', {nowX: shot.now.x, lanesCentreX: shot.viewport.cx});

    const categories = [...new Set(shot.events.map(e => e.category))];
    // A rejected event is drawn in the danger colour whatever its category.
    const accepted = shot.events.filter(e => e.state !== 'rejected');
    const colours = new Set(accepted.map(e => e.category + ' ' + e.colour));
    assert.ok(categories.length >= 3, 'at least three action categories on screen: ' + categories);
    assert.equal(colours.size, new Set(accepted.map(e => e.category)).size, 'one colour per category');
    assert.equal(new Set(accepted.map(e => e.colour)).size, colours.size, 'categories do not share a colour');
    assert.ok(new Set(shot.events.map(e => Math.round(e.y))).size >= 2, 'overlapping events are stacked on separate lines');
    assert.ok(shot.events.some(e => e.state === 'fired') && shot.events.some(e => e.state === 'pending'));
    pass('events are icons coloured by category in stacked lines',
      {categories, states: [...new Set(shot.events.map(e => e.state))], lines: new Set(shot.events.map(e => Math.round(e.y))).size});

    const running = shot.ramps.find(r => r.state === 'running' && r.span.x < shot.now.x && r.span.x + r.span.w > shot.now.x);
    assert.ok(running, 'now is inside the running ramp bar');
    assert.equal(running.points.split(' ').length, 17, 'the easing curve has the 17 projected samples');
    const fill = shot.fills.find(f => Math.abs(f.x - running.span.x) < 2);
    assert.ok(fill, 'the running ramp has its filled copy in the past half');
    const progress = (shot.now.x - running.span.x) / running.span.w;
    const owner = (await state()).schedule.ramps.find(r => r['event-id'] === running.id);
    pass('a ramp is a bar from start to end with its easing curve and a progress fill',
      {eventId: running.id, drawnProgress: progress, ownerSpanBeats: [owner.start, owner.end], curve: owner.curve});

    const causal = shot.sections.filter(s => s.source === 'causal');
    const predicted = shot.sections.filter(s => s.state === 'predicted');
    const phraseTicks = shot.ticks.filter(t => t.kind === 'phrase').map(t => t.x);
    assert.ok(causal.length >= 1 && causal.every(s => s.x <= shot.now.x), 'confirmed sections are in the past');
    assert.ok(predicted.length >= 1 && predicted.every(s => s.x + s.w >= shot.now.x), 'predicted sections are ahead');
    const sectionsBefore = await checkSectionPositions(page, observer, 120);
    pass('confirmed and predicted sections are positioned at their acknowledged owner beats',
      {confirmed: sectionsBefore.visible, predicted: sectionsBefore.predictedVisible, match: shot.match});

    const bars = shot.ticks.filter(t => t.kind !== 'beat');
    assert.ok(shot.ticks.some(t => t.kind === 'beat') && bars.length >= 16 && phraseTicks.length >= 3, 'beats, bars and phrases are ruled');
    assert.ok(shot.meters.length === 5 && shot.meters.slice(0, 3).every(m => !m.unavailable && m.now > 0), 'audio meters read a level');

    // Display-rate motion between committed samples.
    const before = motion(await scroll(page, 3000));
    assert.ok(before.forward, 'the timeline only moves forward while playing');
    assert.ok(before.movedFraction > 0.9, 'the playhead moves on display frames, not only on committed samples: ' + before.movedFraction);
    assert.ok(before.speed.p95 < before.speed.median * 2.5 && before.speed.max < before.speed.median * 6,
      'no jumps: speed in px/s ' + JSON.stringify(before.speed));
    const pixelsPerBeat = shot.viewport.w / 64;
    const tempoBefore = (await state()).transport.bpm;
    assert.equal(tempoBefore, 120, 'the run starts at 120 BPM');
    const measuredTempo = before.pixelsPerSecond / pixelsPerBeat * 60;
    assert.ok(Math.abs(measuredTempo - tempoBefore) < tempoBefore * 0.03,
      `scroll speed is the transport tempo: measured ${measuredTempo} BPM at ${pixelsPerBeat} px a beat, transport ${tempoBefore}`);
    pass('the playhead is interpolated at display rate', {...before, measuredTempo, transportTempo: tempoBefore, pixelsPerBeat});

    // Screen capture can delay presentation. Measure motion before taking the still.
    await snapshotWithRunningRamp(page);
    await page.screenshot({path: join(output, 'desktop-1440.png')});

    const cancelled = await cancelFromTimeline(page, false);
    pass('cancel from the timeline sends schedule/cancel and the projection updates', cancelled);
    await page.screenshot({path: join(output, 'desktop-cancelled.png')});
    await page.locator('#timeline-panel .timeline-detail').getByRole('button', {name: 'Close'}).click();

    // Tempo change through Studio's own tempo field.
    const gridBefore = await snapshot(page);
    const spacing = shot => { const xs = shot.ticks.filter(t => t.kind !== 'beat').map(t => t.x); return xs[1] - xs[0]; };
    await setTempo(page, 96);
    await sleep(1200);
    const after = motion(await scroll(page, 3000));
    const gridAfter = await snapshot(page);
    // Positions are written to a hundredth of a pixel.
    assert.ok(Math.abs(spacing(gridAfter) - spacing(gridBefore)) < 0.05,
      `bars keep their width, the axis is beats: ${spacing(gridBefore)} then ${spacing(gridAfter)}`);
    assert.ok(Math.abs(after.pixelsPerSecond / before.pixelsPerSecond - 96 / tempoBefore) < 0.03, 'the scroll slows with the tempo');
    assert.ok(after.movedFraction > 0.9 && after.forward);
    const sectionsAfter = await checkSectionPositions(page, observer, 96);
    const pendingAfter = gridAfter.events.filter(e => e.state === 'pending' && /-(wash|period|spot|slow)$/.test(e.id));
    const barXs = gridAfter.ticks.filter(t => t.kind !== 'beat').map(t => t.x);
    const eventError = Math.max(...pendingAfter.map(e => Math.abs(nearest(barXs, e.chip.cx) - e.chip.cx)));
    assert.ok(pendingAfter.length && eventError <= 1.5, 'events posted at bars sit on bar lines: ' + eventError);
    layoutChecks('desktop after tempo change', gridAfter);
    const measuredAfter = after.pixelsPerSecond / pixelsPerBeat * 60;
    assert.ok(Math.abs(measuredAfter - 96) < 96 * 0.03, 'scroll speed follows the new tempo: ' + measuredAfter);
    pass('grid, sections and events stay aligned to the transport across a tempo change',
      {bpm: [tempoBefore, (await state()).transport.bpm], measuredTempo: [measuredTempo, measuredAfter], barSpacingPx: [spacing(gridBefore), spacing(gridAfter)],
       pixelsPerSecond: [before.pixelsPerSecond, after.pixelsPerSecond], confirmed: sectionsAfter.visible,
       predicted: sectionsAfter.predictedVisible, eventErrorPx: eventError});
    await sleep(2500);
    await page.screenshot({path: join(output, 'desktop-after-tempo-change.png')});

    // Zoom and lane collapse.
    await page.getByRole('button', {name: 'Zoom out: show more bars'}).click();
    await page.waitForFunction(() => document.querySelector('#timeline-panel .timeline-zoom')?.textContent === '±16 bars');
    await page.waitForFunction(previous => {
      const xs = [...document.querySelectorAll('#timeline-panel .timeline-grid .timeline-tick:not([data-kind=beat])')].map(el => el.getBoundingClientRect().x);
      return xs.length > 1 && Math.abs((xs[1] - xs[0]) - previous / 2) < 0.5;
    }, spacing(gridAfter));
    const wide = await snapshot(page);
    layoutChecks('desktop at ±16 bars', wide);
    await page.screenshot({path: join(output, 'desktop-16-bars.png')});
    await page.getByRole('button', {name: 'Zoom in: show fewer bars'}).click();
    await page.getByRole('button', {name: 'Zoom in: show fewer bars'}).click();
    await page.waitForFunction(() => document.querySelector('#timeline-panel .timeline-zoom')?.textContent === '±4 bars');
    await sleep(600);
    layoutChecks('desktop at ±4 bars', await snapshot(page));
    await page.screenshot({path: join(output, 'desktop-4-bars.png')});
    await page.getByRole('button', {name: 'Zoom out: show more bars'}).click();
    await page.getByRole('button', {name: 'Hide audio lane'}).click();
    await page.locator('#timeline-panel canvas').waitFor({state: 'detached', timeout: 3000});
    await page.getByRole('button', {name: 'Show audio lane'}).click();
    await page.locator('#timeline-panel canvas').waitFor();
    pass('zoom and collapsible lanes', {windows: ['±8 bars', '±16 bars', '±4 bars'], barSpacingPx: [spacing(gridAfter), spacing(wide)]});

    // Simulated match loss and the data-driven feel slot.
    flag('match-off', true);
    await page.waitForFunction(() => !document.querySelector('#timeline-panel .timeline-section[data-state=predicted]'), null, {timeout: 6000});
    const lost = await snapshot(page);
    assert.match(lost.match, /^No match/);
    await page.screenshot({path: join(output, 'desktop-match-lost.png')});
    flag('match-off', false);
    await page.locator('#timeline-panel .timeline-section[data-state=predicted]').first().waitFor({timeout: 6000});
    pass('predicted sections disappear when the simulated match breaks and return with it', {lost: lost.match});
    assert.equal((await snapshot(page)).feel, 'Track feel: none');
    flag('feel', true);
    await page.waitForFunction(() => /Squares/.test(document.querySelector('#timeline-panel .timeline-feel')?.getAttribute('aria-label') || ''), null, {timeout: 6000});
    const feelSlot = await page.evaluate(() => {
      const slot = document.querySelector('#timeline-panel .timeline-feel');
      const img = slot.querySelector('img');
      return {label: slot.getAttribute('aria-label'), icon: !!img && img.complete && img.naturalWidth > 0,
        swatches: [...slot.querySelectorAll('.timeline-feel-palette i')].map(i => getComputedStyle(i).backgroundColor)};
    });
    assert.ok(feelSlot.icon, 'the personality icon SVG is drawn');
    assert.equal(feelSlot.swatches.length, 3, 'the three palette entries (a colour, a split, a colour) each give a swatch');
    await page.screenshot({path: join(output, 'desktop-feel-slot.png')});
    flag('feel', false);
    await page.waitForFunction(() => document.querySelector('#timeline-panel .timeline-feel')?.getAttribute('aria-label') === 'Track feel: none', null, {timeout: 6000});
    pass('the feel slot is empty until a personality is selected, then draws the active one', feelSlot);

    // Meters move with the music.
    const levels = [];
    for (let i = 0; i < 12; i++) { levels.push((await snapshot(page)).meters.map(m => m.now)); await sleep(90); }
    assert.ok(new Set(levels.map(l => l[0])).size > 3 && new Set(levels.map(l => l[2])).size > 3, 'RMS and energy meters update');
    pass('meters update', {samples: levels.length, meters: (await snapshot(page)).meters});

    assert.deepEqual(problems, [], 'no page errors');
  } finally {
    await setTempo(page, 120).catch(error => console.error('could not restore 120 BPM', error));
    await context.close();
  }
}

async function tablet(name, width, height) {
  const {context, page, problems} = await launch(name, {width, height, touch: true, scale: 2});
  try {
    await ready(page);
    await sleep(1500);
    const shot = await snapshot(page);
    report.measurements[name] = layoutChecks(name, shot);
    assert.equal(shot.meters.length, 5);
    await page.screenshot({path: join(output, name + '.png')});
    const cancelled = await cancelFromTimeline(page, true);
    await page.screenshot({path: join(output, name + '-cancelled.png')});
    assert.deepEqual(problems, [], 'no page errors');
    pass(name + ' layout and touch cancel', {...report.measurements[name], cancelled: cancelled.eventId});
  } finally { await context.close(); }
}

async function phone() {
  const {context, page, problems} = await launch('phone-390', {width: 390, height: 844, touch: true, scale: 3});
  try {
    await ready(page);
    await sleep(1500);
    const shot = await snapshot(page);
    report.measurements.phone = layoutChecks('phone', shot);
    await page.screenshot({path: join(output, 'phone-390.png')});
    assert.deepEqual(problems, [], 'no page errors');
    pass('phone width layout', report.measurements.phone);
  } finally { await context.close(); }
}

async function waitForWaveform(page, condition) {
  const deadline = Date.now() + 12000;
  let shot;
  do {
    shot = await snapshot(page);
    if (condition(shot)) return shot;
    await sleep(100);
  } while (Date.now() < deadline);
  assert.fail(`waveform did not reach the expected state: ${JSON.stringify({audio: shot.audio, match: shot.waveMatch})}`);
}

async function openAudioTimeline(page) {
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  await page.locator('#timeline-panel canvas').waitFor({timeout: 30000});
}

const fullReference = ({audio, waveMatch}) => waveMatch && audio?.left > 200 && audio.right > 200 && audio.lastFutureX > 0.9;
const liveOnly = ({audio, waveMatch}) => !waveMatch && audio?.left > 200 && audio.right === 0;

function checkReference(name, shot) {
  const confidence = Number(shot.waveMatch?.match(/\b(\d{1,3})\s*%/)?.[1]);
  assert.ok(confidence > 0 && confidence <= 100, name + ': a valid reference confidence is shown');
  assert.ok(shot.audio.left > 200 && shot.audio.right > 200, name + ': the past and forecast both paint');
  assert.equal(shot.audio.pastAlpha, 255, name + ': the live waveform keeps its opacity');
  assert.ok(shot.audio.futureAlpha > 0 && shot.audio.futureAlpha < 192, name + ': the forecast is visibly dimmer');
  return {confidence, ...shot.audio};
}

async function waveform() {
  assert.ok(waveformStudy, 'create waveform-study before starting the host');
  const desktop = await launch('matched-waveform', {width: 1440, height: 900});
  try {
    await openAudioTimeline(desktop.page);
    const full = await waitForWaveform(desktop.page, fullReference);
    pass('matched waveform paints a dimmer upcoming half', checkReference('desktop', full));
    await desktop.page.screenshot({path: join(output, 'waveform-matched-desktop.png')});

    flag('match-boundary', true);
    // The matcher gives eight seconds of 120 BPM recording, or 16 beats.
    // At ±8 bars this fits the first half of the future lane while lock holds.
    const limited = await waitForWaveform(desktop.page, ({audio, waveMatch}) =>
      waveMatch && audio?.right > 200 && audio.lastFutureX <= 0.76);
    pass('the known playback edge limits the painted forecast', checkReference('playback edge', limited));
    await desktop.page.screenshot({path: join(output, 'waveform-boundary-desktop.png')});
    const ended = await waitForWaveform(desktop.page, liveOnly);
    pass('the hard edge clears the forecast while live audio continues', ended.audio);
    flag('match-boundary', false);
    await waitForWaveform(desktop.page, fullReference);

    flag('match-off', true);
    const lost = await waitForWaveform(desktop.page, liveOnly);
    await desktop.page.screenshot({path: join(output, 'waveform-lock-lost-desktop.png')});
    flag('match-off', false);
    const returned = await waitForWaveform(desktop.page, fullReference);
    pass('match loss clears the future half and confidence, then both return',
      {lost: lost.audio, returned: checkReference('reacquired', returned)});
    assert.deepEqual(desktop.problems, []);
  } finally {
    flag('match-boundary', false);
    flag('match-off', false);
    await desktop.context.close();
  }

  const small = await launch('matched-waveform-phone', {width: 390, height: 844, touch: true, scale: 3});
  try {
    await openAudioTimeline(small.page);
    const shown = await waitForWaveform(small.page, fullReference);
    layoutChecks('matched waveform on phone', shown);
    await small.page.getByRole('button', {name: 'Hide audio lane'}).tap();
    await small.page.locator('#timeline-panel canvas').waitFor({state: 'detached'});
    await small.page.getByRole('button', {name: 'Show audio lane'}).tap();
    const reopened = await waitForWaveform(small.page, fullReference);
    pass('phone paints the dimmer forecast after reopening Audio by touch', checkReference('phone', reopened));
    await small.page.screenshot({path: join(output, 'waveform-matched-phone.png')});
    assert.deepEqual(small.problems, []);
  } finally { await small.context.close(); }
}

async function waveformLegacy() {
  assert.ok(!waveformStudy, 'start the host without waveform-study to test an older profile');
  const {context, page, problems} = await launch('legacy-waveform-phone', {width: 390, height: 844, touch: true, scale: 3});
  try {
    await openAudioTimeline(page);
    const shown = await waitForWaveform(page, shot => liveOnly(shot) && /^Matched recording/.test(shot.match));
    layoutChecks('older matched profile on phone', shown);
    pass('older matched profiles keep the live waveform and omit the forecast', shown.audio);
    await page.screenshot({path: join(output, 'waveform-legacy-phone.png')});
    assert.deepEqual(problems, []);
  } finally { await context.close(); }
}

async function zoom() {
  const {context, page, problems, profile} = await launch('zoom', {width: 1440, height: 900});
  try {
    await ready(page);
    const panel = page.locator('#timeline-panel');
    await panel.locator('.timeline-section[data-state=predicted]').first().waitFor({timeout: 30000});
    const wider = panel.getByRole('button', {name: /^Zoom out/});
    const closer = panel.getByRole('button', {name: /^Zoom in/});
    const steps = [
      ['1 bar', 4], ['2 bars', 8], ['4 bars', 16], ['8 bars', 32],
      ['16 bars', 64], ['32 bars', 128], ['16 phrases', 256],
      ['32 phrases', 512], ['64 phrases', 1024], ['128 phrases', 2048], ['256 phrases', 4096],
    ];
    const seen = [];
    const atStep = async ([label, beats]) => {
      // The toolbar updates before the owner result arrives. Wait for the
      // actual pixels-per-beat committed by the timeline query as well.
      await page.waitForFunction(({label, beats}) => {
        const panel = document.querySelector('#timeline-panel');
        const viewport = panel.querySelector('.timeline-viewport');
        const layer = panel.querySelector('.timeline-grid .timeline-layer');
        return panel.querySelector('.timeline-zoom').textContent === '±' + label &&
          Math.abs(Number(layer?.dataset.ppb) * 2 * beats - viewport.clientWidth) <= 1;
      }, {label, beats}, {timeout: 10000});
      const shot = await snapshot(page);
      assert.ok(Math.abs(shot.now.x - shot.viewport.cx) <= 1.5, 'now is centred at ' + label);
      assert.ok(shot.overflow <= 0, 'no horizontal overflow at ' + label);
      seen.push({label, beats, ticks: shot.ticks.length});
      return shot;
    };
    const capture = name => panel.screenshot({path: join(output, name + '.png')});
    const defaultIndex = 3;
    const initial = await atStep(steps[defaultIndex]);
    assert.ok(initial.ticks.some(tick => tick.kind === 'beat'), 'the default ruler shows beat lines');
    await capture('zoom-01-bars');
    for (const step of steps.slice(defaultIndex + 1, -1)) {
      await wider.click();
      await atStep(step);
      if (step[0] === '16 phrases') await capture('zoom-02-phrases');
    }
    await wider.click();
    const far = await atStep(steps.at(-1));
    assert.ok(await wider.isDisabled(), 'zoom out stops at 256 phrases');
    assert.ok(far.ticks.length > 1 && far.ticks.every(tick => tick.kind === 'phrase'), 'the widest ruler draws phrase marks');
    const minGridSpacing = Math.min(...far.ticks.slice(1).map((tick, i) => tick.x - far.ticks[i].x));
    assert.ok(minGridSpacing >= 6.5, 'the widest ruler keeps phrase marks separated');
    // The QA host's four-hour recording covers this entire future window.
    const future = far.sections.filter(section => section.state === 'predicted');
    const rightEdge = far.viewport.x + far.viewport.w;
    const lastVisibleStart = Math.max(...future.filter(section => section.x <= rightEdge).map(section => section.x));
    const forecastReach = (lastVisibleStart - far.now.x) / (rightEdge - far.now.x);
    assert.ok(forecastReach >= 0.9, 'the matched recording supplies sections across the wide window');
    await capture('zoom-03-256-phrases');
    const overflow = panel.getByRole('combobox', {name: /overlapping timeline items/}).first();
    await overflow.waitFor();
    const choices = await overflow.locator('option').allTextContents().then(options => options.slice(1));
    assert.ok(choices.length >= 2, 'the crowded row offers multiple individual events');
    const target = await overflow.boundingBox();
    assert.ok(target.width >= 44 && target.height >= 44, 'the crowded row has a 44 px selection target');
    const pickerStyle = await overflow.evaluate(element => {
      const style = getComputedStyle(element);
      return {background: style.backgroundColor, border: style.borderTopStyle, borderWidth: parseFloat(style.borderTopWidth)};
    });
    assert.notEqual(pickerStyle.background, 'rgba(0, 0, 0, 0)', 'the grouped event target has a visible background');
    assert.equal(pickerStyle.border, 'solid', 'the grouped event target has a visible border');
    assert.ok(pickerStyle.borderWidth >= 1, 'the grouped event target border is at least 1 px');
    await overflow.press('Space');
    // Choose the latest item so bounded owner history cannot evict it mid-check.
    await page.keyboard.press('End');
    await page.keyboard.press('Enter');
    const detail = panel.getByRole('region', {name: 'Selected event'});
    await detail.waitFor();
    const title = await detail.locator('header strong').textContent();
    assert.ok(await detail.getAttribute('data-event-id'), 'the selected detail identifies the event');
    assert.ok(choices.some(choice => choice.startsWith(title + ', ')), 'choosing a grouped event opens its individual detail');
    await capture('zoom-overflow-selection');
    await detail.getByRole('button', {name: 'Close', exact: true}).press('Enter');
    for (const step of steps.slice(0, -1).reverse()) {
      await closer.click();
      await atStep(step);
    }
    assert.ok(await closer.isDisabled(), 'zoom in stops at 1 bar');
    for (const step of steps.slice(1, defaultIndex + 1)) {
      await wider.click();
      await atStep(step);
    }
    const returned = await snapshot(page);
    assert.ok(returned.ticks.some(tick => tick.kind === 'beat'), 'beat lines return at the default zoom');
    await capture('zoom-04-return');
    assert.deepEqual(problems, [], 'no page errors during the zoom round trip');
    pass('Perform zooms from bars to 256 phrases and back', {steps: seen, minGridSpacing, forecastReach, forecastSections: future.length});
    pass('overlapping timeline items can be selected individually', {choices: choices.length, selected: title, pickerStyle});
  } finally {
    await context.close();
    rmSync(profile, {recursive: true, force: true});
  }
}

async function zoomAccessibility() {
  const {context, page, problems, profile} = await launch('zoom-accessibility', {width: 1200, height: 900});
  const commands = [];
  const focusChecks = [];
  let connection;
  let offline = false;
  try {
    await page.routeWebSocket(/\/api\/state\/stream(?:\?|$)/, socket => {
      if (offline) {
        socket.close({code: 1001, reason: 'timeline offline check'});
        return;
      }
      connection = {socket, server: socket.connectToServer()};
    });
    page.on('request', request => {
      if (request.url().endsWith('/api/command') && request.method() === 'POST') {
        const command = plain(JSON.parse(request.postData()));
        if (command.op === 'timeline/zoom') commands.push(command.steps);
      }
    });
    await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
    const panel = page.getByRole('region', {name: 'Musical timeline'});
    await panel.scrollIntoViewIfNeeded();
    const closer = panel.getByRole('button', {name: 'Zoom in: show fewer bars'});
    const wider = panel.getByRole('button', {name: 'Zoom out: show more bars'});
    const windowStatus = panel.getByRole('status', {name: 'Visible window'});
    const committed = async (label, beats) => {
      await page.waitForFunction(({label, beats}) => {
        const panel = document.querySelector('#timeline-panel');
        const viewport = panel.querySelector('.timeline-viewport');
        const ppb = Number(panel.querySelector('.timeline-grid .timeline-layer')?.dataset.ppb);
        return panel.querySelector('.timeline-zoom').textContent === '±' + label &&
          Math.abs(ppb * 2 * beats - viewport.clientWidth) <= 1;
      }, {label, beats}, {timeout: 10000});
      assert.equal(await windowStatus.textContent(), `${label} on each side of the playhead`);
    };
    const focused = async (button, description) => {
      const focus = await button.evaluate(el => {
        const bounds = el.getBoundingClientRect();
        const header = el.closest('.timeline-top').getBoundingClientRect();
        const style = getComputedStyle(el);
        const width = parseFloat(style.outlineWidth);
        const offset = parseFloat(style.outlineOffset);
        const outset = Math.max(0, width + offset);
        return {focused: el === document.activeElement, width: bounds.width, height: bounds.height,
          outlineWidth: width, outlineOffset: offset, outlineStyle: style.outlineStyle,
          outlineWithinHeader: bounds.top - outset >= header.top && bounds.bottom + outset <= header.bottom &&
            bounds.left - outset >= header.left && bounds.right + outset <= header.right};
      });
      assert.ok(focus.focused, description);
      assert.ok(focus.width >= 44 && focus.height >= 44, 'zoom keeps its 44 px target');
      assert.ok(focus.outlineWidth > 0 && focus.outlineStyle !== 'none' && focus.outlineWithinHeader,
        'the visible keyboard outline fits within the timeline header');
      focusChecks.push({description, ...focus});
    };
    const capture = name => panel.screenshot({path: join(output, `zoom-a11y-${name}.png`)});
    const levels = [['1 bar', 4], ['2 bars', 8], ['4 bars', 16], ['8 bars', 32],
      ['16 bars', 64], ['32 bars', 128], ['16 phrases', 256], ['32 phrases', 512],
      ['64 phrases', 1024], ['128 phrases', 2048], ['256 phrases', 4096]];
    const initial = 3;
    await committed(...levels[initial]);
    await closer.focus();
    await page.keyboard.press('Tab');
    await focused(wider, 'Tab reaches the next zoom control');
    for (const step of levels.slice(initial + 1)) {
      await page.keyboard.press('Enter');
      await committed(...step);
    }
    assert.ok(await wider.isDisabled(), 'the widest level exposes zoom out as unavailable');
    await focused(wider, 'zoom out keeps focus at the widest level');
    await page.keyboard.press('Space');
    await wider.evaluate(button => button.click());
    await capture('widest-focused');

    await page.keyboard.press('Shift+Tab');
    await focused(closer, 'Shift+Tab returns to zoom in at the widest level');
    for (const step of levels.slice(0, -1).reverse()) {
      await page.keyboard.press('Space');
      await committed(...step);
    }
    assert.ok(await closer.isDisabled(), 'the closest level exposes zoom in as unavailable');
    await focused(closer, 'zoom in keeps focus at the closest level');
    await page.keyboard.press('Enter');
    await closer.evaluate(button => button.click());
    await capture('closest-focused');

    await page.keyboard.press('Tab');
    await focused(wider, 'Tab reaches zoom out at the closest level');
    for (const step of levels.slice(1, initial + 1)) {
      await page.keyboard.press('Enter');
      await committed(...step);
    }
    const clock = panel.locator('.timeline-readout');
    const beat = await clock.textContent();
    await page.waitForFunction(beat => document.querySelector('.timeline-readout').textContent !== beat, beat, {timeout: 6000});
    assert.equal(await clock.evaluate(el => el.closest('[role="status"], [aria-live]:not([aria-live="off"])')), null);
    const cdp = await context.newCDPSession(page);
    const {nodes} = await cdp.send('Accessibility.getFullAXTree');
    const zoomAX = nodes.find(node => node.role?.value === 'status' && node.name?.value === 'Visible window');
    assert.equal(zoomAX?.properties.find(property => property.name === 'live')?.value.value, 'polite');
    const spoken = nodes.find(node => zoomAX.childIds.includes(node.nodeId) && node.role?.value === 'StaticText');
    assert.equal(spoken?.name.value, '8 bars on each side of the playhead');

    offline = true;
    connection.socket.close({code: 1001, reason: 'timeline offline check'});
    connection.server.close({code: 1001, reason: 'timeline offline check'});
    await panel.getByRole('status').filter({hasText: 'Showing the previous sample'}).waitFor({timeout: 10000});
    assert.ok(await closer.isDisabled() && await wider.isDisabled(), 'both zoom directions expose unavailability offline');
    await focused(wider, 'the focused control stays focused when the stream disconnects');
    await page.keyboard.press('Enter');
    await page.keyboard.press('Shift+Tab');
    await focused(closer, 'both zoom controls remain keyboard discoverable offline');
    await page.keyboard.press('Space');
    await capture('offline-focused');
    await committed(...levels[initial]);

    offline = false;
    await page.waitForFunction(() => document.querySelector('[aria-label="Zoom in: show fewer bars"]')
      .getAttribute('aria-disabled') === 'false', null, {timeout: 15000});
    await focused(closer, 'the focused control stays focused on reconnect');
    await page.keyboard.press('Enter');
    await committed(...levels[initial - 1]);
    await capture('reconnected-keyboard');
    await page.keyboard.press('Tab');
    await page.keyboard.press('Space');
    await committed(...levels[initial]);

    assert.deepEqual(commands, [...Array(7).fill(-1), ...Array(10).fill(1), -1, -1, -1, 1, -1],
      'only enabled keyboard activations submit zoom commands');
    assert.deepEqual(problems, [], 'no page errors during keyboard zoom and reconnect');
    pass('keyboard zoom preserves focus at both ends and offline', {commands, focusChecks, liveStatus: spoken.name.value});
  } finally {
    await context.close();
    rmSync(profile, {recursive: true, force: true});
  }
}

async function measureTimelineRoom(page, ms) {
  const {passDiagnostic, ...room} = await page.evaluate(measureRoom, ms);
  const rows = passDiagnostic?.rows ?? [];
  const {costs, ...controls} = passDiagnostic?.controls ?? {};
  return {frames: rows.length, callbacks: rows.reduce((sum, row) => sum + row.callbacks, 0),
    interrupted: passDiagnostic?.interrupted ?? true,
    ...(costs && {controls, samplerMs: frameCostSummary(costs.map(costMs => ({costMs})))}),
    callbackMs: rows.length ? frameCostSummary(rows) : null,
    frameIntervalMs: {median: room.windowRaf.p50Ms, p95: room.windowRaf.p95Ms}, room};
}

// Record raw timings during the legacy running-show replay.
async function frameBudget() {
  // The Room renders only while its canvas is in the viewport. At 1440 x 900
  // the open timeline pushes it below the fold, so the viewport is tall enough
  // for both, and each measurement first checks that the Room is rendering.
  const {context, page, problems} = await launch('budget', {width: 1440, height: 1440, headed: process.env.TIMELINE_QA_HEADED === '1'});
  try {
    await page.addInitScript(installCallbackMeter);
    await ready(page);
    await page.bringToFront();
    const canvas = page.locator('#preview-panel #preview');
    await canvas.waitFor({state: 'visible'});
    await page.waitForFunction(() => document.querySelector('#preview')?.tolglowPreview?.ready,
      null, {timeout: 90000});
    const measure = async ms => {
      const visible = await page.evaluate(() => ['#preview', '#timeline-panel'].every(selector => {
        const r = document.querySelector(selector).getBoundingClientRect();
        return r.top < innerHeight && r.bottom > 0 && r.left < innerWidth && r.right > 0;
      }));
      assert.ok(visible, 'the Room and Timeline panel are both in the viewport');
      const arm = await measureTimelineRoom(page, ms);
      assert.ok(arm.room.presented.frames >= 2, 'the Room presented successive frames');
      assert.equal(arm.interrupted, false, 'the Room stayed active during the sample');
      assert.ok(arm.callbackMs, 'the document recorded complete animation frames');
      // Preserve the software-only qualification in the receipt.
      assert.deepEqual(arm.room.invalid.filter(reason => reason !== 'headless browser has no foreground display'), []);
      return {...arm, roomRendering: true};
    };
    await sleep(2000);
    const open = await measure(8000);
    await page.screenshot({path: join(output, 'timeline-room-open.png')});
    await page.locator('#timeline-panel').getByRole('button', {name: 'Hide', exact: true}).click();
    await sleep(1000);
    const hidden = await measure(8000);
    await page.screenshot({path: join(output, 'timeline-room-hidden.png')});
    await page.locator('#timeline-panel').getByRole('button', {name: 'Show', exact: true}).click();
    report.measurements.frameBudget = {viewport: '1440x1440 @1x', roomRendering: true, timelineOpen: open, timelineHidden: hidden,
      attribution: 'unmatched running-show observations'};
    assert.deepEqual(problems, [], 'no page errors');
    pass('frame cost measured with the Room open', report.measurements.frameBudget);
  } finally { await context.close(); }
}

async function matchedFrameBudget() {
  const quality = process.env.TIMELINE_QA_MATCHED_QUALITY ?? 'desktop';
  assert.ok(['mobile', 'desktop', 'high'].includes(quality), 'select a fixed Room tier');
  const runtime = readFileSync(join(control, 'matched-budget-runtime'), 'utf8').trim();
  assert.ok(runtime && (await state())['runtime-id'] === runtime, 'start the matched-budget QA host first');
  const headed = process.env.TIMELINE_QA_HEADED === '1';
  const display = process.env.TIMELINE_QA_MATCHED_DISPLAY ?? 'software';
  assert.ok(['software', 'physical'].includes(display), 'select a software smoke or physical display run');
  const physical = display === 'physical';
  assert.ok(!physical || headed, 'physical numerical attribution requires headed mode');
  const displayReceipt = process.env.TIMELINE_QA_MATCHED_DISPLAY_RECEIPT;
  assert.ok(!physical || displayReceipt, 'physical numerical attribution requires an independent display receipt path');
  const viewport = {width: 1440, height: 1920};
  const {context, page, problems, profile} = await launch('matched-budget', {...viewport, headed, reducedMotion: 'reduce'});
  const result = report.measurements.matchedFrameBudget = {fixtureRuntime: runtime, quality, viewport, headed, display, arms: []};
  const profileMarker = join(control, 'matched-budget-profile.json');
  const transport = async () => {
    const start = Date.now();
    const snapshot = await state();
    const readMs = {start, end: Date.now()};
    const clock = snapshot.transport;
    return {beat: clock.beat, bpm: clock.bpm, playing: clock['playing?'], runtime: snapshot['runtime-id'],
      pending: snapshot.schedule.upcoming.length, readMs,
      fired: snapshot.schedule.recent.filter(event => event.status === 'fired').map(event =>
        ({id: event['event-id'], beat: event['at-beat']}))};
  };
  try {
    if (physical) writeFileSync(profileMarker, JSON.stringify({profileDir: profile, fixtureRuntime: runtime}));
    await page.addInitScript(installCallbackMeter);
    await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
    await page.bringToFront();
    const panel = page.locator('#timeline-panel');
    const toggleTimeline = show => panel.getByRole('button', {name: show ? 'Show' : 'Hide', exact: true})
      .evaluate(button => button.click());
    await toggleTimeline(false);
    // The Room controls are available while its renderer starts. Apply the
    // fixed look before waiting for a frame from the software renderer.
    await page.locator('#fog-density').press('Home');
    const imageControls = page.locator('#preview-panel details.preview-film summary');
    await imageControls.evaluate(summary => summary.click(), undefined, {timeout: 90000});
    await page.getByLabel('Preview Bloom', {exact: true}).press('Home');
    await page.getByLabel('Preview Grain', {exact: true}).press('Home');
    await imageControls.evaluate(summary => summary.click());
    await page.getByLabel('Preview fixture updates', {exact: true}).selectOption('hold');
    await page.getByLabel('Preview camera', {exact: true}).selectOption('audience');
    await page.getByLabel('Room full lights', {exact: true}).selectOption('4');
    await page.getByLabel('Preview quality', {exact: true}).selectOption(quality);
    await page.evaluate(() => { document.activeElement?.blur(); window.scrollTo(0, 0); });
    await page.waitForFunction(quality => {
      const preview = document.querySelector('#preview').tolglowPreview;
      const t = preview.getTelemetry();
      if (t.failed) throw new Error(t.failed);
      return preview.ready && t.quality === quality && t.lightingMode === 'hold' && t.fogAmount === 0 && t.activeLights > 0 &&
        t.lightBudget === 4 && t.film?.bloom === 0 && t.film?.grain === 0;
    }, quality, {timeout: 90000});
    await page.evaluate(installTimelineBudgetControls);
    const warmRenderer = () => page.locator('#preview').evaluate(async canvas => {
      let frame, targetHz, stableFrames = 0;
      const deadline = performance.now() + 60000;
      while (performance.now() < deadline) {
        const telemetry = canvas.tolglowPreview.getTelemetry();
        if (telemetry.frames !== frame) {
          frame = telemetry.frames;
          stableFrames = telemetry.targetRefreshHz === targetHz ? stableFrames + 1 : 1;
          targetHz = telemetry.targetRefreshHz;
          if (stableFrames >= 3 && targetHz > 0) return;
        }
        await new Promise(resolve => setTimeout(resolve, 100));
      }
      throw new Error('Room presentation policy did not settle during warm-up');
    });

    const timelineReadout = () => panel.evaluate(element => {
      const layer = element.querySelector('.timeline-layer.interactive');
      if (!layer?.style.transform) return null;
      const {origin, centre, shift, ppb} = layer.dataset;
      const x = new DOMMatrix(layer.style.transform).m41;
      return {beat: Number(origin) + (Number(centre) - Number(shift) - x) / Number(ppb), readMs: performance.timeOrigin + performance.now(),
        events: Array.from(layer.querySelectorAll('[data-event-id][data-state]'), event =>
          ({id: event.dataset.eventId, state: event.dataset.state}))};
    });
    for (const name of timelineBudgetOrder) {
      // Invoke the product's panel control while preserving DOM focus.
      // Document focus is qualified independently of the Room's activity.
      const show = name === 'open';
      if (name !== 'hidden-before') await toggleTimeline(show);
      await panel.locator('.timeline-viewport').waitFor({state: show ? 'visible' : 'detached'});
      if (show) await waitForTimeline(page);
      if (name === 'hidden-before') await warmRenderer();
      await sleep(2000);
      const before = await transport();
      const timelineBefore = show ? await timelineReadout() : null;
      const bounds = await page.locator('#preview').evaluate(canvas => {
        const {top, left, bottom, right} = canvas.getBoundingClientRect();
        return {top, left, bottom, right, visible: top >= -1 && left >= -1 && bottom <= innerHeight + 1 && right <= innerWidth + 1};
      });
      const measurement = bounds.visible
        ? await measureTimelineRoom(page, 8000).catch(error => ({probeError: error.message}))
        : {probeError: 'Room canvas was not fully in the viewport'};
      const after = await transport();
      if (show) await sleep(300); // allow the Timeline's 250 ms sample interval
      const timeline = show ? {before: timelineBefore, after: await timelineReadout()} : undefined;
      result.arms.push({name, ...measurement, bounds, timeline, transport: {before, after}});
    }
    assert.deepEqual(problems, [], 'no page errors');
    const calibration = physical ? {profileDir: profile, samples: []} : undefined;
    if (calibration && existsSync(displayReceipt)) {
      // The independent observer may be writing its final line while the run ends.
      calibration.samples = readFileSync(displayReceipt, 'utf8').split('\n').slice(0, -1).filter(Boolean).map(line => JSON.parse(line));
    }
    if (calibration) result.calibration = calibration;
    result.comparison = compareTimelineBudget(result.arms, quality, runtime, {physical, headed, calibration});
    if (result.comparison.status === 'attributed') {
      pass('Timeline frame cost measured with matching Room controls', result.comparison);
    } else if (result.comparison.status === 'software-smoke') {
      pass('Matched Timeline and Room controls on the software smoke', result.comparison);
    } else {
      report.result = result.comparison.status;
      process.exitCode = 1;
      console.error('Timeline comparison ' + result.comparison.status + ':', result.comparison.reasons.join('; '));
    }
  } catch (error) {
    result.failureState = await page.evaluate(() => ({
      focused: document.hasFocus(), visible: !document.hidden,
      roomStatus: document.querySelector('#preview-panel .preview-status')?.textContent,
      renderer: document.querySelector('#preview')?.tolglowPreview?.getTelemetry(),
    })).catch(() => null);
    throw error;
  } finally {
    await context.close();
    if (physical) rmSync(profileMarker, {force: true});
    rmSync(profile, {recursive: true, force: true});
  }
}

async function recording() {
  // Frames come from Chrome's own screencast (DevTools protocol) and are
  // encoded with the system ffmpeg, so no Playwright video download is needed.
  const {context, page} = await launch('recording', {width: 1280, height: 720});
  const frames = join(output, 'recording-frames');
  rmSync(frames, {recursive: true, force: true});
  mkdirSync(frames, {recursive: true});
  const timings = [];
  let cdp = null;
  try {
    if (waveformStudy) await openAudioTimeline(page);
    else await ready(page);
    await page.evaluate(() => document.querySelector('#timeline-panel').scrollIntoView({block: 'start'}));
    await sleep(1000);
    cdp = await context.newCDPSession(page);
    cdp.on('Page.screencastFrame', ({data, metadata, sessionId}) => {
      const file = 'frame-' + String(timings.length).padStart(5, '0') + '.jpg';
      writeFileSync(join(frames, file), Buffer.from(data, 'base64'));
      timings.push([file, metadata.timestamp]);
      cdp.send('Page.screencastFrameAck', {sessionId}).catch(() => {});
    });
    await cdp.send('Page.startScreencast', {format: 'jpeg', quality: 90, maxWidth: 1280, maxHeight: 720, everyNthFrame: 1});
    if (waveformStudy) {
      await waitForWaveform(page, fullReference);
      await sleep(2200);
      flag('match-off', true);
      await waitForWaveform(page, liveOnly);
      await sleep(1400);
      flag('match-off', false);
      await waitForWaveform(page, fullReference);
      await sleep(2400);
    } else {
      await sleep(3000);
      const first = await snapshot(page);
      const target = first.events.filter(e => e.state === 'pending' && /-(spot|slow|period|accent|wash)$/.test(e.id) && e.chip.cx - first.now.x > 80)
        .sort((a, b) => a.chip.cx - b.chip.cx)[0];
      if (target) {
        await press(page, `#timeline-panel .timeline-event[data-event-id="${target.id}"]`, false);
        await sleep(1500);
        await page.locator('#timeline-panel .timeline-detail').getByRole('button', {name: /^Cancel event /}).click();
        await sleep(2500);
        await page.locator('#timeline-panel .timeline-detail').getByRole('button', {name: 'Close'}).click();
      }
      await setTempo(page, 96);
      await sleep(6000);
      await setTempo(page, 120);
      await sleep(3000);
    }
  } finally {
    if (cdp) await cdp.send('Page.stopScreencast').catch(() => {});
    await setTempo(page, 120).catch(() => {});
    await context.close();
  }
  // Each frame is shown until the next one arrived, as the screencast timed it.
  assert.ok(timings.length > 30, 'the screencast delivered frames: ' + timings.length);
  const list = timings.map(([file, at], index) =>
    `file '${file}'\nduration ${Math.max(0.001, ((timings[index + 1]?.[1] ?? at + 1 / 30) - at)).toFixed(4)}`);
  writeFileSync(join(frames, 'frames.txt'), list.join('\n') + `\nfile '${timings.at(-1)[0]}'\n`);
  const seconds = timings.at(-1)[1] - timings[0][1];
  const encoded = spawnSync(ffmpeg, ['-y', '-loglevel', 'error', '-f', 'concat', '-safe', '0', '-i', join(frames, 'frames.txt'),
    '-vf', 'fps=30,scale=1280:-2', '-c:v', 'libx264', '-pix_fmt', 'yuv420p', '-movflags', '+faststart', join(output, 'timeline.mp4')],
    {encoding: 'utf8'});
  assert.equal(encoded.status, 0, 'ffmpeg encoded the recording: ' + encoded.stderr);
  report.measurements.recording = {frames: timings.length, seconds, framesPerSecond: timings.length / seconds};
  pass('recording written', {file: 'timeline.mp4', ...report.measurements.recording});
}

async function desktopDiagnostics() {
  const {context, page, problems} = await launch('desktop-diagnostics', {width: 1440, height: 900, scale: 2});
  try {
    const observer = await observeState(page, context);
    await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
    await page.locator('#timeline-panel .timeline-grid .timeline-layer').waitFor({state: 'attached', timeout: 30000});
    await setTempo(page, 120);
    // If the analyzer fails to produce a boundary, motion can still be
    // measured. The geometry qualification below reports that absence.
    try {
      await page.locator('#timeline-panel .timeline-section[data-source=causal]').first().waitFor({timeout: 20000});
    } catch (error) {
      if (error.name !== 'TimeoutError') throw error;
    }
    await sleep(1500);
    const probes = [];
    for (let i = 0; i < 8; i++) {
      probes.push(await captureGeometry(page));
      await sleep(100);
    }
    const frames = await captureMotion(page, 3000);
    const {samples, faults} = await observer.evidence();
    const sources = samples.filter(sample => sample.at >= probes[0].at - 120 && sample.at <= frames.at(-1).at + 35);
    const geometry = probes.map(probe => compareGeometry(probe, sources));
    const movement = compareMotion(frames, sources);
    report.measurements.desktopDiagnostics = {geometry, movement, faults,
      // The stock phrase gate also checks predicted boundaries.
      originalPhraseGate: 'unmeasured',
      confirmedPhraseGate: geometry.some(row => row.status === 'aligned-with-owner-off-phrase') ? 'failed' :
        geometry.some(row => row.status === 'aligned-with-owner-on-phrase') ? 'passed' : 'unqualified',
      originalMovedFractionGate: movement.movedFraction === null ? 'unqualified' :
        movement.movedFraction > 0.9 ? 'passed' : 'failed'};
    // Preserve the data before assertions, including on the failing run.
    writeFileSync(join(output, 'desktop-diagnostics-trace.json'),
      JSON.stringify({probes, frames, sources, faults}, null, 2));
    await page.screenshot({path: join(output, 'desktop-diagnostics.png')});
    assert.deepEqual(faults, [], 'the observer reconstructed the acknowledged projections');
    assert.ok(geometry.every(row => row.status !== 'mismatch'), 'sections and ruler match the owner beat coordinates');
    assert.ok(geometry.some(row => row.status.startsWith('aligned-with-owner')), 'a stable owner view qualified the section comparison');
    assert.equal(movement.invalidFrames, 0, 'display frames have finite positions and increasing timestamps');
    assert.equal(movement.unpaired, 0, 'display intervals have comparable playing owner samples');
    assert.equal(movement.beyondCommit + movement.backwards, 0, 'the ruler stays forward and behind the acknowledged beat');
    assert.equal(movement.unsettled, 0, 'the ruler settles at the latest acknowledged beat when delivery stalls');
    assert.ok(movement.intermediate > 0, 'fresh samples qualified at least one rendered interpolation step');
    assert.deepEqual(problems, []);
    pass('desktop diagnostics verified owner alignment and bounded interpolation', report.measurements.desktopDiagnostics);
  } finally { await context.close(); }
}

const steps = {desktop, ipad: () => tablet('ipad-landscape-1024', 1024, 768), portrait: () => tablet('ipad-portrait-820', 820, 1180),
  phone, zoom, 'zoom-accessibility': zoomAccessibility, budget: frameBudget, 'matched-budget': matchedFrameBudget, waveform, 'waveform-legacy': waveformLegacy,
  recording, 'desktop-diagnostics': desktopDiagnostics};
try {
  for (const [name, step] of Object.entries(steps)) {
    const enabled = only ? only.split(',').includes(name) :
      !['desktop-diagnostics', 'waveform-legacy', 'matched-budget'].includes(name) && (name !== 'waveform' || waveformStudy);
    if (enabled) await step();
  }
  report.result ??= 'passed';
} catch (error) {
  report.result = 'failed';
  report.error = String(error && error.stack || error);
  process.exitCode = 1;
  console.error(error);
} finally {
  flag('match-off', false);
  flag('match-boundary', false);
  flag('feel', false);
  report.finishedAt = new Date().toISOString();
  writeFileSync(join(output, 'report.json'), JSON.stringify(report, null, 2));
}
