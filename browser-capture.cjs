const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright-core');

const [control, output, curve, revision, kind = 'fixed'] = process.argv.slice(2);
const baseline = kind === 'baseline';
const delay = ms => new Promise(resolve => setTimeout(resolve, ms));
const portFile = path.join(control, 'port');
const eventSelector = '#timeline-panel button.timeline-ramp';
const expectedLevel = {linear: 0.25, 'ease-in': 0.0625}[curve];
const target = {startBeat: 4, stopBeat: 6, endBeat: 12, expectedLevel};

async function readFileWhenReady(file, deadline = Date.now() + 180000) {
  while (Date.now() < deadline) {
    try {
      const content = await fs.readFile(file, 'utf8');
      if (content.trim()) return content;
    } catch (error) {
      if (error.code !== 'ENOENT') throw error;
    }
    await delay(50);
  }
  throw new Error('Timed out waiting for ' + file);
}

async function step(time, stop = false) {
  const request = path.join(control, 'step.edn');
  await fs.writeFile(request + '.new', '{:at ' + time + ' :pending-stop? ' + stop + '}');
  await fs.rename(request + '.new', request);
  const deadline = Date.now() + 12000;
  while (Date.now() < deadline) {
    try {
      await fs.access(request);
    } catch (error) {
      if (error.code !== 'ENOENT') throw error;
      const status = JSON.parse(await readFileWhenReady(path.join(control, 'status.json')));
      assert.equal(status['time-ms'], time);
      return status;
    }
    await delay(20);
  }
  throw new Error('Owner never acknowledged ' + time);
}

const near = (actual, expected, tolerance, message) => {
  assert.ok(Math.abs(actual - expected) <= tolerance,
    message + ' expected ' + expected + ' ± ' + tolerance + ', saw ' + actual);
};

async function geometry(page) {
  return page.evaluate(selector => {
    const button = document.querySelector(selector);
    const panel = document.querySelector('#timeline-panel');
    const outline = button.querySelector('svg.timeline-curve');
    const fill = panel.querySelector('.timeline-past .timeline-ramp-fill svg');
    const layer = button.closest('.timeline-layer');
    const dims = element => {
      const {x, y, width, height, right} = element.getBoundingClientRect();
      return {x, y, width, height, right};
    };
    const shape = svg => {
      const line = svg.querySelector('polyline');
      const points = line.points;
      const matrix = line.getScreenCTM();
      const read = index => {
        const {x, y} = points.getItem(index);
        const point = new DOMPoint(x, y).matrixTransform(matrix);
        return {x, y, screenX: point.x, screenY: point.y};
      };
      return {first: read(0), last: read(points.numberOfItems - 1),
              pointCount: points.numberOfItems, viewport: dims(svg),
              endX: svg.viewBox.baseVal.width};
    };
    const ppb = Number(layer.dataset.ppb);
    const playheadX = panel.querySelector('.timeline-now').getBoundingClientRect().x;
    const displayedBeat = Number(layer.dataset.origin) +
      (Number(layer.dataset.centre) - new DOMMatrix(getComputedStyle(layer).transform).m41) / ppb;
    return {
      state: button.dataset.state,
      eventId: button.dataset.eventId,
      title: button.title,
      zoom: panel.querySelector('.timeline-zoom').textContent,
      ppb, playheadX, displayedBeat,
      button: dims(button),
      span: dims(button.querySelector('.timeline-ramp-span')),
      outline: shape(outline),
      fill: shape(fill),
    };
  }, eventSelector);
}

async function awaitBeat(page, time) {
  const beat = time / 500;
  await page.waitForFunction(({selector, beat}) => {
    const layer = document.querySelector(selector)?.closest('.timeline-layer');
    if (!layer) return false;
    const x = new DOMMatrix(getComputedStyle(layer).transform).m41;
    const displayed = Number(layer.dataset.origin) + (Number(layer.dataset.centre) - x) / Number(layer.dataset.ppb);
    return Math.abs(displayed - beat) < 0.008;
  }, {selector: eventSelector, beat});
}

async function zoom(page, direction, bars) {
  const panel = page.locator('#timeline-panel');
  const label = direction === 'in' ? 'Zoom in: show fewer bars' : 'Zoom out: show more bars';
  await panel.getByRole('button', {name: label}).click();
  await page.waitForFunction(bars => {
    const panel = document.querySelector('#timeline-panel');
    const viewport = panel.querySelector('.timeline-viewport');
    const layer = panel.querySelector('.timeline-ramp')?.closest('.timeline-layer');
    return panel.querySelector('.timeline-zoom').textContent === '±' + bars + ' bars' &&
      layer && Math.abs(Number(layer.dataset.ppb) - viewport.clientWidth / (8 * bars)) < 0.05;
  }, bars);
}

async function shot(page, name) {
  await page.locator('#timeline-panel').screenshot({path: path.join(output, name + '.png')});
}

function verify(snapshot, owner) {
  assert.equal(snapshot.state, 'cancelled');
  assert.equal(owner.ramps.length, 1);
  const ramp = owner.ramps[0];
  assert.equal(ramp['event-id'], snapshot.eventId);
  assert.equal(ramp.state, 'cancelled');
  near(ramp['start-beat'], target.startBeat, 1e-8, 'Owner start-beat');
  near(ramp['end-beat'], target.endBeat, 1e-8, 'Owner end-beat');
  near(ramp['stopped-beat'], target.stopBeat, 1e-8, 'Owner stopped-beat');
  if (!baseline) near(ramp['stopped-value'], expectedLevel, 1e-8, 'Owner committed stop value');
  near(owner['dmx-u16'], expectedLevel * 65535, 0.51, 'Captured ArtDMX dimmer word');
  near(snapshot.span.width, (target.stopBeat - target.startBeat) * snapshot.ppb, 0.03, 'Visible ramp span');
  assert.ok(snapshot.button.width >= 44 && snapshot.button.height >= 44, '44 pixel interaction target');
  near(snapshot.displayedBeat, owner.beat, 0.008, 'Browser playhead agrees with owner');
  for (const shape of [snapshot.outline, snapshot.fill]) {
    const at = beat => snapshot.playheadX + (beat - snapshot.displayedBeat) * snapshot.ppb;
    near(shape.first.screenX, at(target.startBeat), baseline ? 3.15 : 0.10, 'Curve begins at the start beat');
    near(shape.last.screenX, at(target.stopBeat), baseline ? 3.15 : 0.10, 'Curve ends at the stop beat');
    near(1 - shape.last.y, baseline ? 1 : expectedLevel, 3e-7, 'Curve end level');
    near(shape.last.x, shape.endX, 1e-8, 'Curve ends at the SVG viewBox edge');
    assert.equal(shape.pointCount, baseline ? 17 : 5);
  }
}

async function main() {
  await fs.mkdir(output, {recursive: true});
  const port = await readFileWhenReady(portFile);
  const origin = 'http://127.0.0.1:' + port.trim();
  const browser = await chromium.launch({
    executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
    args: ['--no-sandbox', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
  });
  const errors = [];
  const previewWarnings = [];
  const report = {revision, curve, kind, browser: browser.version(), target, frames: [], errors, previewWarnings};

  try {
    const context = await browser.newContext({viewport: {width: 1440, height: 900}, hasTouch: true});
    const page = await context.newPage();
    page.on('pageerror', error => errors.push(error.message));
    page.on('console', message => {
      if (message.type() !== 'error') return;
      const summary = message.text().split('\n')[0];
      if (summary.startsWith('Tolglow preview TypeError: n is not iterable')) {
        // The optional Room preview can reject the minimal no-geometry DMX fixture.
        previewWarnings.push(summary);
      } else {
        errors.push(summary);
      }
    });
    const websockets = [];
    page.on('websocket', socket => websockets.push(socket.url()));
    const response = await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
    assert.equal(response.status(), 200);
    await page.locator('#timeline-panel .timeline-empty').waitFor();
    assert.ok(websockets.some(url => url.includes('/api/state/stream')), JSON.stringify(websockets));

    const frames = [[2250, 'running-1'], [2500, 'running-2'], [2750, 'running-3'], [2975, 'running-4']];
    await step(frames[0][0]);
    const ramp = page.locator(eventSelector);
    await ramp.waitFor();
    await awaitBeat(page, frames[0][0]);
    await zoom(page, 'in', 4);
    await zoom(page, 'in', 2);
    // Keep selection open throughout playback so the stop pops up in place.
    await ramp.tap();
    let owner;
    for (const [time, frame] of frames) {
      owner = await step(time);
      await awaitBeat(page, time);
      const measured = await geometry(page);
      assert.equal(measured.state, 'running');
      near(measured.outline.last.screenX, measured.playheadX + (target.endBeat - measured.displayedBeat) * measured.ppb,
        baseline ? 3.15 : 0.10, 'Running outline reaches the planned end beat');
      report.frames.push({name: frame, browser: measured, owner});
      if (!baseline && curve === 'linear') await shot(page, frame);
    }
    const stop = page.locator('#timeline-panel .timeline-detail').getByRole('button', {name: /^Stop ramp /i});
    await stop.waitFor({timeout: 6000});
    const post = page.waitForRequest(request => request.url() === origin + '/api/command' && request.method() === 'POST');
    const tap = stop.tap({timeout: 5000});
    const request = await post;
    assert.ok(request.postData().includes('schedule/cancel'), request.postData());
    report.stopCommand = {operation: "schedule/cancel", eventId: owner.ramps[0]["event-id"]};
    owner = await step(3000, true);
    await tap;
    await ramp.and(page.locator('[data-state=cancelled]')).waitFor();
    await awaitBeat(page, 3000);
    const atStop = await geometry(page);
    verify(atStop, owner);
    report.frames.push({name: 'stopped-at-beat-6', browser: atStop, owner});
    if (!baseline && curve === 'linear') await shot(page, 'stopped-at-beat-6');

    owner = await step(3750);
    await awaitBeat(page, 3750);
    const close = await geometry(page);
    verify(close, owner);
    assert.equal(close.zoom, '±2 bars');
    assert.equal(await stop.count(), 0, 'Cancelled ramp no longer offers the stop command');
    report.frames.push({name: 'stopped-detail', browser: close, owner});
    await shot(page, 'stopped-detail');

    await zoom(page, 'out', 4);
    await zoom(page, 'out', 8);
    const wide = await geometry(page);
    verify(wide, owner);
    assert.equal(wide.zoom, '±8 bars');
    near(close.ppb / wide.ppb, 4, 1e-8, 'Measured zoom ratio');
    assert.ok(wide.span.width < 44, 'Wide scale tests a graph narrower than the tap target');
    near(wide.button.width, 44, 0.015, 'Touch width remains 44 px at wide scale');
    const hit = await ramp.evaluate(button => {
      const span = button.querySelector('.timeline-ramp-span').getBoundingClientRect();
      const area = button.getBoundingClientRect();
      const x = (span.right + area.right) / 2;
      const y = area.y + area.height / 2;
      const hit = document.elementFromPoint(x, y);
      return {x, y, hitRamp: !!hit && button.contains(hit), pixelsPastGraph: x - span.right};
    });
    assert.ok(hit.hitRamp && hit.pixelsPastGraph > 1, JSON.stringify(hit));
    // Deselect then reselect by tapping the same real pointer position beyond the visual span.
    await page.touchscreen.tap(hit.x, hit.y);
    await page.locator('#timeline-panel .timeline-detail').waitFor({state: 'hidden'});
    await page.touchscreen.tap(hit.x, hit.y);
    const detail = page.locator('#timeline-panel .timeline-detail');
    await detail.waitFor();
    assert.equal(await detail.getAttribute('data-event-id'), wide.eventId);
    assert.match(await detail.textContent(), /Cancelled/);
    await shot(page, 'stopped-wide');
    report.frames.push({name: 'stopped-wide', browser: wide, owner, tapOutsideGraph: hit});
    assert.deepEqual(errors, [], 'Unexpected Studio errors');
    report.passed = true;
    console.log(JSON.stringify({kind, curve, revision, zooms: [close.zoom, wide.zoom], dmx: owner['dmx-u16'], hit}, null, 2));
  } finally {
    await browser.close();
    await fs.writeFile(path.join(control, 'shutdown'), '');
    await fs.writeFile(path.join(output, 'report.json'), JSON.stringify(report, null, 2) + '\n');
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
