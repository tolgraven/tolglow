// Chromium emits trusted DOM events for these simulated trackpad and touch inputs.
import assert from 'node:assert/strict';
import {rmSync} from 'node:fs';
import {join} from 'node:path';
import {setTimeout as sleep} from 'node:timers/promises';

const spreadOffsets = [36, 42, 50, 56, 64];

async function gestureInput(page, cdp, lanes, touch) {
  await page.evaluate(types => {
    window.timelineQaGestureEvents = [];
    for (const type of types) document.addEventListener(type, event => {
      window.timelineQaGestureEvents.push({type, trusted: event.isTrusted, cancelable: event.cancelable,
        prevented: event.defaultPrevented, inLanes: !!event.target.closest?.('.timeline-lanes'),
        ctrl: event.ctrlKey, touches: event.touches?.length});
    }, {passive: true});
  }, touch ? ['touchstart', 'touchmove', 'touchend'] : ['wheel']);

  const lanePoint = async () => {
    await lanes.scrollIntoViewIfNeeded();
    const {x, y, width, height} = await lanes.boundingBox();
    const point = {x: x + width / 2, y: y + Math.min(height / 2, 90)};
    assert.ok(await lanes.evaluate((el, {x, y}) => el.contains(document.elementFromPoint(x, y)), point),
      'the gesture center hits the timeline lanes');
    return point;
  };
  const setTouch = (point, type, offsets) => cdp.send('Input.dispatchTouchEvent', {
    type, touchPoints: offsets.map((offset, id) => ({x: point.x + offset, y: point.y, id})),
  });
  const touchStart = async (point, offset) => {
    await setTouch(point, 'touchStart', [-offset]);
    await setTouch(point, 'touchStart', [-offset, offset]);
  };
  const touchMoves = async (point, offsets) => {
    for (const offset of offsets) await setTouch(point, 'touchMove', [-offset, offset]);
    await setTouch(point, 'touchEnd', []);
  };
  const gesture = async (spread, point = null) => {
    point ??= await lanePoint();
    if (touch) {
      await touchStart(point, spread ? 32 : 64);
      await touchMoves(point, spread ? spreadOffsets : [56, 50, 42, 36, 32]);
    } else {
      await cdp.send('Input.synthesizePinchGesture', {
        ...point, scaleFactor: spread ? 2 : 0.55, relativeSpeed: 750, gestureSourceType: 'mouse',
      });
    }
  };
  const readEvents = () => page.evaluate(() => window.timelineQaGestureEvents.splice(0));
  return {lanePoint, touchStart, touchMoves, gesture, readEvents};
}

async function readWindow(page, bars, browserZoom) {
  const read = await page.waitForFunction(({bars, browserZoom}) => {
    const panel = document.querySelector('#timeline-panel');
    const viewport = panel.querySelector('.timeline-viewport');
    const ppb = Number(panel.querySelector('.timeline-grid .timeline-layer')?.dataset.ppb);
    const browserScale = visualViewport.scale;
    if (panel.querySelector('.timeline-zoom').textContent !== '±' + bars + ' bars' ||
        Math.abs(ppb * 8 * bars - viewport.clientWidth) > 1 || !ppb ||
        (browserZoom === true && browserScale <= 1.25) ||
        (browserZoom === false && Math.abs(browserScale - 1) >= 0.01)) return null;
    const view = viewport.getBoundingClientRect();
    const now = panel.querySelector('.timeline-now').getBoundingClientRect();
    return {bars, browserScale, centerPx: now.x - (view.x + view.width / 2)};
  }, {bars, browserZoom}, {timeout: 10000});
  return read.jsonValue();
}

async function checkZoomGesture(device, {launch, origin, output, decodeCommand, measurements}) {
  const touch = device === 'touch';
  const {context, page, problems, profile} = await launch('zoom-' + device,
    touch ? {width: 390, height: 844, touch, mobile: true} : {width: 1200, height: 900});
  const commands = [];
  const samples = [];
  measurements[device] = samples;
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
        const command = decodeCommand(JSON.parse(request.postData()));
        if (command.op === 'timeline/zoom') commands.push(command.steps);
      }
    });
    await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
    const panel = page.getByRole('region', {name: 'Musical timeline'});
    const lanes = panel.locator('.timeline-lanes');
    const closer = panel.getByRole('button', {name: 'Zoom in: show fewer bars'});
    await lanes.scrollIntoViewIfNeeded();
    const waitForReady = () => page.waitForFunction(() => document.querySelector('[aria-label="Zoom in: show fewer bars"]')
      ?.getAttribute('aria-disabled') === 'false', null, {timeout: 15000});
    await waitForReady();
    const cdp = await context.newCDPSession(page);
    const {lanePoint, touchStart, touchMoves, gesture, readEvents} = await gestureInput(page, cdp, lanes, touch);
    const disconnect = async () => {
      offline = true;
      connection.socket.close({code: 1001, reason: 'timeline offline check'});
      connection.server.close({code: 1001, reason: 'timeline offline check'});
      await panel.getByRole('status').filter({hasText: 'Showing the previous sample'}).waitFor({timeout: 10000});
      assert.ok(await closer.isDisabled());
    };
    const reconnect = async () => {
      offline = false;
      await waitForReady();
    };
    const record = async (name, bars, {browserZoom = false, still = false} = {}) => {
      const view = await readWindow(page, bars, browserZoom).catch(async error => {
        const events = await readEvents();
        const state = await page.evaluate(() => ({
          window: document.querySelector('.timeline-zoom')?.textContent,
          browserScale: visualViewport.scale,
        }));
        throw new Error(`${device} ${name}: ${JSON.stringify({state, commands, events})}`, {cause: error});
      });
      const events = await readEvents();
      assert.ok(Math.abs(view.centerPx) <= 1.5, name + ': the Now marker stays centered');
      assert.ok(events.every(event => event.trusted), name + ': Chromium delivered trusted input');
      samples.push({name, ...view, events: events.length,
        prevented: events.filter(event => event.prevented).length, commands: [...commands]});
      if (still) await panel.screenshot({path: join(output, `zoom-${device}-${name}.png`)});
      return events;
    };
    const expectTimeline = async (name, bars) => {
      const events = await record(name, bars, {still: true});
      assert.ok(events.some(event => event.inLanes && event.prevented &&
        (touch ? event.type === 'touchmove' : event.ctrl)), name + ': the lanes own the magnification');
    };
    const resetBrowserScale = async () => {
      await cdp.send('Emulation.setPageScaleFactor', {pageScaleFactor: 1});
      await page.waitForFunction(() => Math.abs(visualViewport.scale - 1) < 0.01);
    };
    const expectBrowser = async (name, bars, inLanes) => {
      const events = await record(name, bars, {browserZoom: true});
      assert.ok(events.some(event => event.inLanes === inLanes), name + ': browser input hits the intended region');
      assert.ok(events.every(event => !event.prevented), name + ': the browser owns the magnification');
      if (inLanes) await page.screenshot({path: join(output, `zoom-${device}-${name}.png`)});
      await resetBrowserScale();
    };

    await record('before', 8, {still: true});
    await gesture(true);
    await expectTimeline('spread', 4);
    await gesture(false);
    await expectTimeline('pinch', 8);
    assert.deepEqual(commands, [1, -1]);

    if (!touch) {
      const {x, y, width, height} = await closer.boundingBox();
      await gesture(true, {x: x + width / 2, y: y + height / 2});
      await expectBrowser('outside-lanes', 8, false);
    }
    if (touch) {
      const held = await lanePoint();
      await touchStart(held, 32);
      await disconnect();
      await reconnect();
      await touchMoves(held, spreadOffsets);
      const events = await record('carried-over-touch', 8, {browserZoom: null});
      assert.ok(events.some(event => event.type === 'touchstart' && event.prevented));
      const moves = events.filter(event => event.type === 'touchmove');
      assert.ok(moves.some(event => event.inLanes && event.touches === 2 && event.cancelable),
        'the held two-finger touch delivered a cancelable move inside the reconnected lanes');
      assert.ok(moves.every(event => !event.prevented));
      assert.deepEqual(commands, [1, -1], 'touches held across reconnect submit no timeline command');
      await resetBrowserScale();
    }
    await disconnect();
    if (touch) {
      const point = await lanePoint();
      await touchStart(point, 32);
      // Chromium starts magnifying only after two contacts move far enough.
      await touchMoves(point, [...spreadOffsets, 76, 90, 104]);
    } else {
      await gesture(true);
    }
    await expectBrowser('offline', 8, true);
    assert.deepEqual(commands, [1, -1], 'offline and carried-over gestures submit no timeline command');

    // Chromium's wheel events lack an end marker. Leave the recognizer's
    // 240 ms quiet period after the offline wheel sequence.
    if (!touch) await sleep(250);
    await reconnect();
    await gesture(true);
    await expectTimeline('reconnected-spread', 4);
    await gesture(false);
    await expectTimeline('reconnected-pinch', 8);
    assert.deepEqual(commands, [1, -1, 1, -1]);
    assert.deepEqual(problems, [], 'no page errors during magnification');
  } finally {
    await context.close();
    rmSync(profile, {recursive: true, force: true});
  }
}

export async function checkZoomGestures(options) {
  await checkZoomGesture('trackpad', options);
  await checkZoomGesture('touch', options);
}
