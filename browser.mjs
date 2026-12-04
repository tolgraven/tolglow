import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join, resolve} from 'node:path';
import {setTimeout as wait} from 'node:timers/promises';

const require = createRequire(resolve('package.json'));
const {chromium} = require('playwright-core');
const [origin, controls, output, expected] = process.argv.slice(2);
assert.ok(['active', 'suspended'].includes(expected));
const browser = await chromium.launch({
  executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--no-sandbox', '--enable-unsafe-swiftshader']
});
const results = {expected, steps: [], pageErrors: []};
const seen = (label, sample) => {
  results.steps.push({label, ...sample});
  console.log(label, JSON.stringify(sample));
};

const sample = async (page, selector = '#preview') => page.locator(selector).evaluate(el => {
  const bounds = el.getBoundingClientRect();
  const win = el.ownerDocument.defaultView;
  const engine = el.tolglowPreview;
  return {
    top: bounds.top, bottom: bounds.bottom, height: win.innerHeight, scrollY: win.scrollY,
    documentVisible: !el.ownerDocument.hidden, focused: el.ownerDocument.hasFocus(),
    gateFocused: engine?.activity?.focused,
    active: engine?.getTelemetry().visible, thread: engine?.getTelemetry().thread, ready: engine?.ready,
    accepted: el.__acceptedBitmaps ?? null
  };
});

const until = async (label, read, check, timeout = 15000) => {
  const deadline = Date.now() + timeout;
  do {
    const value = await read();
    if (check(value)) return value;
    await wait(75);
  } while (Date.now() < deadline);
  throw Error(label + ': ' + JSON.stringify(await read()));
};

const countBitmaps = canvas => canvas.evaluate(el => {
  const context = el.tolglowPreview.presenter;
  if (!context || typeof context.transferFromImageBitmap !== 'function') {
    throw Error('Expected Chromium bitmaprenderer presentation');
  }
  const present = context.transferFromImageBitmap.bind(context);
  el.__acceptedBitmaps = 0;
  context.transferFromImageBitmap = bitmap => {
    present(bitmap);
    if (bitmap) el.__acceptedBitmaps++;
  };
});

const scrollTop = (page, behavior = 'instant') => page.evaluate(behavior => window.scrollTo({top: 0, behavior}), behavior);
const offscreen = s => s.top >= s.height;
const inView = s => s.top < s.height && s.bottom > 0;
const show = (page, selector = '#preview') => page.locator(selector).scrollIntoViewIfNeeded();
const setHidden = (page, hidden) => page.evaluate(hidden => {
  if (hidden) Object.defineProperty(document, 'hidden', {configurable: true, value: true});
  else delete document.hidden;
  document.dispatchEvent(new Event('visibilitychange'));
}, hidden);
const owner = (canvas, detail) => canvas.evaluate((el, detail) => {
  el.dispatchEvent(new CustomEvent('tolglow-preview-external', {detail}));
}, detail);
const sendFocus = (page, focused) => page.evaluate(focused => {
  window.dispatchEvent(new Event(focused ? 'focus' : 'blur'));
}, focused);

async function recordScroll(popup) {
  const session = await popup.context().newCDPSession(popup);
  const frames = [];
  session.on('Page.screencastFrame', ({data, sessionId}) => {
    frames.push({data, time: performance.now()});
    session.send('Page.screencastFrameAck', {sessionId}).catch(() => {});
  });
  await session.send('Page.startScreencast', {format:'jpeg', quality:82, maxWidth:900, maxHeight:600, everyNthFrame:3});
  return async () => {
    await session.send('Page.stopScreencast');
    await session.detach();
    assert.ok(frames.length >= 4, 'Expected a sequence of popup screencast frames');
    const dir = join(output, 'scroll-frames');
    await mkdir(dir, {recursive:true});
    const clips = [];
    for (const [index, frame] of frames.entries()) {
      const file = index + '.jpg';
      const duration = Math.max(0.04, Math.min(1.15, index === frames.length - 1 ? 1.15 : (frames[index + 1].time - frame.time) / 1000));
      await writeFile(join(dir, file), Buffer.from(frame.data, 'base64'));
      clips.push("file '" + file + "'\nduration " + duration);
    }
    clips.push("file '" + (frames.length - 1) + ".jpg'");
    await writeFile(join(dir, 'scroll.ffconcat'), clips.join('\n') + '\n');
  };
}

try {
  const page = await browser.newPage({viewport: {width:1280, height:800}});
  page.setDefaultTimeout(15000);
  page.context().on('page', child => child.on('pageerror', error => results.pageErrors.push(error.message)));
  page.on('pageerror', error => results.pageErrors.push(error.message));
  await page.goto(origin + '/perform');
  await page.getByRole('button', {name:'Open Perform in its own window', exact:true}).waitFor();
  const popupPromise = page.waitForEvent('popup');
  await page.getByRole('button', {name:'Open Perform in its own window', exact:true}).click();
  const popup = await popupPromise;
  await popup.bringToFront();
  await popup.setViewportSize({width:1180, height:680});
  const canvas = popup.locator('#preview');
  await canvas.waitFor({state:'attached'});
  await scrollTop(popup);
  const initial = await until('Expected an initialized, below-fold popup canvas', () => sample(popup), s => s.active !== undefined && offscreen(s));
  assert.equal(initial.documentVisible, true);

  await show(popup);
  const visible = await until('Room did not start', () => sample(popup), s => inView(s) && s.active && s.ready, 50000);
  seen('Room scrolled into the detached viewport', visible);
  await countBitmaps(canvas);
  await until('Visible Room stopped presenting', () => sample(popup), s => s.accepted > 0);
  await popup.screenshot({path:join(output, 'room-visible.png')});

  const stopRecording = process.env.TOL_ROOM_RECORD === '1' ? await recordScroll(popup) : null;
  if (stopRecording) await wait(500);
  await scrollTop(popup, stopRecording ? 'smooth' : 'instant');
  const before = await until('Unexpected activity or geometry after scrolling to the top', () => sample(popup),
    s => offscreen(s) && s.scrollY === 0 && s.active === (expected === 'active'));
  assert.equal(before.documentVisible, true);
  const after = expected === 'active'
    ? await until('Offscreen master preview did not present a bitmap', () => sample(popup), s => s.accepted > before.accepted)
    : await wait(900).then(() => sample(popup));
  assert.equal(offscreen(after), true);
  assert.equal(after.active, expected === 'active');
  if (expected === 'suspended') assert.equal(after.accepted, before.accepted);
  const acceptedDuringCheck = after.accepted - before.accepted;
  seen('Room below the detached viewport', {...after, acceptedDuringCheck});
  await popup.screenshot({path:join(output, 'room-below-fold.png')});

  if (expected === 'suspended') {
    // Drive the real engine's output-owner event boundary in the popup.
    for (const [name, start, stop] of [
      ['AirPlay', {owner:'airplay', active:true}, {owner:'airplay', active:false}],
      ['PiP', true, false],
      ['Another external', {owner:'another-output', active:true}, {owner:'another-output', active:false}]
    ]) {
      await setHidden(popup, true);
      assert.equal((await sample(popup)).active, false);
      const startCount = (await sample(popup)).accepted;
      await owner(canvas, start);
      seen(name + ' owner keeps a hidden, offscreen canvas active', await until(
        name + ' did not permit hidden rendering', () => sample(popup),
        s => offscreen(s) && !s.documentVisible && s.active && s.accepted > startCount));
      await owner(canvas, stop);
      assert.equal((await sample(popup)).active, false);
      await setHidden(popup, false);
      assert.equal((await sample(popup)).active, false);
    }
  }

  const beforeResume = (await sample(popup)).accepted;
  if (stopRecording) {
    await popup.evaluate(top => window.scrollTo({top, behavior:'smooth'}), visible.scrollY);
    await until('Return scroll did not settle', () => sample(popup), s => s.scrollY === visible.scrollY);
    await wait(500);
    await stopRecording();
  } else await show(popup);
  await page.bringToFront();
  // Headless Chromium gives both windows focus. Deliver the popup's blur
  // signal explicitly while keeping the actual scrolling and renderer.
  await sendFocus(popup, false);
  seen('Returning to Room resumes while the opener has focus', await until('Room did not resume with opener focused', async () => ({
    ...await sample(popup),
    openerFocused: await page.evaluate(() => document.hasFocus())
  }), s => inView(s) && s.active && s.accepted > beforeResume && s.openerFocused && !s.gateFocused));
  await popup.screenshot({path:join(output, 'room-resumed.png')});
  await setHidden(popup, true);
  assert.equal((await sample(popup)).active, false);
  await setHidden(popup, false);
  assert.equal((await sample(popup)).active, true);
  await popup.close();

  await page.bringToFront();
  await show(page);
  seen('Closing detached Perform restores docked Room', await until('Docked canvas did not become active', () => sample(page), s => inView(s) && s.active && s.ready, 50000));
  await scrollTop(page);
  seen('Docked Room also suspends below the viewport', await until('Docked canvas did not suspend', () => sample(page), s => offscreen(s) && !s.active));
  await show(page);
  await until('Docked canvas did not resume', () => sample(page), s => inView(s) && s.active);
  await sendFocus(page, false);
  assert.equal((await sample(page)).active, false);
  await sendFocus(page, true);
  assert.equal((await sample(page)).active, true);

  const standalone = page.waitForEvent('popup');
  await page.getByRole('button', {name:'Open the Room in its own window', exact:true}).click();
  const room = await standalone;
  await room.locator('#preview').waitFor({state:'attached'});
  await until('Stand-alone Room did not initialize', () => sample(room), s => s.gateFocused !== undefined);
  await page.bringToFront();
  await sendFocus(room, false);
  seen('Stand-alone Room stays active while the opener has focus', await until('Stand-alone Room did not render with opener focused', async () => ({
    ...await sample(room),
    openerFocused: await page.evaluate(() => document.hasFocus())
  }), s => inView(s) && s.active && s.ready && s.openerFocused && !s.gateFocused, 50000));
  await room.close();
  await page.locator('#preview').waitFor({state:'attached'});

  assert.deepEqual(results.pageErrors, []);
  results.result = 'pass';
} catch (error) {
  console.error(error);
  results.result = 'fail';
  results.error = String(error.stack || error);
  process.exitCode = 1;
} finally {
  await browser.close();
  await writeFile(join(controls, 'stop'), '');
  await writeFile(join(output, 'browser-report.json'), JSON.stringify(results, null, 2) + '\n');
}
