// Run against tolglow.qa.timeline with a production Studio bundle.
import assert from 'node:assert/strict';
import {mkdirSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, output] = process.argv.slice(2);
mkdirSync(output, {recursive: true});
const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH,
  args: ['--disable-dev-shm-usage']});
try {
  const page = await browser.newPage({viewport: {width: 1080, height: 640}});
  const queries = [];
  page.on('websocket', socket => socket.on('framesent', ({payload}) => {
    if (typeof payload === 'string' && payload.includes('~:queries'))
      queries.push(payload.includes('timeline/view'));
  }));
  await page.goto(origin + '/perform', {waitUntil: 'domcontentloaded'});
  const panel = page.locator('#timeline-panel');
  await panel.scrollIntoViewIfNeeded();
  await panel.getByRole('button', {name: /Zoom in/}).click();
  await page.waitForFunction(() => document.querySelector('.timeline-event'));
  const zoom = await panel.locator('.timeline-zoom').innerText();
  await panel.evaluate(el => {
    const layer = el.querySelector('.timeline-layer.interactive');
    window.timelineActivity = {writes: 0, paints: 0};
    new MutationObserver(records => window.timelineActivity.writes += records.length)
      .observe(layer, {attributes: true, attributeFilter: ['style']});
    window.originalTimelineCanvas = el.querySelector('canvas');
    const ctx = window.originalTimelineCanvas.getContext('2d');
    const clear = ctx.clearRect.bind(ctx);
    ctx.clearRect = (...args) => { window.timelineActivity.paints++; return clear(...args); };
  });
  const read = () => panel.evaluate(el => {
    const rect = el.getBoundingClientRect();
    const layer = el.querySelector('.timeline-layer.interactive');
    return {...window.timelineActivity, height: rect.height, sameCanvas: el.querySelector('canvas') === window.originalTimelineCanvas,
      clock: el.querySelector('.timeline-readout').textContent,
      visible: rect.top < innerHeight && rect.bottom > 0,
      transform: layer.style.transform, zoom: el.querySelector('.timeline-zoom').textContent};
  });
  await page.waitForFunction(() => window.timelineActivity.paints > 2);
  const active = await read();
  await page.screenshot({path: join(output, 'visible.png')});
  await panel.evaluate(el => {
    el.nextElementSibling.scrollIntoView({block: 'start'});
  });
  await page.waitForFunction(() => document.getElementById('timeline-panel').getBoundingClientRect().bottom <= 0);
  // Allow the intersection notification and the socket subscription update to settle.
  await page.waitForTimeout(750);
  const offscreenStart = await read();
  const offscreenLease = queries.at(-1);
  await page.waitForTimeout(1200);
  const offscreenEnd = await read();
  await page.screenshot({path: join(output, 'offscreen.png')});
  await panel.scrollIntoViewIfNeeded();
  await page.waitForFunction(({paints}) => window.timelineActivity.paints > paints + 2, offscreenEnd);
  const returned = await read();
  await page.screenshot({path: join(output, 'returned.png')});
  const report = {active, offscreenStart, offscreenEnd, offscreenLease, returned, queries};
  console.log(JSON.stringify(report));
  writeFileSync(join(output, 'visibility.json'), JSON.stringify(report,null,2));
  assert.equal(active.visible, true);
  assert.equal(offscreenEnd.visible, false);
  assert.equal(offscreenEnd.writes, offscreenStart.writes, 'offscreen timeline transform writes');
  assert.equal(offscreenEnd.paints, offscreenStart.paints, 'offscreen waveform paints');
  assert.equal(offscreenLease, false, 'release the last timeline query');
  assert.equal(queries.at(-1), true, 'reacquire the timeline query');
  assert.equal(returned.visible, true);
  assert.equal(returned.zoom, zoom);
  assert.equal(returned.sameCanvas, true);
  assert.notEqual(returned.clock, active.clock);
  assert.equal(offscreenEnd.height, active.height);
  assert.notEqual(returned.transform, offscreenEnd.transform);
} finally {
  await browser.close();
}
