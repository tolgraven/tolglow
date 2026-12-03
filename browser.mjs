import assert from 'node:assert/strict';
import {renameSync, writeFileSync} from 'node:fs';
import path from 'node:path';
import {chromium} from 'playwright-core';
const [origin, controls] = process.argv.slice(2);
const browser = await chromium.launch({executablePath: '/usr/bin/chromium', args: ['--no-sandbox', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
const update = data => { writeFileSync(controls + '.next', data); renameSync(controls + '.next', controls); };
const locked = '{:tracking? true :state :locked :ppm 12 :correction-ms 0.5}';
const invalid = '{:tracking? true :state :behind :ppm -12 :correction-ms 3.1}';
const historical = process.env.TOL1029_EXPECT_HISTORICAL === '1';
const expectedStopped = '+12 ppm · 0.50 ms';
const cases = [
  ['missing', ':running', 'true', 'nil', '—'],
  ['host clock', ':running', 'true', '{:tracking? false :sample-clock :host}', 'host clock'],
  ['measuring', ':running', 'true', '{:tracking? true :state :measuring :correction-ms 0.0}', 'measuring'],
  ['locked zero', ':running', 'true', '{:tracking? true :state :locked :ppm 0.0 :correction-ms 0.0}', '0 ppm · 0.00 ms'],
  ['tiny positive', ':running', 'true', '{:tracking? true :state :locked :ppm 0.2 :correction-ms 0.001}', historical ? '0 ppm · 0.00 ms' : '+0 ppm · 0.00 ms'],
  ['tiny negative', ':running', 'true', '{:tracking? true :state :locked :ppm -0.2 :correction-ms -0.001}', historical ? '0 ppm · 0.00 ms' : '-0 ppm · -0.00 ms'],
  ['unavailable locked estimate', ':running', 'true', '{:tracking? true :state :locked :correction-ms 0.0}', '—'],
  ['catching up', ':running', 'true', invalid, '-12 ppm · 3.10 ms · catching up · timing invalid'],
  ['out of bound', ':running', 'true', '{:tracking? true :state :out-of-bound :ppm 1004.2 :correction-ms -72.344}', '+1004 ppm · -72.34 ms · out of bound · timing invalid'],
  ['out of bound with missing numbers', ':running', 'true', '{:tracking? true :state :out-of-bound :ppm 1004.2}', historical ? 'out of bound · timing invalid' : '—'],
  ['locked after overflow', ':running', 'true', '{:tracking? true :state :locked :ppm 3 :correction-ms -0.01}', '+3 ppm · -0.01 ms · timing invalid', false],
  ['host after overflow', ':running', 'true', '{:tracking? false}', 'host clock · timing invalid', false],
  ['warning without estimate', ':running', 'true', 'nil', 'timing invalid', false],
  ['active lock', ':running', 'true', locked, '+12 ppm · 0.50 ms'],
  ['stopped with retained lock', ':stopped', 'false', locked, expectedStopped],
  ['error with retained lock', ':error', 'false', locked, expectedStopped],
  ['completed with retained lock', ':completed', 'false', locked, expectedStopped],
  ['active again', ':running', 'true', locked, '+12 ppm · 0.50 ms'],
];
try {
  const context = await browser.newContext({viewport: {width: 1440, height: 1000}});
  let activeRoute, blockStream = false, routedConnections = 0;
  await context.routeWebSocket(new RegExp('/api/state/stream'), async route => {
    routedConnections++;
    if (blockStream) await route.close({code: 1012, reason: 'integration fixture offline'});
    else {
      route.connectToServer();
      activeRoute = route;
    }
  });
  const page = await context.newPage();
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(origin + '/connections', {waitUntil:'domcontentloaded'});
  const value = page.locator('.audio-connection .connection-clock-drift strong');
  await value.waitFor({timeout:30000});
  for (const [label, state, running, drift, expected, valid = true] of cases) {
    update(`{:state ${state} :running? ${running} :drift ${drift} :timing-valid? ${valid}}`);
    await page.waitForFunction(([expected, state]) => {
      const panel = document.querySelector('.audio-connection');
      return panel?.querySelector('.connection-clock-drift strong')?.textContent === expected &&
        panel?.querySelector('.panel-top')?.textContent.toLowerCase().includes(state.slice(1));
    }, [expected, state], {timeout:15000});
    const caption = await value.evaluate(el => el.previousElementSibling.textContent);
    assert.equal(caption, historical && running === 'false' ? 'Last clock drift' : 'Clock drift');
    console.log(JSON.stringify({label, caption, readout:await value.textContent()}));
    if (['measuring', 'active lock', 'locked after overflow', 'catching up', 'completed with retained lock'].includes(label)) {
      await page.locator('.audio-connection').screenshot({path:path.join(process.env.CLOCK_MEDIA, label + '.png')});
    }
  }
  assert.ok(activeRoute, 'the real show WebSocket was routed');
  blockStream = true;
  await activeRoute.close({code: 1012, reason: 'integration fixture offline'});
  try {
    await page.waitForFunction(() => document.querySelector('.audio-connection .connection-clock-drift strong')?.textContent === '—');
  } catch (error) {
    console.log(JSON.stringify({label:'WebSocket disconnected check', routedConnections, panel:await page.locator('.audio-connection .panel-top').textContent(), readout:await value.textContent(), errors}));
    throw error;
  }
  console.log(JSON.stringify({label:'WebSocket disconnected with retained lock', readout:await value.textContent()}));
  blockStream = false;
  await page.waitForFunction(() => document.querySelector('.audio-connection .connection-clock-drift strong')?.textContent === '+12 ppm · 0.50 ms');
  console.log(JSON.stringify({label:'real WebSocket reconnected', readout:await value.textContent()}));
  if (historical) {
    update('{:state :error :running? false :drift {:tracking? true :state :out-of-bound :ppm 1004.2 :correction-ms -72.344}}');
    await page.waitForFunction(() => document.querySelector('.audio-connection .connection-clock-drift strong')?.textContent === '+1004 ppm · -72.34 ms · out of bound · timing invalid');
    for (const width of [1440, 834, 390]) {
      await page.setViewportSize({width, height:1000});
      const overflow = await value.evaluate(el => [el.scrollWidth - el.clientWidth, el.parentElement.scrollWidth - el.parentElement.clientWidth]);
      assert.deepEqual(overflow, [0, 0]);
      if (width === 390) await page.locator('.audio-connection').screenshot({path:path.join(process.env.CLOCK_MEDIA, 'phone.png')});
      console.log(JSON.stringify({label:'historical typography fits', width}));
    }
  }
  assert.deepEqual(errors, []);
} finally { await browser.close(); }
