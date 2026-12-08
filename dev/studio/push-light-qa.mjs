// The Push panel's light editor (#1441) against a captured Push 3: add the
// Push panel, switch it to Light, give Play a custom animation (a new stop,
// a colour, stepped timing), check the CSS view, save, and read back from
// the host that the show stored it and the Push wrote the animation's
// colours into its palette slot. Then the same panel at tablet and phone
// widths. Screenshots go to the output directory.
//
//   $W/bin/repl run tolglow.qa.push-light-studio 4540 target/qa/push-light &
//   node dev/studio/push-light-qa.mjs http://127.0.0.1:4540 target/qa/push-light
//
// Preview only: the host's MIDI and display are in memory.
import assert from 'node:assert/strict';
import {access, mkdir, readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin = 'http://127.0.0.1:4540', directory = 'target/qa/push-light'] = process.argv.slice(2);
await mkdir(directory, {recursive: true});
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const browser = await chromium.launch({executablePath, headless: true});
const errors = [];

async function open(viewport) {
  const context = await browser.newContext({viewport: {width: viewport.width, height: viewport.height},
                                            hasTouch: viewport.touch, isMobile: viewport.touch && viewport.width < 600,
                                            deviceScaleFactor: 2});
  const page = await context.newPage();
  page.on('pageerror', e => errors.push(viewport.name + ': ' + e.message));
  page.on('console', m => { if (m.type() === 'error' && !/favicon|ERR_CONNECTION/.test(m.text())) errors.push(viewport.name + ' console: ' + m.text()); });
  await page.goto(origin + '/', {waitUntil: 'domcontentloaded'});
  await page.waitForFunction(() => document.querySelector('#connection-label')?.textContent === 'Studio connected', null, {timeout: 60000});
  // Each context starts with the built-in layout: add the Push panel.
  await page.locator('#edit-layout').click();
  await page.locator('#layout-add-push').click();
  await page.locator('#layout-done').click();
  const panel = page.locator('.push-mirror');
  await panel.waitFor({timeout: 20000});
  await panel.evaluate(e => e.scrollIntoView({block: 'start', behavior: 'instant'}));
  return {context, page, panel};
}

// re-frame renders on the next animation frame: wait for a condition.
async function until(check, what) {
  for (let i = 0; i < 100; i++) { if (await check()) return; await new Promise(r => setTimeout(r, 50)); }
  throw new Error('Timed out: ' + what);
}

// The layout's "Saved" toast covers the bottom of the window for a few seconds.
async function shot(page, name, scrollTo) {
  await page.waitForFunction(() => !document.querySelector('#toast')?.textContent, null, {timeout: 15000}).catch(() => {});
  if (scrollTo) await page.locator(scrollTo).evaluate(e => e.scrollIntoView({block: 'end', behavior: 'instant'}));
  await page.locator('#view-perform [data-panel="push"]').screenshot({path: join(directory, name), animations: 'disabled'});
}

// ---- Desktop: edit and save.
{
  const {context, page, panel} = await open({name: 'desktop', width: 1440, height: 900, touch: false});
  const play = panel.locator('.push-mirror__key[data-button="play"]');
  await page.getByRole('button', {name: 'Light', exact: true}).click();
  await play.click();
  const editor = page.locator('.push-light');
  assert.equal(await editor.locator('.push-light__title').textContent(), 'Play');
  assert.equal(await play.getAttribute('aria-pressed'), 'true', 'the picked key reads as selected');
  // Picking a built-in preset's stop with a click leaves the preset as it is.
  await editor.getByRole('button', {name: 'Pulse', exact: true}).click();
  const pulseStop = editor.locator('.push-light__stop').nth(1);
  await pulseStop.evaluate(e => e.scrollIntoView({block: 'center', behavior: 'instant'}));
  await pulseStop.click();
  await until(async () => await pulseStop.getAttribute('aria-pressed') === 'true', 'the clicked stop is picked');
  assert.equal(await editor.getByRole('button', {name: 'Pulse', exact: true}).getAttribute('aria-pressed'), 'true', 'still Pulse');
  await editor.getByRole('button', {name: 'Custom', exact: true}).click();
  const stops = editor.locator('.push-light__stop');
  await stops.first().waitFor();
  assert.equal(await stops.count(), 3, 'Custom starts from a copy of Pulse');
  await until(async () => await play.evaluate(e => getComputedStyle(e).animationName) === 'push-light-play', 'the key runs its animation natively');

  // A stop at a quarter of the strip, made green, then stepped to the next.
  const strip = editor.locator('.push-light__strip');
  // Centred: the layout's "Saved" toast sits at the bottom of the window.
  await strip.evaluate(e => e.scrollIntoView({block: 'center', behavior: 'instant'}));
  const box = await strip.boundingBox();
  await page.mouse.click(box.x + box.width * 0.25, box.y + box.height / 2);
  await until(async () => await stops.count() === 4, 'a click on the strip adds a stop');
  const picked = editor.locator('.push-light__stop[aria-pressed="true"]');
  await until(async () => /^Stop at 25 percent/.test(await picked.getAttribute('aria-label')), 'the new stop is picked');
  await editor.getByLabel('Colour', {exact: true}).fill('#00ff88');
  await editor.getByLabel('Then, the timing to the next stop').selectOption('steps');
  await editor.getByLabel('Steps', {exact: true}).fill('12');
  await editor.getByLabel('Steps', {exact: true}).press('Enter');
  await until(async () => await editor.getByLabel('Steps', {exact: true}).inputValue() === '12', 'two-digit steps');
  await editor.getByLabel('Steps', {exact: true}).fill('2');
  await editor.getByLabel('Steps', {exact: true}).press('Enter');
  // Move the new stop a little to the right with the keyboard.
  await picked.press('ArrowRight');
  await until(async () => /^Stop at 26 percent, #00ff88/.test(await picked.getAttribute('aria-label')), 'the stop moved, green');
  await shot(page, 'desktop-strip.png', '.push-light');

  // The CSS view shows the same animation, and an edit there comes back.
  await editor.getByRole('button', {name: 'CSS', exact: true}).click();
  const css = editor.getByLabel('Light as CSS');
  const text = await css.inputValue();
  assert.match(text, /^animation: 2beats ease-in-out infinite push-play;/);
  assert.match(text, /26% \{ color: rgb\(0, 255, 136\); animation-timing-function: steps\(2, jump-end\); \}/);
  await css.fill(text.replace('2beats', '1bar'));
  await css.blur();
  await shot(page, 'desktop-css.png', '.push-light');
  await editor.getByRole('button', {name: 'Stops', exact: true}).click();
  await until(async () => await editor.getByLabel('Length value').inputValue() === '1', 'the CSS edit reached the stops view');

  // A broken edit says what is wrong and keeps the last good animation.
  await editor.getByRole('button', {name: 'CSS', exact: true}).click();
  await css.fill('animation: 1s nowhere;');
  await css.blur();
  await until(async () => /No @keyframes nowhere/.test((await editor.locator('.push-light__error').allTextContents()).join(' ')), 'the CSS error shows');
  await editor.getByRole('button', {name: 'Stops', exact: true}).click();
  await until(async () => await stops.count() === 4, 'the stops survive a broken CSS edit');

  // Drag the white stop from half way to 60 % of the strip.
  await strip.evaluate(e => e.scrollIntoView({block: 'center', behavior: 'instant'}));
  const white = stops.nth(2);
  const from = await white.boundingBox();
  const along = await strip.boundingBox();
  await page.mouse.move(from.x + from.width / 2, from.y + from.height / 2);
  await page.mouse.down();
  await page.mouse.move(along.x + along.width * 0.55, from.y + from.height / 2, {steps: 4});
  await page.mouse.move(along.x + along.width * 0.6, from.y + from.height / 2, {steps: 4});
  await page.mouse.up();
  await until(async () => /^Stop at 60 percent/.test(await white.getAttribute('aria-label')), 'the dragged stop sits at 60 %');

  await editor.getByRole('button', {name: 'Save to show'}).click();
  const state = join(directory, 'state.json');
  for (let i = 0; ; i++) {
    try { await access(state); break; } catch { if (i > 300) throw new Error('the host never saw the save'); await page.waitForTimeout(100); }
  }
  const saved = JSON.parse(await readFile(state, 'utf8'));
  assert.equal(saved.stored['push-3'].play, '1bar ease-in-out infinite push-play');
  assert.match(saved['animation-css'], /@keyframes push-play/);
  assert.ok(saved.writes.every(([slot]) => slot === 100), 'Play animates through slot 100');
  assert.ok(saved.writes.some(([, r, g, b]) => r === 0 && g === 255 && b === 136), 'the Push shows the green stop exactly');
  await page.waitForFunction(() => document.querySelector('.push-light__save')?.disabled === true, null, {timeout: 10000});
  await shot(page, 'desktop-saved.png', '.push-light');
  await context.close();
}

// ---- Tablet and phone: the saved light, editor open.
for (const viewport of [{name: 'tablet', width: 820, height: 1180, touch: true}, {name: 'phone', width: 390, height: 844, touch: true}]) {
  const {context, page, panel} = await open(viewport);
  const light = page.getByRole('button', {name: 'Light', exact: true});
  assert.equal(await light.count(), 1, viewport.name + ': the Push panel offers Light');
  {
    await light.tap();
    await panel.locator('.push-mirror__key[data-button="play"]').tap();
    await page.locator('.push-light__strip').waitFor();
    assert.equal(await page.locator('.push-light__stop').count(), 4, viewport.name + ': the saved stops load');
  }
  await shot(page, viewport.name + '.png', '.push-light');
  {
    const overflow = await page.locator('.push-light').evaluate(e => e.scrollWidth - e.clientWidth);
    assert.ok(overflow <= 1, viewport.name + ': the editor fits its panel, ' + overflow + ' px over');
  }
  await context.close();
}

await browser.close();
await writeFile(join(directory, 'stop'), '');
assert.deepEqual(errors, []);
console.log('push-light-qa passed');
