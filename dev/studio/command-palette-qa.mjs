// Command palette and registry keyboard bindings (#1326).
//
//   node dev/studio/command-palette-qa.mjs http://127.0.0.1:8773 target/qa/command-palette
//
// Run against the preview-only demo show (`lein run -- --port N`) from a
// production build. Headless Chromium stands in for a desktop with a keyboard
// and for a phone without one; not evidence of iPad Safari or a hardware keyboard.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const origin = process.argv[2] || 'http://127.0.0.1:8773';
const directory = process.argv[3] || 'target/qa/command-palette';
await mkdir(directory, {recursive: true});

const state = async () => (await fetch(origin + '/api/state', {headers: {accept: 'application/json'}})).json();
const blackout = async () => (await state())['blackout?'] === true;
const waitFor = async (predicate, message, ms = 5000) => {
  const deadline = Date.now() + ms;
  while (Date.now() < deadline) { if (await predicate()) return; await new Promise(r => setTimeout(r, 50)); }
  assert.fail(message);
};

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
const errors = [];
try {
  const page = await browser.newPage({viewport: {width: 1440, height: 900}, deviceScaleFactor: 2});
  page.on('pageerror', error => errors.push(String(error)));
  await page.goto(origin + '/perform');
  await page.locator('#blackout').waitFor();
  await waitFor(async () => (await page.locator('#blackout').getAttribute('aria-pressed')) !== null, 'show never connected');
  if (await blackout()) { await page.keyboard.press('b'); await waitFor(async () => !(await blackout()), 'blackout stuck on'); }

  // A desktop pointer shows key hints in the footer.
  await page.locator('#shortcut-hint').waitFor();
  const hint = await page.locator('#shortcut-hint').innerText();
  assert.match(hint, /K actions/);
  assert.match(hint, /B blackout/);

  // Ctrl-K opens the palette; typing filters; Enter runs; the palette closes.
  const palette = page.locator('#command-palette');
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.keyboard.type('blackout');
  const first = palette.locator('[role=option]').first();
  // Reagent renders on the next animation frame; wait for the filtered list.
  await waitFor(async () => (await first.locator('.palette-title').innerText()) === 'Toggle blackout',
                'blackout query did not rank Toggle blackout first');
  assert.equal(await palette.locator('input').inputValue(), 'blackout');
  assert.equal(await first.getAttribute('aria-selected'), 'true');
  assert.equal(await blackout(), false, 'typing b in the palette must not toggle blackout');
  await page.screenshot({path: join(directory, 'palette-desktop.png')});
  await page.keyboard.press('Enter');
  await palette.waitFor({state: 'detached'});
  await waitFor(blackout, 'palette Enter did not set blackout');

  // @ @ repeats the last action.
  await page.keyboard.press('@');
  await page.keyboard.press('@');
  await waitFor(async () => !(await blackout()), '@ @ did not repeat the blackout toggle');

  // Shift Shift opens it; Escape closes it.
  await page.keyboard.press('Shift');
  await page.keyboard.press('Shift');
  await palette.waitFor();
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'detached'});

  // Two Shifts too far apart do nothing.
  await page.keyboard.press('Shift');
  await page.waitForTimeout(600);
  await page.keyboard.press('Shift');
  await page.waitForTimeout(200);
  assert.equal(await palette.count(), 0, 'slow Shift Shift opened the palette');

  // A click between the Shifts (Shift-click twice to add to a selection) is not Shift Shift.
  // (Wait out the held second Shift of the slow pair first.)
  await page.waitForTimeout(500);
  await page.keyboard.press('Shift');
  await page.mouse.click(700, 20);
  await page.keyboard.press('Shift');
  await page.waitForTimeout(200);
  assert.equal(await palette.count(), 0, 'Shift, click, Shift opened the palette');

  // ? lists only bound actions, with their keys.
  await page.keyboard.press('?');
  await palette.waitFor();
  assert.equal(await palette.locator('.palette-mode').getAttribute('aria-pressed'), 'true');
  await waitFor(async () => (await palette.locator('.palette-title').allInnerTexts()).includes('Repeat last action'),
                'shortcut list did not render');
  const titles = await palette.locator('.palette-title').allInnerTexts();
  assert.ok(titles.includes('Toggle blackout'), titles.join());
  assert.ok(!titles.includes('Export show'), 'unbound action listed in shortcut mode');
  const keys = await palette.locator('[role=option]', {hasText: 'Toggle blackout'}).locator('kbd').allInnerTexts();
  assert.deepEqual(keys, ['B']);
  await page.screenshot({path: join(directory, 'palette-shortcuts.png')});
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'detached'});

  // Navigating from the palette, by keyword, and the view numbers.
  // Keys typed straight after Ctrl-K land in the palette: it renders synchronously.
  await page.keyboard.press('Control+k');
  await page.keyboard.type('rig');
  assert.equal(await palette.locator('input').inputValue(), 'rig');
  await waitFor(async () => /Rig/.test(await first.locator('.palette-title').innerText()), 'rig query did not rank Go to Rig first');
  await page.keyboard.press('Enter');
  await page.waitForURL(/\/rig$/);
  await page.waitForTimeout(300);
  await page.keyboard.press('Control+1');
  await page.waitForURL(/\/perform$/);

  // A click on the backdrop closes it.
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.mouse.click(10, 10);
  await palette.waitFor({state: 'detached'});

  // Keys typed in a text field stay there, except Ctrl-K.
  const field = page.locator('input[type=text], input:not([type])').first();
  if (await field.count()) {
    await field.focus();
    await page.keyboard.press('b');
    await page.waitForTimeout(150);
    assert.equal(await blackout(), false, 'b in a text field toggled blackout');
    await page.keyboard.press('Control+k');
    await palette.waitFor();
    await page.keyboard.press('Escape');
  }

  // q a records a macro of registry invocations; q stops; @ a replays it in order.
  await page.goto(origin + '/perform');
  await page.locator('#blackout').waitFor();
  await page.keyboard.press('q');
  await page.keyboard.press('a');
  await page.locator('#macro-recording').waitFor();
  await page.keyboard.press('b');
  await waitFor(blackout, 'b while recording did not toggle blackout');
  await page.keyboard.press('Control+3');
  await page.waitForURL(/\/rig$/);
  await waitFor(async () => /Recording @a · 2 steps/.test(await page.locator('#macro-recording').innerText()),
                'recording chip did not count 2 steps: ' + await page.locator('#macro-recording').innerText());
  await page.keyboard.press('q');
  await page.locator('#macro-recording').waitFor({state: 'detached'});
  await page.keyboard.press('Control+1');
  await page.waitForURL(/\/perform$/);
  await page.keyboard.press('@');
  await page.keyboard.press('a');
  await page.waitForURL(/\/rig$/);
  await waitFor(async () => !(await blackout()), '@a did not toggle blackout back');

  // The macro is in the palette, titled from its steps, and F2 renames it inline.
  await page.keyboard.press('Control+k');
  await page.keyboard.type('@a');
  const macroRow = palette.locator('[role=option]').first();
  await waitFor(async () => /Toggle blackout, then Go to Rig/.test(await macroRow.innerText()), 'macro not listed');
  assert.deepEqual(await macroRow.locator('kbd').allInnerTexts(), ['@a']);
  await page.keyboard.press('F2');
  const rename = palette.locator('.palette-rename');
  await rename.waitFor();
  await rename.fill('Blackout flip to rig');
  await page.keyboard.press('Enter');
  await waitFor(async () => (await palette.locator('.palette-title').allInnerTexts()).includes('Blackout flip to rig'), 'rename not applied');
  await page.screenshot({path: join(directory, 'palette-macro.png')});
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'detached'});
  // Saved in this browser: a reload keeps it.
  await page.reload();
  await page.locator('#blackout').waitFor();
  await page.keyboard.press('Control+k');
  await page.keyboard.type('flip');
  await waitFor(async () => (await palette.locator('.palette-title').allInnerTexts()).includes('Blackout flip to rig'), 'macro lost on reload');
  // Escape in the rename field cancels it.
  await page.keyboard.press('F2');
  await rename.waitFor();
  await rename.fill('oops');
  await page.keyboard.press('Escape');
  await rename.waitFor({state: 'detached'});
  assert.ok((await palette.locator('.palette-title').allInnerTexts()).includes('Blackout flip to rig'), 'Escape saved the rename');
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'detached'});
  // And the reloaded macro still runs.
  await page.keyboard.press('Control+1');
  await page.waitForURL(/\/perform$/);
  await page.keyboard.press('@');
  await page.keyboard.press('a');
  await page.waitForURL(/\/rig$/);
  await waitFor(blackout, 'reloaded @a did not toggle blackout');
  await page.keyboard.press('b');
  await waitFor(async () => !(await blackout()), 'blackout stuck after reloaded macro');

  // A count runs a macro that many times: 3@a toggles blackout three times (on).
  await page.keyboard.press('q');
  await page.keyboard.press('d');
  await page.locator('#macro-recording').waitFor();
  await page.keyboard.press('b');
  await waitFor(blackout, 'b while recording @d did not toggle blackout');
  await page.keyboard.press('q');
  await page.locator('#macro-recording').waitFor({state: 'detached'});
  await page.keyboard.press('b');
  await waitFor(async () => !(await blackout()), 'blackout stuck before 3@d');
  // 2@d turns blackout on and off again; 3@d leaves it on.
  let sawOn = false;
  const watch = setInterval(async () => { if (await blackout()) sawOn = true; }, 20);
  await page.keyboard.press('2');
  await page.keyboard.press('@');
  await page.keyboard.press('d');
  await waitFor(async () => sawOn, '2@d never turned blackout on');
  await waitFor(async () => !(await blackout()), '2@d did not toggle back off');
  clearInterval(watch);
  await page.waitForTimeout(1600);  // past the toggle intent window
  await page.keyboard.press('3');
  await page.keyboard.press('@');
  await page.keyboard.press('d');
  await waitFor(blackout, '3@d did not leave blackout on');
  await page.waitForTimeout(500);
  assert.equal(await blackout(), true, '3@d toggled an even number of times');
  await page.keyboard.press('b');
  await waitFor(async () => !(await blackout()), 'blackout stuck after 3@d');
  // 2@@ repeats b twice, the second after the first one's ack (on, then off).
  // A Shift pressed and abandoned before the count doesn't swallow it.
  await page.waitForTimeout(1600);
  await page.keyboard.press('Shift');
  await page.waitForTimeout(600);
  sawOn = false;
  const watchRepeat = setInterval(async () => { if (await blackout()) sawOn = true; }, 20);
  await page.keyboard.press('2');
  await page.keyboard.press('@');
  await page.keyboard.press('@');
  await waitFor(async () => sawOn, '2@@ never turned blackout on');
  await waitFor(async () => !(await blackout()), '2@@ did not toggle back off');
  clearInterval(watchRepeat);
  await page.waitForTimeout(500);
  assert.equal(await blackout(), false, '2@@ toggled an odd number of times');

  // A REPL evaluation while recording is a step; replay evaluates it in the background.
  const replHistory = async () => (await (await fetch(origin + '/api/repl?session-id=main', {headers: {accept: 'application/json'}})).json()).history || [];
  const marker = `(str "palette-qa-" ${Date.now()})`;
  const evaluated = async () => (await replHistory()).filter(e => e.source === marker).length;
  await page.keyboard.press('q');
  await page.keyboard.press('c');
  await page.locator('#macro-recording').waitFor();
  await page.keyboard.press('Control+`');
  const source = page.locator('#repl-source');
  await source.waitFor();
  await waitFor(async () => await source.isEnabled(), 'REPL editor not ready');
  await source.fill(marker);
  await page.keyboard.press('Control+Enter');
  await waitFor(async () => (await evaluated()) === 1, 'REPL evaluation did not run', 15000);
  await page.keyboard.press('Control+`');
  await source.waitFor({state: 'detached'});
  await waitFor(async () => /· 1 step$/m.test(await page.locator('#macro-recording').innerText()), 'REPL step not recorded', 15000);
  await page.keyboard.press('q');
  await page.locator('#macro-recording').waitFor({state: 'detached'});
  await page.keyboard.press('@');
  await page.keyboard.press('c');
  await waitFor(async () => (await evaluated()) === 2, '@c did not evaluate the REPL step', 15000);
  assert.equal(await source.count(), 0, 'replaying a REPL step opened the console');

  // Option+Enter on a row captures its new shortcut; it replaces the default,
  // survives a reload and resets with the ↺ button.
  await page.keyboard.press('Control+k');
  await page.keyboard.type('toggle blackout');
  await waitFor(async () => (await palette.locator('li.selected .palette-title').innerText()) === 'Toggle blackout', 'blackout not first');
  await page.keyboard.press('Alt+Enter');
  const capture = palette.locator('.palette-capture-key');
  await capture.waitFor();
  await page.keyboard.press('q');
  await capture.waitFor();  // reserved: still capturing
  await page.keyboard.press('x');
  await capture.waitFor({state: 'detached'});
  await waitFor(async () => (await palette.locator('li.selected .palette-keys').innerText()) === 'X', 'new key not shown');
  await page.screenshot({path: join(directory, 'palette-rebound.png')});
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'hidden'});
  await page.reload();
  await page.locator('#blackout').waitFor();
  await page.keyboard.press('b');
  await page.waitForTimeout(300);
  assert.equal(await blackout(), false, 'the old default key still fires');
  await page.keyboard.press('x');
  await waitFor(blackout, 'rebound x did not toggle blackout');
  await page.keyboard.press('x');
  await waitFor(async () => !(await blackout()), 'rebound x did not toggle back');
  await page.keyboard.press('Control+k');
  await page.keyboard.type('toggle blackout');
  await waitFor(async () => (await palette.locator('li.selected .palette-title').innerText()) === 'Toggle blackout', 'blackout not first again');
  await page.keyboard.press('Alt+Enter');
  await palette.locator('.palette-capture button').click();
  await waitFor(async () => (await palette.locator('li.selected .palette-keys').innerText()) === 'B', 'reset did not restore B');
  await page.keyboard.press('Escape');
  await palette.waitFor({state: 'hidden'});

  // The HTTP API lists owner-command actions and runs one through /api/command.
  const catalog = await (await fetch(origin + '/api/actions', {headers: {accept: 'application/json'}})).json();
  const ids = catalog.actions.map(a => a.id);
  assert.ok(ids.includes('show/blackout-set') && !ids.includes('palette/open'), ids.join());
  const live = await state();
  const invoke = body => fetch(origin + '/api/actions/invoke', {method: 'POST',
    headers: {accept: 'application/json', 'content-type': 'application/json'},
    body: JSON.stringify({epoch: live.epoch, 'show-id': live['show-id'], 'command-id': crypto.randomUUID(),
                          source: {adapter: 'web', 'session-id': 'palette-qa'}, ...body})});
  assert.equal((await invoke({id: 'show/blackout-set', args: {value: true}})).status, 200);
  await waitFor(blackout, 'API invoke did not set blackout');
  await waitFor(async () => (await page.locator('#blackout').getAttribute('aria-pressed')) === 'true', 'Studio did not show the API blackout');
  assert.equal((await invoke({id: 'show/blackout-set', args: {value: false}})).status, 200);
  await waitFor(async () => !(await blackout()), 'API invoke did not clear blackout');
  assert.equal((await invoke({id: 'palette/open'})).status, 403);
  assert.equal((await invoke({id: 'show/master-set', args: {value: 3}})).status, 422);

  // A count before a cue (#1423): "3 amber" launches the 2-bar Amber on the
  // next bar line and schedules two more runs 2 and 4 bars after it.
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.keyboard.type('3 amber');
  await waitFor(async () => (await palette.locator('[role=option]').first().locator('.palette-title').innerText()) === 'Launch Amber',
                '3 amber did not rank Launch Amber first');
  await page.keyboard.press('Enter');
  await palette.waitFor({state: 'detached'});
  const upcoming = async () => ((await state()).schedule.upcoming || []).filter(e => e['cue-id'] === 'amber' || e.op === 'cue/launch');
  await waitFor(async () => (await upcoming()).length === 2, '3 amber did not schedule two more runs', 8000);
  const beats = (await upcoming()).map(e => e['due-beat'] ?? e.due ?? e.beat).sort((a, b) => a - b);
  assert.equal(beats[1] - beats[0], 8, `runs not 2 bars apart: ${JSON.stringify(await upcoming())}`);
  assert.equal(beats[0] % 4, 0, `runs not on bar lines: ${beats}`);
  await waitFor(async () => ((await state()).instances || []).some(i => i['cue-id'] === 'amber'), 'first Amber run never started', 6000);

  // Vim-style keys (#1424): Control plays, Escape goes to Normal where b does
  // nothing, i comes back; the mode colour drives the accent.
  const accent = () => page.evaluate(() => getComputedStyle(document.documentElement).getPropertyValue('--accent').trim());
  const plainAccent = await accent();
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.keyboard.type('vim-style');
  await waitFor(async () => (await palette.locator('[role=option]').first().locator('.palette-title').innerText()) === 'Use vim-style keys',
                'vim-style query did not rank Use vim-style keys first');
  await page.keyboard.press('Enter');
  await palette.waitFor({state: 'detached'});
  const modeLine = page.locator('#vim-mode');
  await waitFor(async () => (await modeLine.count()) && (await modeLine.innerText()) === 'CONTROL', 'no CONTROL mode line');
  await page.keyboard.press('Escape');
  await waitFor(async () => (await modeLine.innerText()) === 'NORMAL', 'Escape did not enter Normal');
  const normalAccent = await accent();
  assert.notEqual(normalAccent, plainAccent, 'Normal mode did not change the accent');
  await page.screenshot({path: join(directory, 'vim-normal.png')});
  await page.keyboard.press('b');
  await page.waitForTimeout(300);
  assert.equal(await blackout(), false, 'b in Normal mode toggled blackout');
  // Leader maps: \ g c goes to Compose, \ g p back to Perform.
  await page.keyboard.press('Backslash');
  await page.keyboard.press('g');
  await page.keyboard.press('c');
  await page.waitForURL(/\/compose$/);
  await page.keyboard.press('Backslash');
  await page.keyboard.press('g');
  await page.keyboard.press('p');
  await page.waitForURL(/\/perform$/);
  await page.keyboard.press('Backslash');
  await page.keyboard.press('s');
  await page.keyboard.press('b');
  await page.waitForTimeout(300);
  assert.equal(await blackout(), false, 'Leader s b in Normal mode toggled blackout');
  await page.keyboard.press('i');
  await waitFor(async () => (await modeLine.innerText()) === 'CONTROL', 'i did not enter Control');
  await page.keyboard.press('Backslash');
  await page.keyboard.press('s');
  await page.keyboard.press('b');
  await waitFor(blackout, 'Leader s b in Control mode did not toggle blackout');
  await page.keyboard.press('b');
  await waitFor(async () => !(await blackout()), 'blackout stuck after Leader s b');
  await page.waitForTimeout(1600);  // past the toggle intent window
  await page.keyboard.press('b');
  await waitFor(blackout, 'b in Control mode did not toggle blackout');
  await page.keyboard.press('b');
  await waitFor(async () => !(await blackout()), 'blackout stuck in Control mode');
  await page.reload();
  await page.locator('#blackout').waitFor();
  await waitFor(async () => (await modeLine.count()) && (await modeLine.innerText()) === 'CONTROL', 'vim-style keys did not survive a reload');
  await modeLine.click();
  await waitFor(async () => (await modeLine.innerText()) === 'NORMAL', 'the mode line did not switch to Normal');
  await page.keyboard.press('Control+k');
  await palette.waitFor();
  await page.keyboard.type('vim-style');
  await waitFor(async () => (await palette.locator('[role=option]').first().locator('.palette-title').innerText()) === 'Use vim-style keys',
                'vim-style query did not rank Use vim-style keys first (off)');
  await page.keyboard.press('Enter');
  await palette.waitFor({state: 'detached'});
  await modeLine.waitFor({state: 'detached'});
  assert.equal(await accent(), plainAccent, 'turning vim-style keys off kept the mode accent');

  // A phone with no keyboard shows no key hints.
  const phone = await browser.newPage({viewport: {width: 390, height: 844}, hasTouch: true, isMobile: true});
  phone.on('pageerror', error => errors.push(String(error)));
  await phone.goto(origin + '/perform');
  await phone.locator('#blackout').waitFor();
  await phone.waitForTimeout(500);
  assert.equal(await phone.locator('#shortcut-hint').count(), 0, 'phone shows keyboard hints');

  assert.deepEqual(errors, []);
  console.log('command-palette-qa ok');
} finally {
  await browser.close();
}
