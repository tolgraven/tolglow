// Run through tolglow.qa.post-effects against the demo show (#479).
import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, directory, removeRow, replRequest] = process.argv.slice(2);
await mkdir(directory, {recursive: true});
const context = await chromium.launchPersistentContext(join(directory, 'profile'), {
  executablePath: process.env.CHROMIUM_PATH
    || (process.platform === 'darwin' ? '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome' : '/usr/bin/chromium'),
  headless: true,
  args: ['--headless=new', '--disable-dev-shm-usage', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
  viewport: {width: 1280, height: 900},
});
const page = context.pages()[0] || await context.newPage();
const errors = [];
page.on('pageerror', error => errors.push(error.message));
const commands = [];
page.on('request', request => {
  if (request.url() === origin + '/api/command') commands.push(request.postData() || '');
});
const replies = [];
page.on('response', async response => {
  if (response.url() === origin + '/api/command') replies.push(response.status() + ' ' + (await response.text()).slice(0, 300));
});
page.on('console', message => { if (message.type() === 'error') errors.push('console: ' + message.text()); });
const capture = name => page.screenshot({path: join(directory, name + '.png')});

async function state() {
  const response = await page.request.get(origin + '/api/state', {headers: {accept: 'application/json'}});
  assert.ok(response.ok());
  return response.json();
}

const value = (map, id) => map[id] ?? map[':' + id];

function emitted(snapshot, id) {
  return value(snapshot.output.values, id)['emitted-color'];
}

function saturation([r, g, b]) {
  const high = Math.max(r, g, b);
  return high > 0 ? (high - Math.min(r, g, b)) / high : 0;
}

async function until(predicate, message) {
  for (let tries = 0; tries < 80; tries++) {
    if (predicate(await state())) return;
    await page.waitForTimeout(50);
  }
  throw new Error('Timed out: ' + message + ' ' + JSON.stringify({commands, replies, errors}));
}

const running = snapshot => snapshot.instances.some(i => i['cue-id'] === 'left-out' && i.phase === 'running');

async function heldIds() {
  const {instances} = await state();
  return instances.filter(i => i['cue-id'] === 'left-out' && i.phase !== 'releasing').map(i => [i.id, i['launch-mode']]);
}

try {
  await page.goto(origin);
  const pad = page.locator('#cue-grid [data-cue-id="left-out"]');
  await pad.waitFor();
  assert.equal(await page.locator('#launch-modes button.selected').getAttribute('data-mode'), 'toggle',
               'Studio stays in toggle mode; the cue itself asks to be held');

  // The guard lifts Moon, a muddy warm white, toward its saturation floor on the right half only.
  let before = await state();
  for (let tries = 0; tries < 40 && !value(before.output.values, 'head-8'); tries++) {
    await page.waitForTimeout(100);
    before = await state();
  }
  const left = emitted(before, 'head-2');
  const right = emitted(before, 'head-7');
  assert.ok(saturation(left) < 0.3, 'Unguarded Moon is a low-saturation mix: ' + left);
  // The guard's floor curve: s + (f - s) * smoothstep(s / f), here f = 0.75.
  const t = saturation(left) / 0.75;
  const lifted = saturation(left) + (0.75 - saturation(left)) * t * t * (3 - 2 * t);
  assert.ok(Math.abs(saturation(right) - lifted) < 0.01, 'The guard lifts the right half: ' + right);
  assert.ok(saturation(right) > saturation(left) + 0.08);
  assert.ok(Math.abs(Math.max(...right) - Math.max(...left)) < 0.005, 'The guard keeps the value');
  await pad.scrollIntoViewIfNeeded();
  await capture('01-guarded-right-half');

  // Hold the blackout pad with the mouse; release it.
  const box = await pad.boundingBox();
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  const hit = await page.evaluate(({x, y}) => {
    const element = document.elementFromPoint(x, y);
    return element ? (element.closest('[data-cue-id]')?.dataset.cueId ?? element.tagName + '.' + element.className) : null;
  }, {x: box.x + box.width / 2, y: box.y + box.height / 2});
  assert.equal(hit, 'left-out', 'The pad is under the pointer');
  await page.mouse.down();
  await until(running, 'the press launches the blackout');
  const held = await heldIds();
  assert.equal(held.length, 1);
  assert.equal(held[0][1], 'held');
  await page.waitForTimeout(150);
  const dark = await state();
  for (const id of ['head-1', 'head-2', 'head-3', 'head-4']) {
    assert.deepEqual(emitted(dark, id), [0, 0, 0], id + ' is dark while held');
  }
  assert.ok(Math.max(...emitted(dark, 'head-6')) > 0.2, 'The right half keeps its light');
  await capture('02-left-half-held-dark');
  await page.mouse.up();
  await until(snapshot => !running(snapshot), 'the release ends the blackout');
  await page.waitForTimeout(150);
  const restored = await state();
  assert.ok(Math.max(...emitted(restored, 'head-2')) > 0.2, 'Release restores the left half');
  const launches = commands.filter(c => c.includes('cue/launch') && c.includes('left-out'));
  assert.equal(launches.length, 1, 'One press, one launch');
  assert.ok(launches[0].includes('held'), 'The press asks for a held launch');
  assert.equal(commands.filter(c => c.includes('instance/end')).length, 1, 'The release ends it');
  await capture('03-released');

  // A window blur, as when the operator switches away mid-press, releases the hold too.
  await page.mouse.down();
  await until(running, 'the second press launches the blackout');
  await page.evaluate(() => window.dispatchEvent(new Event('blur')));
  await until(snapshot => !running(snapshot), 'a window blur ends the blackout');
  await page.mouse.up();
  await page.waitForTimeout(150);
  assert.ok(!running(await state()), 'Releasing the mouse after the blur launches nothing');
  assert.equal(commands.filter(c => c.includes('instance/end')).length, 2, 'The blur ended the second hold');

  for (const [cueId, name] of [['left-out', 'Left blackout'], ['effect-only-out', 'Effect-only blackout']]) {
    await page.locator('#cue-grid [data-cue-id="' + cueId + '"]').focus();
    await page.keyboard.press('Shift+F10');
    const actions = page.getByRole('dialog', {name, exact: true});
    await actions.waitFor();
    assert.equal(await actions.getByRole('button', {name: 'Stage and adjust', exact: true}).count(), 0, name);
    if (cueId === 'effect-only-out') await capture('06-effect-only-blackout-actions');
    await page.keyboard.press('Escape');
    await actions.waitFor({state: 'hidden'});
  }

  const maskOnly = page.locator('#cue-grid [data-cue-id="effect-only-out"]');
  await maskOnly.hover();
  const maskStart = commands.length;
  const maskRunning = snapshot => snapshot.instances.find(i => i['cue-id'] === 'effect-only-out' && i.phase === 'running');
  await page.mouse.down();
  await until(maskRunning, 'The effect-only mask starts on pointer-down in Toggle mode');
  const maskHeld = await state();
  assert.equal(maskRunning(maskHeld)['launch-mode'], 'held');
  assert.deepEqual(emitted(maskHeld, 'head-2'), [0, 0, 0]);
  assert.ok(Math.max(...emitted(maskHeld, 'head-6')) > 0.2);
  await maskOnly.and(page.locator('[aria-pressed=true]')).waitFor();
  await capture('08-effect-only-held');
  await page.mouse.up();
  await until(snapshot => !maskRunning(snapshot) && Math.max(...emitted(snapshot, 'head-2')) > 0.2,
              'Release ends the effect-only mask and the selected head lights again');
  assert.equal(commands.slice(maskStart).filter(c => c.includes('cue/launch') && c.includes('effect-only-out')).length, 1);
  assert.equal(commands.slice(maskStart).filter(c => c.includes('instance/end')).length, 1);
  await maskOnly.and(page.locator('[aria-pressed=false]')).waitFor();
  await capture('09-effect-only-released');

  // A show edit can remove the captured pad without changing page, mode or focus.
  const maskRow = page.locator('#cue-grid [data-row="7"]');
  const removeStart = commands.length;
  await maskOnly.hover();
  await page.mouse.down();
  await until(snapshot => maskRunning(snapshot) && Math.max(...emitted(snapshot, 'head-2')) === 0,
              'The effect-only mask is held before the row goes away');
  await writeFile(removeRow, 'remove the top cue row while its pad is held');
  await maskRow.waitFor({state: 'detached'});
  await until(snapshot => !maskRunning(snapshot) && Math.max(...emitted(snapshot, 'head-2')) > 0.2,
              'Removing the pad ends the held mask before pointer-up and lights the selected head again');
  await page.mouse.up();
  assert.equal(commands.slice(removeStart).filter(c => c.includes('cue/launch') && c.includes('effect-only-out')).length, 1);
  assert.equal(commands.slice(removeStart).filter(c => c.includes('instance/end')).length, 1);

  const moon = page.locator('#cue-grid [data-cue-id="moon"]');
  await moon.focus();
  await page.keyboard.press('Shift+F10');
  const ordinaryActions = page.getByRole('dialog', {name: 'Moon', exact: true});
  await ordinaryActions.getByRole('button', {name: 'Stage and adjust', exact: true}).click();
  await ordinaryActions.waitFor({state: 'hidden'});
  await until(snapshot => snapshot['staged-cues'].some(stage => stage['cue-id'] === 'moon'),
              'the ordinary cue still stages through the real owner');
  const stage = page.locator('.cue-stage[aria-label="Staged Moon"]');
  await stage.scrollIntoViewIfNeeded();
  await capture('07-ordinary-stage');
  await stage.getByRole('button', {name: 'Cancel', exact: true}).click();
  await stage.waitFor({state: 'hidden'});

  const liveTab = page.locator('.perform-section-tabs').getByRole('button', {name: /^Live/});
  if (await liveTab.isVisible()) await liveTab.click();
  const guard = page.locator('article.live-effect-card').filter({
    has: page.getByRole('heading', {name: 'Colour guard', exact: true}),
  });
  await guard.getByRole('button', {name: 'Expand Colour guard controls', exact: true}).click();
  const floor = guard.getByRole('spinbutton', {name: 'Saturation floor exact value', exact: true});
  await floor.waitFor();
  assert.equal(Number(await floor.inputValue()), 0.75);
  await floor.fill('0');
  await floor.press('Tab');
  const guardFloor = snapshot => snapshot.instances.find(instance => instance['cue-id'] === 'guard')?.params['min-saturation'];
  await until(snapshot => guardFloor(snapshot) === 0, 'Studio writes the typed saturation floor to the owner');
  await until(snapshot => Math.abs(saturation(emitted(snapshot, 'head-7')) - saturation(emitted(snapshot, 'head-2'))) < 0.01,
              'the Studio edit removes the guard from its selected heads');
  await writeFile(replRequest, 'set guard floor from REPL');
  await until(snapshot => guardFloor(snapshot) === 0.75, 'the REPL edit reaches the owner');
  await page.waitForFunction(() => [...document.querySelectorAll('input[aria-label="Saturation floor exact value"]')]
    .some(input => input.offsetParent && Number(input.value) === 0.75));
  assert.ok(saturation(emitted(await state(), 'head-7')) > saturation(left) + 0.08);
  await floor.scrollIntoViewIfNeeded();
  await capture('05-typed-guard-roundtrip');

  // The Compose layer editor offers both colour filters with editable settings.
  await page.goto(origin + '/compose');
  await page.locator('#new-composition').click();   // the editor lives in the draft's row
  await page.locator('#slot-cue option[value=moon]').waitFor({state: 'attached'});
  await page.locator('#slot-cue').selectOption('moon');
  await page.locator('#add-slot').click();
  const slot = page.locator('.composition-slot').first();
  await slot.waitFor();
  await slot.locator('.layer-transforms summary').click();
  const add = slot.getByLabel('Add layer transform to slot 1');
  await add.selectOption('guard');
  await add.selectOption('grade');
  const transforms = slot.locator('.layer-transform');
  // Each choice re-renders the slot; wait for both rows instead of reading at once.
  await transforms.nth(1).waitFor();
  assert.equal(await transforms.count(), 2);
  assert.ok(await transforms.nth(0).getByText('Guard previous color to a palette').isVisible());
  assert.ok(await transforms.nth(1).getByText('Shade previous color').isVisible());
  assert.ok(await transforms.nth(0).getByLabel('Saturation floor').isVisible());
  await transforms.nth(0).getByLabel('Hue restriction').fill('0.7');
  await slot.scrollIntoViewIfNeeded();
  await capture('04-compose-colour-filters');

  assert.deepEqual(errors, []);
  console.log(JSON.stringify({guarded: {left, right}, held, effectOnlyHeld: true, removedPadReleased: true, stagesHidden: true, roundTripFloor: 0.75, commands: commands.length}));
} finally {
  await context.close();
}
