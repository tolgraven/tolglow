// Run through tolglow.qa.cue-staging-browser. Phase "studio" stages Ember from
// its cue actions, edits the staged level twice, undoes and redoes the second
// edit and launches it. Phase "repl" finds a stage the REPL opened and edited,
// then cancels it. Phase "xy" checks one pointer sets both axes. The rapid
// launch phases verify queued edits reach immediate and scheduled instances.
import assert from 'node:assert/strict';
import {existsSync} from 'node:fs';
import {mkdir, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, directory, phase] = process.argv.slice(2);
const macChrome = '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const executablePath = process.env.CHROMIUM_PATH || (existsSync(macChrome) ? macChrome : '/usr/bin/chromium');
await mkdir(directory, {recursive: true});

async function state(page) {
  const response = await page.request.get(origin + '/api/state', {headers: {accept: 'application/json'}});
  assert.ok(response.ok());
  return response.json();
}

async function until(page, predicate, what) {
  for (let attempt = 0; attempt < 80; attempt++) {
    const show = await state(page);
    if (predicate(show)) return show;
    await new Promise(resolve => setTimeout(resolve, 100));
  }
  throw new Error('Timed out waiting for ' + what);
}

const stages = show => show['staged-cues'] || [];
const stagedLevel = show => stages(show)[0]?.params?.level;
const stageSteps = show => show['operator-history'].nodes.filter(node => node['stage-id']);

async function setLevel(card, value) {
  const slider = card.getByLabel('level for the staged cue', {exact: true});
  await slider.focus();
  await slider.fill(String(value));
  await slider.blur();
}

async function openPerform(page) {
  await page.goto(origin + '/perform');
  const cues = page.getByRole('group', {name: 'Performance sections'}).getByRole('button', {name: 'Cues', exact: true});
  if (await cues.isVisible()) await cues.click();
}

async function setPlaying(page, playing) {
  if ((await state(page)).transport['playing?'] !== playing) {
    const button = page.getByRole('button', {name: playing ? 'Play transport' : 'Pause transport', exact: true});
    await button.click();
    await until(page, s => s.transport['playing?'] === playing, playing ? 'transport play' : 'transport pause');
  }
}

async function studioPhase(page) {
  await openPerform(page);
  const pad = page.locator('#cue-grid [data-cue-id="ember"]:enabled');
  await pad.waitFor();
  await pad.focus();
  await page.keyboard.press('Shift+F10');
  const actions = page.getByRole('dialog', {name: 'Ember', exact: true});
  await actions.getByRole('button', {name: 'Stage and adjust', exact: true}).click();
  const panel = page.getByRole('region', {name: 'Staged cues'});
  const card = panel.getByRole('listitem', {name: 'Staged Ember'});
  await card.waitFor();
  await actions.waitFor({state: 'hidden'});
  let show = await until(page, s => stages(s).length === 1, 'the stage to open');
  assert.equal(show.instances.length, 0, 'a staged cue renders nothing');
  assert.ok(await card.getByRole('button', {name: 'Undo', exact: true}).isDisabled());

  await setLevel(card, 0.35);
  await until(page, s => stagedLevel(s) === 0.35 && stageSteps(s).length === 1, 'the first staged edit');
  await setLevel(card, 0.6);
  show = await until(page, s => stagedLevel(s) === 0.6 && stageSteps(s).length === 2, 'the second staged edit');
  const actors = stageSteps(show).map(node => node.actor);
  assert.deepEqual(actors, ['Studio', 'Studio']);
  await card.getByRole('button', {name: 'Undo', exact: true}).click();
  await until(page, s => stagedLevel(s) === 0.35, 'undo on the stage');
  await card.locator('output').filter({hasText: '0.35'}).waitFor();
  await card.getByRole('button', {name: 'Redo', exact: true}).click();
  show = await until(page, s => stagedLevel(s) === 0.6, 'redo on the stage');
  assert.equal(show.instances.length, 0);
  await card.locator('output').filter({hasText: '0.60'}).waitFor();
  await panel.screenshot({path: join(directory, 'staged-cue-studio.png')});

  await card.getByRole('button', {name: 'Launch now', exact: true}).click();
  show = await until(page, s => stages(s).length === 0 && s.instances.length === 1, 'the staged launch');
  assert.equal(show.instances[0]['cue-id'], 'ember');
  assert.equal(show.instances[0].params.level, 0.6);
  assert.equal(stageSteps(show).length, 0, 'the launched instance owns the staged steps');
  await panel.waitFor({state: 'hidden'});
  return {launched: show.instances[0].id, level: show.instances[0].params.level,
          history: show['operator-history'].nodes.map(node => [node.id, node.after ?? null])};
}

async function stageFromActions(page, cue, name) {
  const pad = page.locator(`#cue-grid [data-cue-id="${cue}"]:enabled`);
  await pad.waitFor();
  await pad.focus();
  await page.keyboard.press('Shift+F10');
  const actions = page.getByRole('dialog', {name, exact: true});
  await actions.getByRole('button', {name: 'Stage and adjust', exact: true}).click();
  await actions.waitFor({state: 'hidden'});
  const card = page.getByRole('region', {name: 'Staged cues'}).getByRole('listitem', {name: `Staged ${name}`});
  await card.waitFor();
  return card;
}

const stageOf = (show, cue) => stages(show).find(stage => stage['cue-id'] === cue);

async function gridPhase(page) {
  await openPerform(page);
  await page.locator('#launch-grid').selectOption('bar');
  const before = new Set((await state(page)).instances.map(instance => instance.id));

  // Launch on bar: the card waits, then the cue starts at the boundary with the staged value.
  const sage = await stageFromActions(page, 'sage', 'Sage');
  await setLevel(sage, 0.4);
  await until(page, s => stageOf(s, 'sage')?.params?.level === 0.4, 'the Sage edit');
  await setPlaying(page, false);
  await sage.getByRole('button', {name: 'Launch on bar', exact: true}).click();
  let show = await until(page, s => stageOf(s, 'sage')?.status === 'scheduled', 'the Sage grid launch');
  const due = stageOf(show, 'sage')['due-beat'];
  assert.ok(!show.instances.some(i => i['cue-id'] === 'sage'), 'Sage has not started while waiting');
  await sage.locator('.cue-stage-state').filter({hasText: 'Launches at beat'}).waitFor();
  await sage.scrollIntoViewIfNeeded();
  await sage.screenshot({path: join(directory, 'staged-cue-scheduled.png')});
  await setPlaying(page, true);
  show = await until(page, s => !stageOf(s, 'sage') && s.instances.some(i => i['cue-id'] === 'sage'), 'the Sage boundary');
  const sageInstance = show.instances.find(i => i['cue-id'] === 'sage');
  assert.equal(sageInstance.params.level, 0.4);
  assert.ok(sageInstance['started-at-beat'] >= due - 1e-6, 'it started at its boundary');

  // Cancel while the grid launch waits: nothing launches.
  const amber = await stageFromActions(page, 'amber', 'Amber');
  await setPlaying(page, false);
  await amber.getByRole('button', {name: 'Launch on bar', exact: true}).click();
  show = await until(page, s => stageOf(s, 'amber')?.status === 'scheduled', 'the Amber grid launch');
  const amberStage = stageOf(show, 'amber');
  const launchId = amberStage['launch-command-id'];
  const amberDue = amberStage['due-beat'];
  await amber.getByRole('button', {name: 'Cancel', exact: true}).click();
  await until(page, s => !stageOf(s, 'amber'), 'the Amber cancel');
  const pending = (await state(page))['pending-cue-launches'] || [];
  assert.ok(!pending.some(entry => entry['command-id'] === launchId), 'the queued launch was withdrawn');
  await setPlaying(page, true);
  show = await until(page, s => s.transport.beat > amberDue, 'transport to cross the cancelled boundary');
  assert.ok(!show.instances.some(i => i['cue-id'] === 'amber'), 'a cancelled stage never launches');
  assert.ok(show.instances.every(i => i.id === sageInstance.id || before.has(i.id)), 'Sage is the only new instance');
  await page.locator('#launch-grid').selectOption('off');
  return {sage: {level: sageInstance.params.level, dueBeat: due, startedAtBeat: sageInstance['started-at-beat']},
          amber: {launchId, dueBeat: amberDue, observedBeat: show.transport.beat},
          instances: show.instances.map(i => i['cue-id'])};
}

async function colourPhase(page) {
  await openPerform(page);
  const card = page.getByRole('region', {name: 'Staged cues'}).getByRole('listitem', {name: 'Staged Tint'});
  await card.waitFor();
  const colour = card.locator('input[type="color"]');
  await colour.waitFor();
  await colour.fill('#00ff00');
  const show = await until(page, s => JSON.stringify(stageOf(s, 'tint')?.params?.tint) === JSON.stringify([0, 1, 0]),
                          'the staged colour');
  assert.equal(stageSteps(show).length, 0, 'a colour change takes no history step');
  await page.getByRole('region', {name: 'Staged cues'}).screenshot({path: join(directory, 'staged-cue-colour.png')});
  await card.getByRole('button', {name: 'Cancel', exact: true}).click();
  await until(page, s => !stageOf(s, 'tint'), 'the Tint cancel');
  return {tint: stageOf(show, 'tint').params.tint};
}

const stagedAim = [2, 3, 4];
const editedAim = [8, 6, 4];
const editedTint = [0, 1, 0];

function aimPad(card) {
  return card.getByRole('slider', {name: 'Aim pad', exact: true});
}

async function chooseAim(pad) {
  await pad.scrollIntoViewIfNeeded();
  const {width, height} = await pad.boundingBox();
  await pad.click({position: {x: Math.round(width * 0.8), y: Math.round(height * 0.4)}});
}

async function saveResult(phase, result) {
  console.log(JSON.stringify({phase, ...result}));
  await writeFile(join(directory, `${phase}.json`), JSON.stringify(result, null, 2));
}

async function xyPhase(page) {
  await openPerform(page);
  const cue = 'qa-xy';
  const card = await stageFromActions(page, cue, 'Pad study');
  const pad = aimPad(card);
  const initial = stageOf(await state(page), cue).params.aim;
  assert.deepEqual(initial, stagedAim);
  await chooseAim(pad);
  const show = await until(page, s => stageOf(s, cue)?.params?.aim?.some((value, i) => value !== initial[i]),
                          'the XY pad edit');
  const aim = stageOf(show, cue).params.aim;
  const result = {initial, aim, expected: editedAim, launched: show.instances.some(i => i['cue-id'] === cue)};
  await saveResult('xy', result);
  await card.screenshot({path: join(directory, 'staged-cue-xy.png'), animations: 'disabled'});
  await card.getByRole('button', {name: 'Cancel', exact: true}).click();
  await until(page, s => !stageOf(s, cue), 'the pad study cancel');
  assert.deepEqual(aim, editedAim, 'one XY pointer sets both axes and leaves Z alone');
  assert.equal(result.launched, false);
}

async function rapidLaunchPhase(page, grid) {
  const cue = grid ? 'qa-grid' : 'qa-now';
  const phase = grid ? 'rapid-grid' : 'rapid-now';
  await openPerform(page);
  await page.locator('#launch-grid').selectOption(grid ? 'bar' : 'off');
  // Hold the transport until the scheduled record is observed, even if
  // the real click lands just before a bar boundary.
  if (grid) await setPlaying(page, false);
  const card = await stageFromActions(page, cue, grid ? 'Grid study' : 'Immediate study');
  const pad = aimPad(card);
  const colour = card.locator('input[type="color"]');
  const launch = card.getByRole('button', {name: grid ? 'Launch on bar' : 'Launch now', exact: true});
  const trace = [];
  const stageId = await card.getAttribute('data-stage-id');
  await page.route('**/api/command', async route => {
    const body = route.request().postData() || '';
    const op = body.match(/cue-stage\/(edit|launch)/)?.[1];
    if (!op || !body.includes(stageId)) return route.continue();
    const param = op === 'edit' ? body.match(/"(aim|tint)"/)?.[1] : undefined;
    trace.push({op, param, event: 'request'});
    const response = await route.fetch();
    // Delay the real owner receipts so the test also covers an in-flight edit.
    if (op === 'edit') await new Promise(resolve => setTimeout(resolve, 150));
    const receipt = await response.text();
    const accepted = /"(?:~:)?(?:accepted|pending|fired)"/.test(receipt);
    trace.push({op, param, event: 'response', status: response.status(), accepted});
    await route.fulfill({response});
  });

  // The colour input and launch occur in the same browser task after the
  // real XY pointer release. Each action goes through its rendered handler.
  const colourInput = await colour.elementHandle();
  const launchButton = await launch.elementHandle();
  await pad.evaluate((node, {input, button}) => {
    node.addEventListener('pointerup', () => {
      const start = performance.now();
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value').set.call(input, '#00ff00');
      input.dispatchEvent(new Event('input', {bubbles: true}));
      input.dispatchEvent(new Event('change', {bubbles: true}));
      button.click();
      document.documentElement.dataset.editToLaunchMs = String(performance.now() - start);
    }, {once: true});
  }, {input: colourInput, button: launchButton});
  await chooseAim(pad);
  const elapsed = await page.locator('html').getAttribute('data-edit-to-launch-ms');
  let scheduled;
  let show;
  try {
    if (grid) {
      const waiting = await until(page, s => stageOf(s, cue)?.status === 'scheduled', 'the rapid scheduled stage');
      const stage = stageOf(waiting, cue);
      const status = card.locator('.cue-stage-state').filter({hasText: 'Launches at beat'});
      await status.waitFor();
      scheduled = {dueBeat: stage['due-beat'], params: stage.params, statusText: await status.textContent()};
      assert.ok(!waiting.instances.some(i => i['cue-id'] === cue), 'the paused grid does not start the cue');
      await setPlaying(page, true);
    }
    show = await until(page, s => !stageOf(s, cue) && s.instances.some(i => i['cue-id'] === cue),
                       'the rapid ' + (grid ? 'grid launch' : 'immediate launch'));
  } catch (error) {
    await saveResult(phase, {elapsedMs: elapsed, staged: stageOf(await state(page), cue), scheduled, trace});
    throw error;
  } finally {
    await page.unrouteAll({behavior: 'wait'});
  }
  const instance = show.instances.find(i => i['cue-id'] === cue);
  const result = {elapsedMs: elapsed === null ? null : Number(elapsed), aim: instance.params.aim,
                  tint: instance.params.tint, scheduled, startedAtBeat: instance['started-at-beat'], trace};
  await saveResult(phase, result);
  assert.ok(result.elapsedMs !== null && result.elapsedMs < 80, 'launch is pressed before the edit timer can flush');
  assert.deepEqual(result.aim, editedAim, 'launch keeps both edited XY axes');
  assert.deepEqual(result.tint, editedTint, 'launch keeps the unflushed colour');
  const launchIndex = trace.findIndex(entry => entry.op === 'launch' && entry.event === 'request');
  // Studio settles an edit from the owner's HTTP reply or from the receipt the
  // show pushes on the stream, whichever arrives first (83897060), so the
  // delayed HTTP replies above may land after the launch request. Both edits
  // must still be sent first, and the launched values above prove the owner
  // applied them before the launch.
  const edits = trace.slice(0, launchIndex).filter(entry => entry.op === 'edit' && entry.event === 'request');
  assert.deepEqual(edits.map(edit => edit.param).sort(), ['aim', 'tint'], 'launch follows both staged edits');
  const receipts = trace.filter(entry => entry.op === 'edit' && entry.event === 'response');
  assert.deepEqual(receipts.map(edit => edit.param).sort(), ['aim', 'tint'], 'the owner answered both edits');
  assert.ok(receipts.every(edit => edit.status === 200 && edit.accepted), 'the owner accepted both edits');
  if (grid) {
    assert.deepEqual([scheduled.params.aim, scheduled.params.tint], [editedAim, editedTint]);
    assert.ok(result.startedAtBeat >= scheduled.dueBeat - 1e-6, 'the cue starts at the chosen boundary');
  }
}

async function replPhase(page) {
  await openPerform(page);
  const panel = page.getByRole('region', {name: 'Staged cues'});
  const card = panel.getByRole('listitem', {name: 'Staged Ice'});
  await card.waitFor();
  await card.locator('output').filter({hasText: '0.42'}).waitFor();
  assert.ok(await card.getByRole('button', {name: 'Undo', exact: true}).isEnabled(),
            'the REPL edit is the stage\'s current history step');
  await panel.screenshot({path: join(directory, 'staged-cue-from-repl.png')});
  await card.getByRole('button', {name: 'Cancel', exact: true}).click();
  const show = await until(page, s => stages(s).length === 0, 'the Studio cancel');
  await panel.waitFor({state: 'hidden'});
  return {instances: show.instances.map(instance => instance['cue-id']), steps: stageSteps(show).length};
}

// Playwright creates and cleans up the private profile under the system temp directory.
const browser = await chromium.launch({
  executablePath, headless: true,
  args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
});
try {
  const page = await browser.newPage({viewport: {width: 1440, height: 900}});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  const phases = {studio: studioPhase, grid: gridPhase, colour: colourPhase, repl: replPhase,
                  xy: xyPhase, 'rapid-now': page => rapidLaunchPhase(page, false),
                  'rapid-grid': page => rapidLaunchPhase(page, true)};
  const result = await phases[phase](page);
  assert.deepEqual(errors, []);
  if (result) await saveResult(phase, result);
} finally {
  await browser.close();
}
