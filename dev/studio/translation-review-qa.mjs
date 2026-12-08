// Browser check for Studio's translation review (#889) against
// tolglow.qa.translation-review-studio, a captured-output pars-and-strip show.
//
//   $W/bin/repl run tolglow.qa.translation-review-studio 20240 target/translation-review-qa
//   CHROMIUM_PATH=... node dev/studio/translation-review-qa.mjs http://127.0.0.1:20240 target/translation-review-qa
//
// Uses the production Studio build in headless Chrome. On Rig & space it opens
// Translation review, plans the running show onto the movers-and-pars
// reference rig, reads the decision list and the lost cue, picks another
// candidate for the back pixel role and sees it logged as the operator's
// choice, auditions the translation as a Room draft, ends it, auditions a
// recorded passage of the run record, ends it, and applies it
// as a new show document it downloads. The live show's captured packets are
// compared before, during the audition and after: none of it may change them. Writes stills and report.json, then stops
// the show. Headless desktop Chrome is not evidence for iPad Safari.
import assert from 'node:assert/strict';
import {existsSync, mkdirSync, readFileSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin = 'http://127.0.0.1:20240', work = 'target/translation-review-qa'] = process.argv.slice(2);
const output = join(work, 'out');
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
mkdirSync(output, {recursive: true});
const report = {origin, startedAt: new Date().toISOString(), checks: {}};
const pass = (name, detail = true) => { report.checks[name] = detail; console.log('ok', name); };
const sleep = ms => new Promise(done => setTimeout(done, ms));

async function state(step) {
  const file = join(work, 'state.json');
  for (let i = 0; i < 400; i++) {
    if (existsSync(file)) {
      let data = null;
      try { data = JSON.parse(readFileSync(file, 'utf8')); } catch { /* half-written; read again */ }
      if (data?.step === step) return data;
    }
    await sleep(50);
  }
  throw new Error('Harness did not reach ' + step);
}

let samples = 0;
async function sample() {
  writeFileSync(join(work, 'sample'), '');
  return state('sample-' + samples++);
}

const browser = await chromium.launch({executablePath, args: ['--use-angle=swiftshader']});
try {
  const ready = await state('ready');
  const page = await browser.newPage({viewport: {width: 1440, height: 1000}, deviceScaleFactor: 2});
  await page.goto(origin + '/rig');
  await page.addStyleTag({content: '.topbar{position:static !important}'});
  // Rig → Other rigs → Translation review is a lazy row (ui/row).
  const panel = page.locator('#row-rig-translation-review');
  await panel.locator('.row__head').click();
  const before = await sample();
  assert.ok(before.count > ready.count, 'the live show keeps sending packets');

  await panel.getByRole('button', {name: 'Plan onto movers pars', exact: true}).click();
  await panel.locator('.translation-review-results').waitFor({timeout: 30000});
  const summary = await panel.locator('.translation-review-results > p').first().textContent();
  assert.match(summary, /decisions/);
  assert.match(summary, /lost/);
  pass('plan-listed', summary.trim());
  await panel.locator('.translation-review-lost').getByText('cue strip: no target heads').waitFor();
  pass('lost-cue-visible');
  await panel.scrollIntoViewIfNeeded();
  await panel.screenshot({path: join(output, 'planned.png')});

  const role = panel.locator('li[data-decision="d-role-back.pixel"]');
  await role.getByRole('combobox').selectOption('to:back.beam');
  await role.getByText(/^chose to:back\.beam; replaced/).waitFor({timeout: 15000});
  await role.getByText(/by operator · studio/).waitFor();
  pass('candidate-chosen-by-operator');
  await role.scrollIntoViewIfNeeded();
  await panel.screenshot({path: join(output, 'edited.png')});

  await panel.getByRole('button', {name: 'Audition', exact: true}).click();
  await panel.getByText(/^Auditioning wave on movers pars\. Live output is unchanged\./).waitFor({timeout: 15000});
  await page.waitForTimeout(500);
  const auditioning = await sample();
  pass('audition-staged');
  // The side-by-side look: the panel draws the live rig and the audition's target rig with the fixed-camera renderer.
  const lit = side => panel.evaluate((root, side) => {
    const canvas = root.querySelector(`canvas[data-look="${side}-foh"]`);
    const data = canvas.getContext('2d').getImageData(0, 0, canvas.width, canvas.height).data;
    let sum = 0; for (let i = 0; i < data.length; i += 4) sum += data[i] + data[i + 1] + data[i + 2];
    return {sum, status: root.querySelector(`[data-look-status="${side}"]`)?.textContent};
  }, side);
  let looks;
  for (let i = 0; i < 60; i++) {
    looks = {source: await lit('source'), target: await lit('target')};
    if (looks.source.sum > 0 && looks.target.sum > 0) break;
    await page.waitForTimeout(500);
  }
  assert.ok(looks.source.sum > 0 && looks.target.sum > 0, 'both looks drew: ' + JSON.stringify(looks));
  assert.match(looks.target.status, /^frame /);
  pass('side-by-side-look', looks);
  await panel.screenshot({path: join(output, 'auditioning.png')});
  await panel.getByRole('button', {name: 'End audition', exact: true}).click();
  await panel.getByRole('button', {name: 'Audition', exact: true}).waitFor({timeout: 15000});
  pass('audition-ended');

  // A recorded passage: the run record's takes in beats 0-16, translated.
  const passage = panel.getByRole('form', {name: 'Recorded passage'});
  await passage.getByLabel('From beat', {exact: true}).fill('0');
  await passage.getByLabel('to beat', {exact: true}).fill('16');
  const beforePassage = await sample();
  await passage.getByRole('button', {name: 'Audition passage', exact: true}).click();
  // The run record also holds the take of the cue launched at startup.
  await panel.getByText(/^Auditioning beats 0–16 |The request failed|No take/).first().waitFor({timeout: 15000});
  const passageText = await panel.innerText();
  assert.match(passageText, /Auditioning beats 0–16 of the run record \(\d+ takes?, looping\) on movers pars\. Live output is unchanged\./, passageText);
  await sleep(500);
  const duringPassage = await sample();
  // The takes light the target rig for part of each 4 s pass: poll for it.
  let passageLook;
  for (let i = 0; i < 60; i++) {
    passageLook = await lit('target');
    if (passageLook.sum > 0) break;
    await page.waitForTimeout(100);
  }
  assert.ok(passageLook.sum > 0, 'the passage lights the target rig: ' + JSON.stringify(passageLook));
  assert.equal(duringPassage.hash, beforePassage.hash, 'live packets unchanged while the passage plays');
  await panel.screenshot({path: join(output, 'passage.png')});
  await panel.getByRole('button', {name: 'End audition', exact: true}).click();
  await panel.getByRole('button', {name: 'Audition', exact: true}).waitFor({timeout: 15000});
  pass('passage-audition', {before: beforePassage, during: duringPassage, look: passageLook});

  await panel.getByRole('button', {name: 'Apply as new show', exact: true}).click();
  const link = panel.getByRole('link', {name: 'Download translated show'});
  await link.waitFor({timeout: 15000});
  const download = await page.request.get(origin + await link.getAttribute('href'));
  assert.equal(download.status(), 200);
  assert.match(await download.text(), /tolglow-xrig\/1/, 'the document carries its translation record');
  pass('applied-as-new-show-document');

  const after = await sample();
  assert.ok(after.count > before.count, 'frames kept committing through the review');
  assert.equal(auditioning.hash, before.hash, 'the live show output is unchanged during the audition');
  assert.equal(after.hash, before.hash, 'the live show output is unchanged by planning, editing, audition and apply');
  pass('live-output-unchanged', {before, auditioning, after});

  const phone = await browser.newPage({viewport: {width: 390, height: 844}, deviceScaleFactor: 2});
  await phone.goto(origin + '/rig');
  await phone.addStyleTag({content: '.topbar{position:static !important}'});
  const small = phone.locator('#row-rig-translation-review');
  await small.locator('.row__head').click();
  await small.getByRole('button', {name: 'Plan onto movers pars', exact: true}).click();
  await small.locator('.translation-review-results').waitFor({timeout: 30000});
  await small.scrollIntoViewIfNeeded();
  await small.screenshot({path: join(output, 'phone.png')});
  pass('phone-layout');
} finally {
  report.finishedAt = new Date().toISOString();
  writeFileSync(join(output, 'report.json'), JSON.stringify(report, null, 2));
  writeFileSync(join(work, 'stop'), '');
  await browser.close();
}
