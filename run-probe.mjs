import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {execFileSync} from 'node:child_process';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {createServer} from 'node:http';
import {build} from 'esbuild';
import {chromium} from 'playwright-core';

const output = resolve(process.argv[2] ?? 'probe-report');
await mkdir(output, {recursive: true});
const pin = 'sha512-HIVhnU8R9tF2YBMXOF2x+TKt3ia+caSHGsycSqrfkd426vH/jwm7w19YQCWsA8jMQJXvAsniLYMiJaNugxUFtA==';
const digest = (algorithm, bytes, encoding) => createHash(algorithm).update(bytes).digest(encoding);
const packageFile = await readFile('postprocessing-6.39.6.tgz');
assert.equal('sha512-' + digest('sha512', packageFile, 'base64'), pin);
const bundle = await build({entryPoints: ['bloom-probe.mjs'], bundle: true, format: 'esm', platform: 'browser',
  target: ['es2022'], minify: true, write: false});
const bytes = bundle.outputFiles[0].contents;
const server = createServer((req, res) => {
  if (req.url === '/probe.mjs') {res.setHeader('Content-Type', 'text/javascript'); res.end(bytes);}
  else {res.setHeader('Content-Type', 'text/html'); res.end('<title>Room bloom pass comparison</title>');}
});
await new Promise(ok => server.listen(0, '127.0.0.1', ok));
let browser;
try {
  browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium', headless: true,
    args: ['--no-sandbox', '--use-angle=swiftshader', '--enable-unsafe-swiftshader',
      '--disk-cache-size=1', '--disable-gpu-shader-disk-cache',
      '--enable-blink-features=WebGLDrawingBufferStorage,WebGLToneMapping']});
  const page = await browser.newPage({viewport: {width: 640, height: 480}, deviceScaleFactor: 1});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  page.on('console', message => {if (message.type() === 'error') errors.push(message.text());});
  await page.goto('http://127.0.0.1:' + server.address().port);
  const mode = process.env.ROOM_PROBE_MODE ?? 'full';
  assert.ok(['impulse', 'sdr', 'clip', 'hdr', 'worker', 'full'].includes(mode), 'Unknown ROOM_PROBE_MODE');
  const metadata = {tolglow: execFileSync('git', ['-C', process.env.ROOM_SOURCE, 'rev-parse', process.env.ROOM_REF], {encoding: 'utf8'}).trim(),
    browser: browser.version(), postprocessing: '6.39.6', pin, bundleSha256: digest('sha256', bytes, 'hex')};
  const save = (name, data) => writeFile(join(output, name + '.json'), JSON.stringify({...metadata, ...data}, null, 2) + '\n');
  const fixedSetting = process.env.ROOM_BLOOM_SETTING && JSON.parse(process.env.ROOM_BLOOM_SETTING);
  let setting = fixedSetting || undefined;
  if (mode === 'impulse' || (mode === 'full' && !setting)) {
    const result = await page.evaluate(async () => (await import('/probe.mjs')).scopeIsolatedImpulse());
    await save('impulse', result);
    assert.equal(result.impulse.stock.ops.draws.length, 13);
    assert.equal(result.impulse.candidate.ops.draws.length, 11);
    assert.equal(result.impulse.eightLevelsDrawCount, 17);
    setting = result.impulse.config;
  }
  const capture = options => page.evaluate(async opts => (await import('/probe.mjs')).scopeRoom(opts), options);
  function checkLane(lane) {
    assert.equal(lane.revision, '187');
    assert.deepEqual(lane.scene, [288, 168]);
    assert.deepEqual(lane.display, [384, 224]);
    assert.equal(lane.workLight, 0);
    assert.equal(lane.disabledUsesNoDraw, true);
    assert.equal(lane.releasedCandidateTextures, 10);
    for (const row of lane.cases) {
      assert.equal(row.stockOperations.draws.length, 13);
      assert.equal(row.candidateOperations.draws.length, 11);
      assert.equal(row.repeatDisplay.changed, 0);
      assert.equal(row.repeatLinear.changed, 0);
      assert.equal(row.disabled.changed, 0);
      assert.ok(row.stockVsOff.changed > 0);
      assert.ok(row.candidateVsOff.changed > 0);
    }
  }
  if (['sdr', 'clip', 'full'].includes(mode)) {
    const clip = mode !== 'sdr';
    const {report, frames} = await capture({media: true, clip, setting});
    await save('sdr', report);
    setting ||= report.impulse.config;
    for (let i = 0; i < frames.length; i++) {
      await writeFile(join(output, `room-${String(i).padStart(2, '0')}.png`), Buffer.from(frames[i], 'base64'));
    }
    checkLane(report);
    assert.equal(new Set(frames).size, clip ? 7 : 2);
  }
  if (['hdr', 'full'].includes(mode)) {
    const {report} = await capture({extended: true, setting, quick: true});
    await save('hdr', report);
    checkLane(report);
    assert.equal(report.displayRange, 'extended');
    assert.equal(report.floatCanvas, true);
    assert.ok(report.cases[0].stockDisplay.aboveWhite > 0);
    assert.ok(report.cases[0].candidateDisplay.aboveWhite > 0);
  }
  if (['worker', 'full'].includes(mode)) {
    const {report, error} = await page.evaluate(config => new Promise((ok, fail) => {
      const peer = new Worker('/probe.mjs', {type: 'module'});
      peer.onmessage = event => {peer.terminate(); ok(event.data);};
      peer.onerror = event => {peer.terminate(); fail(new Error(event.message));};
      peer.postMessage({setting: config, quick: true});
    }), setting);
    assert.equal(error, undefined);
    await save('worker', report);
    checkLane(report);
    assert.equal(report.displayRange, 'sdr');
  }
  assert.deepEqual(errors, []);
  console.log(JSON.stringify({output, mode, setting}));
} finally {
  await browser?.close();
  await new Promise(ok => server.close(ok));
}
