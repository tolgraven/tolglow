#!/usr/bin/env node
// Look renderer cost and determinism (#851), host B: a headless page the
// application owns.
//
//   CHROMIUM_PATH=... node dev/preview/room-look.mjs [--sizes 96x54,160x90] \
//     [--fixtures 16,64,128] [--samples 40] [--room 1920x1080] [--every 15] \
//     [--angle metal|swiftshader] [--out target/room-look] [--port 19190]
//
// Each look sample draws three fixed cameras and reads them back. "Room beside"
// times a desktop Room frame (ending in a 1-pixel readback) with and without a look
// sample after every Nth frame. Headless numbers are engineering evidence only,
// not foreground cadence or qualification. With --angle swiftshader they show
// shader execution and determinism, not GPU cost. Post results on #851.
import {build} from 'esbuild';
import {chromium} from 'playwright-core';
import {createServer} from 'node:http';
import {mkdir, writeFile} from 'node:fs/promises';
import {existsSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import path from 'node:path';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../..');
const arg = (name, fallback) => {
  const i = process.argv.indexOf('--' + name);
  if (i < 0) return fallback;
  const value = process.argv[i + 1];
  if (value == null || value.startsWith('--')) throw new Error(`--${name} needs a value`);
  return value;
};
const pairs = text => text.split(',').map(s => s.split('x').map(Number));
const sizes = pairs(arg('sizes', '96x54,160x90')), fixtures = arg('fixtures', '16,64,128').split(',').map(Number);
const samples = Number(arg('samples', 40)), [roomSize] = pairs(arg('room', '1920x1080')), every = Number(arg('every', 15));
if (!(samples >= 1 && every >= 1) || ![...sizes, roomSize].flat().every(n => Number.isInteger(n) && n > 0) || !fixtures.every(n => Number.isInteger(n) && n > 0))
  throw new Error('Use positive whole numbers: --sizes WxH,…, --fixtures N,…, --samples N, --room WxH, --every N');
const angle = arg('angle', process.platform === 'darwin' ? 'metal' : 'swiftshader');
const out = path.resolve(root, arg('out', 'target/room-look')), port = Number(arg('port', process.env.ROOM_LOOK_PORT || 19190));
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
if (!existsSync(executablePath)) throw new Error('Set CHROMIUM_PATH to a Chrome executable');

const bundle = await build({entryPoints: [path.join(root, 'dev/preview/room-look-page.mjs')], bundle: true, format: 'esm',
  platform: 'browser', target: ['es2022'], write: false, logLevel: 'warning', nodePaths: [path.join(root, 'node_modules')]});
const server = createServer((request, response) => {
  const script = request.url === '/page.js';
  response.setHeader('Content-Type', script ? 'text/javascript' : 'text/html');
  response.end(script ? bundle.outputFiles[0].text : '<!doctype html><meta charset="utf-8"><script type="module" src="/page.js"></script>');
});
await new Promise(resolve => server.listen(port, '127.0.0.1', resolve));
await mkdir(out, {recursive: true});
const args = ['--headless=new', `--use-angle=${angle}`, '--disable-gpu-vsync', '--disable-frame-rate-limit',
  '--disable-background-timer-throttling', '--disable-renderer-backgrounding',
  ...(angle === 'swiftshader' ? ['--use-gl=angle', '--enable-unsafe-swiftshader'] : ['--enable-gpu', '--ignore-gpu-blocklist'])];
const browser = await chromium.launch({executablePath, headless: true, args});
const results = {method: 'wall clock per look sample (3 cameras: draw + readPixels); Room frames end in a 1-pixel readback fence',
  conditions: `headless Chrome, ANGLE ${angle}, OffscreenCanvas, synthetic dense moving rig`, startedAt: new Date().toISOString(),
  samples: [], beside: []};
try {
  const page = await browser.newPage(), errors = [];
  page.on('pageerror', error => {errors.push(error.message); console.error('page error:', error.message);});
  await page.goto(`http://127.0.0.1:${port}/`);
  await page.waitForFunction(() => window.lookReady, null, {timeout: 60000});
  for (const [width, height] of sizes) for (const count of fixtures) {
    const row = await page.evaluate(options => window.lookSamples(options), {width, height, fixtures: count, samples, warmup: 4});
    await writeFile(path.join(out, `sheet-${width}x${height}-${count}.png`), Buffer.from(row.sheet, 'base64'));
    delete row.sheet; results.samples.push(row);
    console.log(`look ${width}x${height} ${count} fixtures: total p50 ${row.totalMs.median.toFixed(2)} ms p95 ${row.totalMs.p95.toFixed(2)}`
      + ` (render ${row.renderMs.median.toFixed(2)}, readback ${row.readbackMs.median.toFixed(2)}) deterministic=${row.deterministic}`);
  }
  for (const [width, height] of sizes) {
    const row = await page.evaluate(options => window.roomBeside(options), {width: roomSize[0], height: roomSize[1],
      fixtures: fixtures.at(-1), frames: 120, every, lookWidth: width, lookHeight: height});
    results.beside.push(row);
    const fmt = arm => arm.map(r => `${r.room.median.toFixed(2)} (mean ${r.room.mean.toFixed(2)}, wall ${Math.round(r.wallMs)})`).join(' / ');
    console.log(`room ${roomSize.join('x')} beside look ${width}x${height} every ${every}: room p50 off ${fmt(row.off)} on ${fmt(row.on)} ms`);
  }
  results.errors = errors;
  await writeFile(path.join(out, 'results.json'), JSON.stringify(results, null, 2));
  console.log(`wrote ${path.relative(root, out)}/results.json`);
  if (errors.length) {console.error(errors); process.exitCode = 1;}
} finally { await browser.close(); server.close(); }
