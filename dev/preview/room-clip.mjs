#!/usr/bin/env node
// Render a Room clip (#840, room-clip/1) to PNG frames and a manifest.
//
//   CHROMIUM_PATH=... node dev/preview/room-clip.mjs [--passage frames.json] \
//     [--from-bar 0] [--bars 2] [--size 640x360] [--quality desktop] [--camera foh] \
//     [--fpb 8] [--fixtures 32] [--angle metal|swiftshader] [--out target/room-clip] [--port 19200]
//
// A passage file is JSON `{"frames": [{"beat", "snapshot", "meters"?}, …]}`:
// the committed frames of a seeded replay, in beat order. Without one the
// synthetic dense rig is used. A passage file's "window" ({"from-bar", "bars"},
// as tolglow.rehearsal.pairs writes it) is the default for --from-bar and
// --bars. Writes OUT/frame-NNN.png and OUT/manifest.json.
// Clips are evidence for blind comparison, not foreground-display evidence;
// with --angle swiftshader they also say nothing about GPU cost.
import {build} from 'esbuild';
import {chromium} from 'playwright-core';
import {createServer} from 'node:http';
import {mkdir, readFile, readdir, writeFile, rm} from 'node:fs/promises';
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
const whole = (name, fallback) => {
  const n = Number(arg(name, fallback));
  if (!Number.isInteger(n) || n < 0) throw new Error(`--${name} must be a whole number`);
  return n;
};
const [width, height] = arg('size', '640x360').split('x').map(Number);
const passageFile = arg('passage', null);
const passageData = passageFile ? JSON.parse(await readFile(passageFile, 'utf8')) : null;
const fileWindow = passageData?.window ?? {};
const clipWindow = {fromBar: whole('from-bar', fileWindow['from-bar'] ?? 0), bars: whole('bars', fileWindow.bars ?? 2)};
const options = {size: [width, height], quality: arg('quality', 'desktop'), camera: arg('camera', 'foh'), framesPerBeat: whole('fpb', 8)};
const fixtures = whole('fixtures', 32);
const angle = arg('angle', process.platform === 'darwin' ? 'metal' : 'swiftshader');
const out = path.resolve(arg('out', 'target/room-clip')), port = whole('port', process.env.ROOM_CLIP_PORT || 19200);
const executablePath = process.env.CHROMIUM_PATH || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
if (!existsSync(executablePath)) throw new Error('Set CHROMIUM_PATH to a Chrome executable');
const passage = passageData ? passageData.frames : null;

const bundle = await build({entryPoints: [path.join(root, 'dev/preview/room-clip-page.mjs')], bundle: true, format: 'esm',
  platform: 'browser', target: ['es2022'], write: false, logLevel: 'warning', nodePaths: [path.join(root, 'node_modules')]});
const server = createServer((request, response) => {
  const script = request.url === '/page.js';
  response.setHeader('Content-Type', script ? 'text/javascript' : 'text/html');
  response.end(script ? bundle.outputFiles[0].text : '<!doctype html><meta charset="utf-8"><script type="module" src="/page.js"></script>');
});
await new Promise(resolve => server.listen(port, '127.0.0.1', resolve));
const args = ['--headless=new', `--use-angle=${angle}`, '--disable-background-timer-throttling', '--disable-renderer-backgrounding',
  ...(angle === 'swiftshader' ? ['--use-gl=angle', '--enable-unsafe-swiftshader'] : ['--enable-gpu', '--ignore-gpu-blocklist'])];
let browser;
try {
  browser = await chromium.launch({executablePath, headless: true, args});
  const page = await browser.newPage(), errors = [];
  page.on('pageerror', error => {errors.push(error.message); console.error('page error:', error.message);});
  await page.goto(`http://127.0.0.1:${port}/`);
  await page.waitForFunction(() => window.clipReady, null, {timeout: 60000});
  const {manifest, images, deviceRenderer} = await page.evaluate(input => window.renderClip(input),
    {passage, fixtures, window: clipWindow, options});
  // Replace only this harness's own files.
  await mkdir(out, {recursive: true});
  for (const name of await readdir(out)) if (/^frame-\d+\.png$|^manifest\.json$/.test(name)) await rm(path.join(out, name));
  await Promise.all(images.map((data, i) => writeFile(path.join(out, `frame-${String(i).padStart(3, '0')}.png`), Buffer.from(data, 'base64'))));
  await writeFile(path.join(out, 'manifest.json'), JSON.stringify({...manifest, deviceRenderer, angle,
    passage: passageFile ? path.basename(passageFile) : `synthetic dense rig, ${fixtures} fixtures`, errors}, null, 1));
  console.log(`${images.length} frames, ${manifest.renderMs.toFixed(0)} ms, ${deviceRenderer}; wrote ${path.relative(process.cwd(), out)}`);
  if (errors.length) process.exitCode = 1;
} finally {
  await browser?.close();
  await new Promise(resolve => server.close(resolve));
}
