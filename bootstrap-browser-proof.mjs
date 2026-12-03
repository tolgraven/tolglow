import assert from 'node:assert/strict';
import {createServer} from 'node:http';
import {readFile, writeFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';

const [original, candidate, modules, output] = process.argv.slice(2);
const {chromium} = await import(pathToFileURL(resolve(modules, 'playwright-core/index.mjs')));
const sources = new Map([['before', original], ['after', candidate]]);
const names = ['preview.js', 'preview-worker.js'];
const assets = new Map(await Promise.all([...sources].flatMap(([name, root]) => names.map(async file =>
  [`/${name}/${file}`, await readFile(join(root, 'resources/studio', file))]))));
const pageFor = name => `<!doctype html><meta charset="utf-8"><title>Room startup fallback</title>
<style>
  *{box-sizing:border-box}body{margin:0;background:#eef2f6;color:#203045;font:16px system-ui,sans-serif}
  main{width:632px;margin:24px auto;background:white;border:1px solid #ced8e5;border-radius:12px;padding:20px 24px}
  h1{margin:0 0 4px;font-size:24px}p{margin:0 0 14px}canvas{width:580px;height:320px;display:block;background:#121820;border-radius:5px}
  output{display:block;margin-top:12px;font-weight:650}
</style>
<main><h1>${name === 'before' ? 'Original' : 'Updated'} · Room startup fallback</h1>
<p>Hidden document with AirPlay and Picture-in-Picture leases</p>
<canvas></canvas><output></output></main>
<script type="module">
import {RoomPreview} from '/${name}/preview.js';
Object.defineProperty(document, 'hidden', {configurable:true,value:true});
const canvas = document.querySelector('canvas');
const url = URL.createObjectURL(new Blob([\`self.onmessage = ({data}) => {
  if (data === 'inject') postMessage({type:'error',message:'Injected worker startup error before first draw'});
};\`], {type:'text/javascript'}));
const preview = new RoomPreview(canvas, null, {workerFactory: () => new Worker(url)});
const lease = detail => canvas.dispatchEvent(new CustomEvent('tolglow-preview-external', {detail}));
const reader = document.createElement('canvas'); reader.width = reader.height = 1;
const context = reader.getContext('2d', {alpha:false,willReadFrequently:true});
const samples = [];
canvas.tolglowCaptureVideo = image => {
  context.drawImage(image, 0, 0, 1, 1);
  samples.push(Array.from(context.getImageData(0,0,1,1).data.slice(0,3)));
};
window.captureRoom = async () => {
  preview.setQuality('low'); preview.setWorkLight(1); preview.setFog(0); preview.setFilm({bloom:0,grain:0,exposure:1});
  preview.update({'runtime-id':'fallback-test','show-id':'room',epoch:1,'frame-number':1,
    rig:{room:{width:12,height:5,depth:10},fixtures:[],trusses:[]},output:{values:{}}});
  lease(true); lease({owner:'airplay',active:true});
  const before = preview.visible;
  const worker = preview.worker;
  const delivered = new Promise(resolve => worker.addEventListener('message', resolve, {once:true}));
  worker.postMessage('inject'); await delivered;
  const active = preview.fallback?.visible === true;
  const ready = active && await preview.whenReady;
  const owners = [...preview.fallback.activity.externalOwners];
  document.querySelector('output').textContent = ready ? 'Fallback displayed its first Room image' : 'Fallback suspended before the first Room image';
  return {before, active, ready, owners, samples:samples.length, rgb:samples.at(-1) ?? null};
};
window.releaseRoom = async () => {
  lease(false);
  const airplayKeepsDrawing = await preview.draw();
  lease(true); lease({owner:'airplay',active:false});
  const pipKeepsDrawing = await preview.draw();
  lease(false);
  const lastReleaseSuspends = await preview.draw() === false;
  preview.dispose(); lease(true);
  const disposed = !canvas.tolglowPreview && !preview.fallback.activity.active;
  URL.revokeObjectURL(url);
  return {airplayKeepsDrawing,pipKeepsDrawing,lastReleaseSuspends,disposed};
};
</script>`;
const server = createServer((req, res) => {
  if (assets.has(req.url)) return res.writeHead(200, {'Content-Type':'text/javascript'}).end(assets.get(req.url));
  const name = req.url.match(/^\/(before|after)\/$/)?.[1];
  if (name) return res.writeHead(200, {'Content-Type':'text/html'}).end(pageFor(name));
  return res.writeHead(404).end();
});
await new Promise(done => server.listen(0, '127.0.0.1', done));
let browser;
try {
  browser = await chromium.launch({executablePath:process.env.CHROMIUM_PATH || '/usr/bin/chromium',
    args:['--no-sandbox','--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader']});
  const page = await browser.newPage({viewport:{width:700,height:475}});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  const result = {browser:browser.version(), rendering:'ANGLE SwiftShader'};
  for (const name of sources.keys()) {
    await page.goto(`http://127.0.0.1:${server.address().port}/${name}/`);
    await page.waitForFunction(() => window.captureRoom);
    result[name] = await page.evaluate(() => Promise.race([window.captureRoom(), new Promise((_, reject) => {
      setTimeout(() => reject(new Error('Fallback did not become ready')), 12000);
    })]));
    await page.screenshot({path:join(output, `${name}.png`)});
    result[name].release = await page.evaluate(() => window.releaseRoom());
  }
  assert.deepEqual(errors, []);
  assert.equal(result.before.before, true);
  assert.equal(result.before.active, false);
  assert.equal(result.before.samples, 0);
  assert.deepEqual(result.before.owners, []);
  assert.equal(result.after.before, true);
  assert.equal(result.after.active, true);
  assert.equal(result.after.ready, true);
  assert.ok(result.after.samples > 0);
  assert.ok(result.after.rgb.some(channel => channel > 0));
  assert.deepEqual(result.after.owners, ['pip','airplay']);
  assert.deepEqual(result.after.release, {airplayKeepsDrawing:true,pipKeepsDrawing:true,lastReleaseSuspends:true,disposed:true});
  await writeFile(join(output, 'receipt.json'), JSON.stringify(result, null, 2)+'\n');
  console.log(JSON.stringify(result));
} finally {
  await browser?.close();
  await new Promise(done => server.close(done));
}
