import assert from 'node:assert/strict';
import {readFileSync, writeFileSync} from 'node:fs';
import {createServer} from 'node:http';
import {createRequire} from 'node:module';
import {join, resolve} from 'node:path';

const [root, candidate, baseline, evidence] = process.argv.slice(2).map(path => resolve(path));
const require = createRequire(resolve(root, "package.json"));
const {chromium} = require("playwright-core");
const transit = require(process.env.TOL954_TRANSIT || 'transit-js');
const typed = Ctor => bytes => new Ctor(Uint8Array.from(bytes).buffer);
const reader = transit.reader('json', {handlers: {'tolglow/float32-array.v1': typed(Float32Array),
  'tolglow/float64-array.v1': typed(Float64Array)}});
const data = JSON.parse(readFileSync(candidate));
const old = JSON.parse(readFileSync(baseline));
const readPacket = entry => {
  const map = reader.read(entry.wire);
  return Object.fromEntries(['rgba', 'shutters'].map(name => [name, Array.from(map.get(transit.keyword(name)))]));
};
for (const frame of data) assert.equal(frame['packed-count'], 173);
assert.deepEqual(data.map(x => x['packet-digests']), old.map(x => x['packet-digests']));
assert.deepEqual(old.map(x => Object.keys(x.compact.output.values).length), [128,128,128]);

const html = '<!doctype html><meta charset="utf-8"><link rel="icon" href="data:,">' +
  '<style>body{margin:0;background:#111}canvas{display:block;width:720px;height:420px}</style>' +
  '<main><canvas aria-label="Room"></canvas><output hidden></output></main>';
const server = createServer((request, response) => {
  if (request.url === '/') response.writeHead(200, {'Content-Type': 'text/html'}).end(html);
  else if (['/preview.js', '/preview-worker.js'].includes(request.url))
    response.writeHead(200, {'Content-Type': 'text/javascript'}).end(readFileSync(join(root, 'resources/studio', request.url)));
  else response.writeHead(404).end();
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
const url = 'http://127.0.0.1:' + server.address().port;
const timing = process.env.TOL954_TIMING === '1';
const headless = process.env.TOL954_HEADFUL !== '1';
const quality = process.env.TOL954_QUALITY || (timing ? 'desktop' : 'low');
const samples = Number(process.env.TOL954_SAMPLES || 280);
const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium', headless,
  args: headless ? ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] : []});
const reports = [];
try {
  const cases = timing ? [['ordinary-worker', true, 'ordinary'], ['reference-worker', true, 'reference'], ['packed-worker', true, 'packed']]
    : [['ordinary', false, 'ordinary'], ['reference', false, 'reference'], ['direct', false, 'packed'], ['worker', true, 'packed']];
  for (const [arm, worker, mode] of cases) {
    const page = await browser.newPage({viewport: {width: 720, height: 420}, reducedMotion: 'reduce', deviceScaleFactor: 1});
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    try {
      await page.goto(url); await page.bringToFront();
      await page.evaluate(async ({worker, quality}) => {
        const native = Worker.prototype.postMessage;
        const transfers = [], messages = [], accepted = [];
        Worker.prototype.postMessage = function(message, buffers = []) {
          const pixels = message.state?.snapshot?.output?.pixels;
          const before = buffers.map(buffer => buffer.byteLength);
          const at = performance.now();
          const result = native.call(this, message, buffers);
          if (message.state?.snapshot) messages.push({ms: performance.now() - at,
            bytes: before.reduce((total, size) => total + size, 0),
            valueRows: Object.keys(message.state.snapshot.output?.values || {}).length});
          if (pixels) transfers.push({before, detached: buffers.map(buffer => buffer.byteLength),
            valueRows: Object.keys(message.state.snapshot.output.values).length});
          return result;
        };
        const {RoomPreview} = await import('/preview.js');
        const canvas = document.querySelector('canvas'), output = document.querySelector('output');
        const engine = new RoomPreview(canvas, output, {worker});
        const probe = window.roomProbe = {engine, transfers, messages, accepted, canvas, output, presented: null};
        engine.observedFrame = (_canvas, _show, _epoch, frame) => {probe.presented = frame; accepted.push({frame, at: performance.now()});};
        engine.setQuality(quality); engine.setFog(0); engine.setWorkLight(.18); engine.setFilm({grain: 0});
      }, {worker, quality});
      async function submit(n, cut = false) {
        const entry = data[n - 1];
        const snapshot = mode === 'ordinary' ? old[n - 1].compact : entry.compact;
        const rows = mode === 'reference' ? entry.reference : snapshot.output.values;
        const pixels = mode === 'packed' ? readPacket(entry) : null;
        await page.evaluate(({snapshot, rows, pixels, cut}) => {
          if (pixels) snapshot.output.pixels = {rgba: Float32Array.from(pixels.rgba), shutters: Float64Array.from(pixels.shutters)};
          snapshot.output.values = rows;
          if (cut) snapshot['cut?'] = true;
          window.roomProbe.engine.update(snapshot);
        }, {snapshot, rows, pixels, cut});
      }
      async function presented(n) {
        await page.waitForFunction(n => {
          const {engine, presented} = window.roomProbe;
          const telemetry = engine.getTelemetry();
          return telemetry.failed || (telemetry.ready && presented === n);
        }, n, {timeout: 45000});
        await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
      }
      await submit(1);
      await presented(1);
      const report = await page.evaluate(arm => {
        const {engine, output, transfers} = window.roomProbe;
        const telemetry = engine.getTelemetry();
        const tubes = engine.content?.children.filter(child => child.name.startsWith('diffuser:')) || [];
        return {arm, thread: telemetry.thread || 'main', failure: telemetry.failed, status: output.textContent,
          transfers, tubeEnds: tubes.map(tube => {
            const color = tube.geometry.attributes.color, last = color.count - 1;
            return [tube.name, [color.getX(0), color.getY(0), color.getZ(0)],
              [color.getX(last), color.getY(last), color.getZ(last)]];
          }), keptBytes: engine.snapshot?.output?.pixels?.rgba.byteLength ?? 0};
      }, arm);
      assert.equal(report.failure, null, JSON.stringify(report));
      assert.equal(report.thread, worker ? 'worker' : 'main');
      if (worker && mode === 'packed') {
        assert.ok(report.transfers.length > 0);
        assert.deepEqual(report.transfers[0], {before: [2768,2768], detached: [0,0], valueRows: 0});
        assert.equal(report.keptBytes, 2768);
      }
      if (timing) {
        const input = data.slice(0, 2).map((entry, i) => ({
          snapshot: mode === 'ordinary' ? old[i].compact : entry.compact,
          rows: mode === 'reference' ? entry.reference : entry.compact.output.values,
          pixels: mode === 'packed' ? readPacket(entry) : null
        }));
        report.measurement = await page.evaluate(async ({input, samples}) => {
          const {engine, accepted, messages} = window.roomProbe;
          const frames = input.map(({snapshot, rows, pixels}) => ({
            ...snapshot, rig: input[0].snapshot.rig, output: {...snapshot.output, values: rows,
              pixels: pixels && {rgba: Float32Array.from(pixels.rgba), shutters: Float64Array.from(pixels.shutters)}}
          }));
          const period = 25, warmup = 48, submitted = [];
          async function feed(count, first, measure) {
            const started = performance.now() + period;
            for (let i = 0; i < count; i++) {
              const deadline = started + period * i, n = first + i;
              await new Promise(resolve => setTimeout(resolve, Math.max(0, deadline - performance.now())));
              const frame = {...frames[i % 2], 'frame-number': n, 'time-ms': period * n, 'cut?': i % 80 === 0};
              const at = performance.now();
              engine.update(frame);
              if (measure) submitted.push({at, compute: performance.now() - at, lateness: at - deadline});
            }
          }
          async function drain(last) {
            const expires = performance.now() + 12000;
            while (window.roomProbe.presented < last && performance.now() < expires)
              await new Promise(resolve => setTimeout(resolve, 25));
            if (window.roomProbe.presented !== last)
              throw new Error(`Room did not present source frame ${last}`);
          }
          const firstMeasured = 2 + warmup;
          await feed(warmup, 2, false);
          await drain(firstMeasured - 1);
          accepted.length = 0; messages.length = 0;
          await feed(samples, firstMeasured, true);
          const end = performance.now() + period;
          await drain(firstMeasured + samples - 1);
          return {submitted, messages: messages.slice(),
            accepted: accepted.filter(row => row.frame >= firstMeasured && row.at <= end),
            drained: accepted.filter(row => row.frame >= firstMeasured && row.at > end),
            telemetry: engine.getTelemetry()};
        }, {input, samples});
      }
      await page.locator('canvas').screenshot({path: join(evidence, `${arm}.png`)});
      if (arm === 'direct') {
        report.rawShutter = await page.evaluate(({before, after, first, second}) => {
          const {engine} = window.roomProbe, samples = engine.lighting, rig = engine.lastRig;
          const owned = ({rgba, shutters}) => ({rgba: Float32Array.from(rgba), shutters: Float64Array.from(shutters)});
          before.output.pixels = owned(first); after.output.pixels = owned(second);
          samples.setMode('interpolate'); samples.accept(before, rig, 100); samples.accept(after, rig, 125);
          const midway = samples.pixels(173, 137.5);
          return {before: first.shutters[0], after: second.shutters[0], stepped: Array.from(midway.slice(0, 3)),
            target: second.rgba.slice(0, 3), blended: Array.from(midway.slice(4, 7)),
            expectedBlend: first.rgba.slice(4, 7).map((value, i) => (value + second.rgba[4+i]) / 2)};
        }, {before: data[0].compact, after: data[1].compact, first: readPacket(data[0]), second: readPacket(data[1])});
        assert.equal(report.rawShutter.before, .2);
        assert.equal(report.rawShutter.after, .4);
        assert.deepEqual(report.rawShutter.stepped, report.rawShutter.target);
        assert.ok(report.rawShutter.blended.every((value, i) => Math.abs(value - report.rawShutter.expectedBlend[i]) < 1e-6));
      }
      if (worker && !timing) {
        await page.evaluate(() => {document.querySelector('main').hidden = true;});
        await page.waitForFunction(() => !window.roomProbe.engine.visible);
        await submit(2, true);
        await page.evaluate(() => {document.querySelector('main').hidden = false;});
        await presented(2);
        report.cutFrame = await page.evaluate(() => window.roomProbe.presented);
        assert.equal(report.cutFrame, 2);
        await page.locator('canvas').screenshot({path: join(evidence, 'worker-cut.png')});
      }
      reports.push(report);
      assert.deepEqual(errors, []);
    } finally {
      await page.evaluate(() => window.roomProbe?.engine.dispose()).catch(() => {});
      await page.close();
    }
  }
  if (!timing) {
    const refs = reports.find(x => x.arm === 'reference').tubeEnds;
    const direct = reports.find(x => x.arm === 'direct').tubeEnds;
    assert.equal(refs.length, 2);
    for (const [i, [name, start, end]] of refs.entries()) {
      assert.equal(direct[i][0], name);
      for (const [j, expected] of [start, end].entries())
        assert.ok(expected.every((v, k) => Math.abs(v - direct[i][j+1][k]) <= 1e-6));
    }
  }
  writeFileSync(join(evidence, timing ? 'timing.json' : 'browser.json'), JSON.stringify(reports, null, 2) + '\n');
  if (timing) console.log(reports.map(({arm, measurement}) => ({arm, submitted: measurement.submitted.length,
    accepted: measurement.accepted.length, messages: measurement.messages.length})));
  else console.log(JSON.stringify(reports, null, 2));
} finally {
  await browser.close();
  await new Promise(resolve => server.close(resolve));
}
