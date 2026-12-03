import test from 'node:test';
import assert from 'node:assert/strict';
import {existsSync} from 'node:fs';
import {createServer} from 'node:http';
import {build} from 'esbuild';
import {chromium} from 'playwright-core';

test('a real worker returns fenced observation and video images independently of the compositor', {timeout: 90000}, async t => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Chromium is required for worker canvas readback');
  const bundle = await build({entryPoints: {preview: new URL('../../../js/preview/index.js', import.meta.url).pathname,
    'preview-worker': new URL('../../../js/preview/worker.js', import.meta.url).pathname}, outdir: '/virtual', bundle: true,
    format: 'esm', platform: 'browser', write: false});
  const files = new Map(bundle.outputFiles.map(file => [file.path.split('/').at(-1), file.text]));
  const server = createServer((request, response) => {
    const source = files.get(request.url.slice(1));
    response.setHeader('Content-Type', source ? 'text/javascript' : 'text/html');
    response.end(source || `<!doctype html><canvas style="width:96px;height:72px"></canvas>
      <script type="module">import {RoomPreview} from '/preview.js'; window.RoomPreview = RoomPreview;</script>`);
  });
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  let browser;
  try {
    browser = await chromium.launch({executablePath, headless: true,
      args: ['--no-sandbox', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
    const page = await browser.newPage();
    await page.goto(`http://127.0.0.1:${server.address().port}/`);
    await page.waitForFunction(() => window.RoomPreview);
    const result = await page.evaluate(async () => {
      const engine = new RoomPreview(document.querySelector('canvas'));
      try {
        engine.setQuality('low'); engine.setFog(0); engine.setWorkLight(1);
        engine.setFilm({bloom: 0, exposure: 0, grain: 0});
        const snapshot = {'show-id': 'observation-test', epoch: 1, revision: 1, 'frame-number': 41,
          'time-ms': 0, rig: {room: {width: 12, height: 5, depth: 10}, fixtures: [], trusses: []}, output: {values: {}}};
        const pixel = (source, center = false) => {
          const check = document.createElement('canvas'); check.width = check.height = 1;
          const x = center ? Math.floor(source.width / 2) : 0;
          const y = center ? Math.floor(source.height / 2) : 0;
          const context = check.getContext('2d'); context.drawImage(source, x, y, 1, 1, 0, 0, 1, 1);
          return Array.from(context.getImageData(0, 0, 1, 1).data).slice(0, 3);
        };
        const reported = new Promise(resolve => {
          engine.observedFrame = (_canvas, _show, _epoch, frame, capture) => {
            if (frame !== 41) return;
            delete engine.observedFrame;
            resolve({frame, capture});
          };
        });
        engine.update(snapshot);
        if (!await engine.whenReady || !engine.surface) throw new Error('The worker did not acquire the surface');
        const {frame, capture} = await reported;
        if (typeof capture !== 'function') throw new Error('The report has no exact image request');
        const dark = await capture(true);
        if (!dark) throw new Error('The dark observation request returned no image');
        // Hold the observation from 41 until the actual worker has submitted 43.
        const newer = new Promise(resolve => {
          const listener = event => {
            if (event.data.type !== 'frame' || event.data.showFrame !== 43 || !event.data.presented) return;
            engine.worker.removeEventListener('message', listener);
            resolve();
          };
          engine.worker.addEventListener('message', listener);
        });
        engine.setFilm({exposure: 1});
        engine.update({...snapshot, revision: 2, 'frame-number': 43, 'time-ms': 25});
        await newer;
        const sample = await capture(true);
        if (!sample) throw new Error('The visible observation request returned no image');
        engine.update({...snapshot, epoch: 2, revision: 3, 'frame-number': 44});
        const retired = await capture(true) === null;

        engine.pause(); engine.setFilm({exposure: 0}); await engine.draw();
        const video = new Promise(resolve => {
          engine.canvas.tolglowCaptureVideo = source => {
            // Hold the previous image at the page compositor boundary. The
            // intended paused draw is already available in the worker.
            const compositor = source === engine.canvas;
            resolve({owned: source instanceof ImageBitmap, rgb: pixel(compositor ? dark.canvas : source, !compositor)});
          };
        });
        engine.setFilm({exposure: 1}); await engine.draw();
        const firstVideo = await video; delete engine.canvas.tolglowCaptureVideo;
        return {reported: frame, sampled: sample.showFrame, show: sample.showId, epoch: sample.epoch,
          size: [sample.canvas.width, sample.canvas.height], detached: sample.canvas !== engine.canvas,
          darkFrame: dark.showFrame, darkRgb: pixel(dark.canvas), litRgb: pixel(sample.canvas), retired, firstVideo};
      } finally {engine.dispose();}
    });
    const {darkRgb, litRgb, firstVideo, ...sample} = result;
    assert.deepEqual(sample, {reported: 41, sampled: 43, show: 'observation-test', epoch: 1,
      size: [1, 1], detached: true, darkFrame: 41, retired: true});
    assert.deepEqual(darkRgb, [0, 0, 0]);
    assert.ok(litRgb.every(channel => channel > 12), `frame 43 should show the lit room but returned ${litRgb}`);
    assert.deepEqual(firstVideo, {owned: true, rgb: litRgb}, 'the first paused video sample is the lit worker frame');
    t.diagnostic(`Frame 41 RGB [${darkRgb}], frame 43 RGB [${litRgb}], first paused video RGB [${firstVideo.rgb}]`);
  } finally {
    await browser?.close();
    await new Promise(resolve => server.close(resolve));
  }
});
