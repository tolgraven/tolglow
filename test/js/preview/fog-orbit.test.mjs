import test from 'node:test';
import assert from 'node:assert/strict';
import { existsSync } from 'node:fs';
import { mkdir, writeFile } from 'node:fs/promises';
import { build } from 'esbuild';
import { chromium } from 'playwright-core';
import { scatterPhase } from '../../../js/preview/fog.js';

test('orbiting a single illuminated volume keeps optical path and phase separate', async (t) => {
  const executablePath = process.env.CHROMIUM_PATH || '/usr/bin/chromium';
  if (!existsSync(executablePath)) return t.skip('Set CHROMIUM_PATH to run actual WebGL2');
  const bundle = await build({
    entryPoints: [new URL('./fog-orbit-fixture.mjs', import.meta.url).pathname],
    bundle: true,
    format: 'iife',
    write: false,
  });
  const browser = await chromium.launch({
    executablePath,
    args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'],
  });
  try {
    const page = await browser.newPage(),
      output = process.env.FOG_ORBIT_OUTPUT;
    await page.addScriptTag({ content: bundle.outputFiles[0].text });
    if (output) await mkdir(output, { recursive: true });
    const measurements = [];
    for (const [width, height] of [
      [323, 183],
      [31, 19],
    ])
      for (const offset of [0, 0.21]) {
        const test = await page.evaluate((args) => window.measureFogOrbit(args), { width, height, offset });
        for (const sample of test.samples) {
          if (output && sample.picture)
            await writeFile(
              output + '/angle-' + sample.angle + '.png',
              Buffer.from(sample.picture, 'base64'),
            );
          delete sample.picture;
          assert.ok(
            sample.raw > 0 && sample.historical > 0 && sample.fixed > 0,
            'Analytically intersected fog disappeared: ' + JSON.stringify(sample),
          );
          const nominal = Math.exp(-test.density * test.extinction * sample.roomPath);
          assert.ok(
            Math.abs(sample.transmittance - nominal) < 0.003,
            'Camera extinction must follow the integrated room distance',
          );
          assert.ok(
            Math.abs(sample.raw - sample.composited) < 0.004 * Math.max(1, sample.raw),
            'Flat background and aligned center ray',
          );
          const angle = (sample.angle * Math.PI) / 180,
            g = 0.38;
          const projection = 4 / Math.hypot(4, offset);
          // The probe swaps the shader's side-on gain for a forward-peaked
          // phase: their ratio is what the carrier must not change.
          sample.gain = scatterPhase(projection * Math.cos(angle)) * 4 * Math.PI;
          const expected = (1 - g * g) / (1 + g * g - 2 * g * projection * Math.cos(angle)) ** 1.5 / sample.gain;
          const observed = sample.fixedHistorical / sample.fixed;
          assert.ok(
            Math.abs(observed / expected - 1) < 0.035,
            'Carrier-independent phase at ' + sample.angle + ' degrees: ' + observed + ' / ' + expected,
          );
        }
        // Matched mass and eye distance: only the side-on gain may change the
        // bulk haze across the orbit, by its own factor (1 along the beam, 7 across).
        const fixed = test.samples.map((row) => row.fixed / row.gain);
        assert.ok(
          Math.max(...fixed) / Math.min(...fixed) < 1.02,
          'Matched mass and eye distance must keep the bulk haze, less the side-on gain, across the orbit',
        );
        const gains = test.samples.map((row) => row.gain);
        assert.ok(Math.max(...gains) / Math.min(...gains) > 4, 'the orbit must cover both ends of the side-on gain');
        const side = test.samples.find((row) => row.angle === 90);
        assert.equal(side.repeated, side.raw, 'A stationary homogeneous field has no temporal jitter');
        measurements.push(test);
      }
    const silhouette = await page.evaluate(() => window.measureFogSilhouette());
    const subpixel = await page.evaluate(() => window.measureSubpixelShaft());
    assert.ok(silhouette.native > 0);
    assert.ok(
      Math.abs(silhouette.half - silhouette.native) < silhouette.native * 0.02,
      'A thin foreground surface must retain the scattering between it and the camera',
    );
    assert.ok(subpixel.values.some((row) => row.native > 0));
    t.diagnostic(JSON.stringify({ silhouette, subpixel }));
    if (output) {
      await writeFile(output + '/orbit.json', JSON.stringify(measurements, null, 2));
      await writeFile(output + '/edges.json', JSON.stringify({ silhouette, subpixel }, null, 2));
    }
    await page.evaluate(() => window.closeFogOrbit());
  } finally {
    await browser.close();
  }
});
