import test from 'node:test';
import assert from 'node:assert/strict';
import {compare, markdown, median} from '../../../dev/preview/gpu-bench-summary.mjs';

const run = (name, fixtures, frameMs) => ({name, fixtures, size: [1920, 1080], frameMs});

test('base and head runs pair by size, fixtures and config, as medians', () => {
  const {rows, errors} = compare([
    {side: 'base', data: {label: 'base-1', runs: [run('full', 32, 10), run('no-fog', 32, 6)]}},
    {side: 'head', data: {label: 'head-1', runs: [run('full', 32, 8), run('no-fog', 32, 6)]}},
    {side: 'base', data: {label: 'base-2', runs: [run('full', 32, 12)]}},
    {side: 'head', data: {label: 'head-2', runs: [run('full', 32, 9)], errors: ['boom']}},
  ]);
  assert.deepEqual(rows.find(r => r.key === '1920x1080 n=32 full'), {key: '1920x1080 n=32 full', baseMs: 11, headMs: 8.5, changePct: 100 * (8.5 - 11) / 11});
  assert.equal(rows.find(r => r.key === '1920x1080 n=32 no-fog').changePct, 0);
  assert.deepEqual(errors, ['head-2: boom']);
});

test('head-only runs have no change column, and errors are listed', () => {
  const {rows} = compare([{side: 'head', data: {label: 'head-1', runs: [run('full', 128, 20)]}}]);
  assert.equal(rows[0].baseMs, null);
  const md = markdown({environment: 'chrome: 1', rows, look: {samples: [{width: 96, height: 54, fixtures: 16, totalMs: {median: 1.5, p95: 2}, deterministic: true}]}, errors: ['x']});
  assert.match(md, /\| 1920x1080 n=128 full \| – \| 20\.00 \| – \|/);
  assert.match(md, /\| 96x54 n=16 \| 1\.50 \| 2\.00 \| yes \|/);
  assert.match(md, /1 problem/);
  assert.equal(median([]), null);
});
