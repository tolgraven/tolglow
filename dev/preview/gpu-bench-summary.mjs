#!/usr/bin/env node
// Summarise a dev/preview/gpu-bench output directory into summary.md and
// summary.json: per config and fixture count, median ms/frame for base and
// head and the change, plus look renderer timings. Exits 1 when any harness
// reported page errors or a result file is missing.
import {readFile, readdir, writeFile} from 'node:fs/promises';
import {existsSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import path from 'node:path';

export const median = values => {
  const v = [...values].sort((a, b) => a - b), m = v.length >> 1;
  return v.length ? (v.length % 2 ? v[m] : (v[m - 1] + v[m]) / 2) : null;
};

// rows keyed "size n=fixtures config" -> {base: [ms…], head: [ms…]}
export function compare(results) {
  const rows = new Map(), errors = [];
  for (const {side, data} of results) {
    for (const message of data.errors || []) errors.push(`${data.label}: ${message}`);
    for (const run of data.runs || []) {
      const key = `${run.size.join('x')} n=${run.fixtures} ${run.name}`;
      if (!rows.has(key)) rows.set(key, {key, base: [], head: []});
      rows.get(key)[side].push(run.frameMs);
    }
  }
  return {errors, rows: [...rows.values()].map(({key, base, head}) => {
    const b = median(base), h = median(head);
    return {key, baseMs: b, headMs: h, changePct: b && h != null ? 100 * (h - b) / b : null};
  })};
}

const fmt = (v, digits = 2) => v == null ? '–' : v.toFixed(digits);

export function markdown({environment, rows, look, errors}) {
  const lines = ['### Room GPU benchmark (headless Chrome, ANGLE Metal)', '', '```', environment.trim(), '```', '',
    '| run | base ms/frame | head ms/frame | change |', '|---|---:|---:|---:|'];
  for (const r of rows) lines.push(`| ${r.key} | ${fmt(r.baseMs)} | ${fmt(r.headMs)} | ${r.changePct == null ? '–' : (r.changePct > 0 ? '+' : '') + r.changePct.toFixed(1) + '%'} |`);
  if (look?.samples?.length) {
    lines.push('', '| look sample (3 cameras) | p50 ms | p95 ms | deterministic |', '|---|---:|---:|---|');
    for (const s of look.samples) lines.push(`| ${s.width}x${s.height} n=${s.fixtures} | ${fmt(s.totalMs?.median)} | ${fmt(s.totalMs?.p95)} | ${s.deterministic ? 'yes' : 'NO'} |`);
  }
  if (errors.length) lines.push('', `**${errors.length} problem(s):**`, ...errors.slice(0, 20).map(e => `- ${e}`));
  lines.push('', 'Engineering evidence only: median of alternating base/head runs on one host; not foreground cadence or qualification.');
  return lines.join('\n') + '\n';
}

async function main(out) {
  const dir = path.join(out, 'profile');
  const files = existsSync(dir) ? (await readdir(dir)).filter(f => /^(base|head)-\d+\.json$/.test(f)).sort() : [];
  const results = await Promise.all(files.map(async f => ({side: f.split('-')[0], data: JSON.parse(await readFile(path.join(dir, f), 'utf8'))})));
  const lookFile = path.join(out, 'look/results.json');
  const look = existsSync(lookFile) ? JSON.parse(await readFile(lookFile, 'utf8')) : null;
  const environment = existsSync(path.join(out, 'environment.txt')) ? await readFile(path.join(out, 'environment.txt'), 'utf8') : '';
  const {rows, errors} = compare(results);
  // gpu-bench writes head-1/2, and base-1/2 when it had a base checkout.
  const expected = ['head-1', 'head-2', ...(existsSync(path.join(out, 'base.txt')) ? ['base-1', 'base-2'] : [])];
  for (const label of expected) if (!files.includes(`${label}.json`)) errors.push(`no ${label} profile result`);
  if (!look) errors.push('no look result');
  for (const message of look?.errors || []) errors.push(`look: ${message}`);
  for (const s of look?.samples || []) if (!s.deterministic) errors.push(`look ${s.width}x${s.height} n=${s.fixtures} is not deterministic`);
  await writeFile(path.join(out, 'summary.json'), JSON.stringify({environment, rows, look: look?.samples ?? null, errors}, null, 1));
  const md = markdown({environment, rows, look, errors});
  await writeFile(path.join(out, 'summary.md'), md);
  process.stdout.write(md);
  return errors.length ? 1 : 0;
}

if (process.argv[1] && fileURLToPath(import.meta.url) === path.resolve(process.argv[1])) process.exitCode = await main(process.argv[2] || 'target/gpu-bench');
