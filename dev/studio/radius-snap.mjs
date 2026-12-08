#!/usr/bin/env node
// Snap every Studio corner radius onto the one near-zero token (Joen,
// 2026-12-08: straight rectangles everywhere, "the tiniest corner radius").
//
//   node dev/studio/radius-snap.mjs            rewrite resources/studio/*.css
//   node dev/studio/radius-snap.mjs --check    list offenders, exit 1 if any
//
// Kept as written: 0, inherit, var(--radius) and var(--radius-round). 50%
// (true circles: dots, knobs, LEDs) becomes var(--radius-round); every other
// length or token in a border-*-radius value becomes var(--radius). push-display.css is the Push 3
// framebuffer and keeps its own drawing.
import fs from 'node:fs';
import path from 'node:path';

const dir = 'resources/studio';
const skip = new Set(['push-display.css']);
const check = process.argv.includes('--check');

const keep = (part) =>
  /^(0|0?\.0+|0(px|rem|em)|inherit|initial|unset|var\(--radius\)|var\(--radius-round\)|var\(--glass-radius\))$/.test(part);

// Split a radius value on whitespace and "/", leaving var(...) intact.
const parts = (value) => value.match(/var\([^)]*\)|\/|[^\s/]+/g) ?? [];

function snapValue(value) {
  const bang = value.match(/\s*!important\s*$/);
  const body = bang ? value.slice(0, bang.index) : value;
  const mapped = parts(body.trim())
    .map((p) => (p === '/' || keep(p) ? p : p === '50%' ? 'var(--radius-round)' : 'var(--radius)'));
  // Four equal corners say it once.
  const snapped = (new Set(mapped).size === 1 ? mapped.slice(0, 1) : mapped).join(' ');
  return snapped + (bang ? bang[0] : '');
}

const decl = /(border(?:-(?:top|bottom|start|end)-(?:left|right|start|end))?-radius\s*:\s*)([^;}]+)/g;
let offenders = 0;
for (const file of fs.readdirSync(dir).filter((f) => f.endsWith('.css') && !skip.has(f)).sort()) {
  const p = path.join(dir, file);
  const src = fs.readFileSync(p, 'utf8');
  let changed = 0;
  const out = src.replace(decl, (m, head, value) => {
    // Keep trailing spaces outside the value so formatting survives.
    const trail = value.match(/\s*$/)[0];
    const v = value.slice(0, value.length - trail.length);
    const s = snapValue(v);
    if (s === v) return m;
    changed++;
    if (check) console.log(`${p}: ${head.trim()} ${v}`);
    return head + s + trail;
  });
  offenders += changed;
  if (!check && changed) {
    fs.writeFileSync(p, out);
    console.log(`${p}: ${changed}`);
  }
}
if (check && offenders) {
  console.error(`${offenders} radius value(s) off the token; run node dev/studio/radius-snap.mjs`);
  process.exit(1);
}
