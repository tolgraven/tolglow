#!/usr/bin/env node
// Snap every Studio corner radius onto the one near-zero token (Joen,
// 2026-12-08: straight rectangles everywhere, "the tiniest corner radius").
//
//   node dev/studio/radius-snap.mjs            rewrite resources/studio/*.css
//   node dev/studio/radius-snap.mjs --check    list offenders, exit 1 if any
//
// Kept as written: 0, inherit/initial/unset, var(--radius), var(--radius-round)
// and var(--glass-radius). Any other zero becomes 0; 50% (true circles: dots,
// knobs, LEDs) becomes var(--radius-round); every other length, token or
// calc() in a border-*-radius value becomes var(--radius). push-display.css
// is the Push 3 framebuffer and keeps its own drawing.
import fs from 'node:fs';
import path from 'node:path';

const dir = 'resources/studio';
const skip = new Set(['push-display.css']);
const check = process.argv.includes('--check');

// Same allowed set as tolglow.studio.ui.radius-test.
const allowed = new Set(['0', 'inherit', 'initial', 'unset', 'var(--radius)', 'var(--radius-round)', 'var(--glass-radius)']);
const zero = /^[+-]?0*\.?0+(px|rem|em|%)?$/;

// Split a radius value on whitespace and "/", keeping any fn(...) whole.
const parts = (value) => value.match(/[\w-]*\((?:[^()]|\([^()]*\))*\)|\/|[^\s/]+/g) ?? [];

function snapPart(p) {
  if (p === '/' || allowed.has(p)) return p;
  if (zero.test(p)) return '0';
  if (p === '50%') return 'var(--radius-round)';
  return 'var(--radius)';
}

function snapValue(value) {
  const bang = value.match(/\s*!\s*important\s*$/i);
  const body = (bang ? value.slice(0, bang.index) : value).trim();
  const mapped = parts(body).map(snapPart);
  // Equal corners (either side of a "/") say it once.
  const radii = mapped.filter((p) => p !== '/');
  const snapped = new Set(radii).size === 1 ? radii[0] : mapped.join(' ');
  return snapped + (bang ? ' !important' : '');
}

// A border-*-radius declaration (not a custom property ending in it).
const decl = /(?<![\w-])(border(?:-(?:top|bottom|start|end)-(?:left|right|start|end))?-radius\s*:\s*)([^;}]+)/g;
// Comments are blanked to equal-length runs so offsets stay put.
const blankComments = (css) => css.replace(/\/\*[\s\S]*?\*\//g, (c) => c.replace(/[^\n]/g, ' '));

let offenders = 0;
for (const file of fs.readdirSync(dir).filter((f) => f.endsWith('.css') && !skip.has(f)).sort()) {
  const p = path.join(dir, file);
  const src = fs.readFileSync(p, 'utf8');
  const scan = blankComments(src);
  let changed = 0;
  let out = '';
  let last = 0;
  for (const m of scan.matchAll(decl)) {
    const [, head, value] = m;
    // Keep trailing spaces outside the value so formatting survives.
    const v = value.replace(/\s+$/, '');
    const s = snapValue(v);
    if (s === v) continue;
    changed++;
    if (check) console.log(`${p}: ${head.trim()} ${v}`);
    const at = m.index + head.length;
    out += src.slice(last, at) + s;
    last = at + v.length;
  }
  out += src.slice(last);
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
