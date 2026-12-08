#!/usr/bin/env node
// Snap raw rem font sizes onto the --font-* scale (#1449).
// Nearest token by size; anything under --font-3xs rises to it (the floor).
// Leaves em, calc(), 13px reading text, near-zero hiding tricks and headings above --font-l
// (those jump 2px either way; a separate pass) alone, and skips sheets that
// size text from their own geometry (knob.css: SVG user units / --knob-size;
// push-display.css: the Push framebuffer). Usage: font-snap.mjs [--write] sheets…
import fs from 'node:fs';
const tokens = {'3xs': .6429, xxs: .7143, xs: .7858, s: .8572, m: 1, l: 1.1429, xl: 1.5, xxl: 2, '3xl': 2.5};
const skip = new Set(['tokens.css', 'knob.css', 'push-display.css']);
const write = process.argv.includes('--write');
const files = process.argv.slice(2).filter(a => !a.startsWith('--'));
const nearest = v => {
  if (v < tokens['3xs']) return '3xs';
  let best; for (const [k, t] of Object.entries(tokens)) if (!best || Math.abs(t - v) < Math.abs(tokens[best] - v)) best = k;
  return best;
};
const tally = {};
for (const f of files) {
  if (skip.has(f.split('/').pop())) continue;
  const src = fs.readFileSync(f, 'utf8');
  const out = src.replace(/font-size:(\s*)(\d*\.?\d+)rem(?=\s*(!important)?\s*[;}])/g, (m, sp, num) => {
    const v = parseFloat(num);
    // .9286rem (13px) sits exactly between s and m; it is mostly reading
    // text, so it stays until the scale gets a 13px step.
    if (v < .1 || v > 1.2 || num === '.9286') return m; // tokens mirror resources/studio/tokens.css
    const k = nearest(v);
    const key = `${num}rem → --font-${k}`; tally[key] = (tally[key] || 0) + 1;
    return `font-size:${sp}var(--font-${k})`;
  });
  if (write && out !== src) fs.writeFileSync(f, out);
}
for (const [k, n] of Object.entries(tally).sort((a, b) => parseFloat(a[0]) - parseFloat(b[0]))) console.log(String(n).padStart(4), k);
