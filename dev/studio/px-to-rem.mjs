#!/usr/bin/env node
// Convert px lengths in Studio sheets to rem/em per docs/style-guide.md,
// section 1, without changing what renders:
//   properties  ÷ 14 (the root)            21px -> 1.5rem
//   @media      ÷ 16 (browser initial)     600px -> 37.5rem
//   @container  ÷ 14 (the root)
// A converted value that equals a token exactly becomes the token (spacing on
// padding/margin/gap/inset, type on font-size, radius on border-radius); a
// 1/2/3px border or outline width becomes the --line-width* token. Nothing
// is rounded to a nearby token: that would move layout, and is a judgement
// for a person per rule. Custom properties convert too, except those script
// reads back as px numbers (found by scanning src/studio and js for "--name").
//
//   node dev/studio/px-to-rem.mjs [--check] resources/studio/foo.css ...
//
// --check prints the count of px left per file and exits 1 if any remain.
import {readFileSync, readdirSync, statSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';

// Custom properties that ClojureScript or JS read back as numbers
// (getPropertyValue + parseFloat) keep px; the rest convert like any length.
function scriptReadProps(roots = ['src/studio', 'js']) {
  const names = new Set();
  const walk = dir => {
    let entries = [];
    try { entries = readdirSync(dir); } catch { return; }
    for (const e of entries) {
      const f = join(dir, e);
      if (statSync(f).isDirectory()) walk(f);
      else if (/\.(cljs|cljc|js|mjs)$/.test(e)) for (const m of readFileSync(f, 'utf8').matchAll(/["'](--[a-z0-9-]+)["']/g)) names.add(m[1]);
    }
  };
  roots.forEach(walk);
  return names;
}
let readProps;

const tokens = {
  space: {'.125': '3xs', '.25': 'xxs', '.5': 'xs', '.75': 's', '1': 'm', '1.5': 'l', '2': 'xl', '2.5': 'xxl', '3': '3xl'},
  font: {'.625': '3xs', '.7': 'xxs', '.8': 'xs', '.9': 's', '1': 'm', '1.15': 'l', '1.5': 'xl', '2': 'xxl', '2.5': '3xl'},
  radius: {'.1': 'xxs', '.2': 'xs', '.4': 's', '.6': 'm', '1': 'l', '1.5': 'xl', '2': 'xxl'},
};
const lineWidths = {1: 'var(--line-width-hair)', 2: 'var(--line-width)', 3: 'var(--line-width-lg)'};

const spaceProps = /^(padding|margin|gap|row-gap|column-gap|inset|top|right|bottom|left)(-|$)/;
const borderWidthProps = /^(border(-(top|right|bottom|left|block|inline)(-(start|end))?)?(-width)?|outline(-width)?)$/;

// Four decimals, rounded away from zero. Chrome truncates lengths to its
// 1/64px layout unit, so 4px written as .2857rem (3.9998px) lays out as
// 3.984px and a long list of rows drifts by whole pixels; .2858rem (4.0012px)
// truncates back to exactly 4px.
export function num(n, places = 4) {
  const f = 10 ** places;
  const s = (Math.sign(n) * Math.ceil(Math.abs(n) * f - 1e-9) / f).toString();
  return s.replace(/^(-?)0\./, '$1.');
}

function tokenFor(prop, rem) {
  const family = prop === 'font-size' ? 'font'
    : /^border(-[a-z]+)*-radius$/.test(prop) ? 'radius'
    : spaceProps.test(prop) ? 'space' : null;
  const step = family && tokens[family][rem];
  return step ? `var(--${family}-${step})` : null;
}

const pxRe = /(^|[^\w.#-])(-?\d*\.?\d+)px\b/g;

export function convertValue(prop, value) {
  if (/url\(/.test(value)) return value;
  // Quoted strings (content: "…") are text, not lengths.
  if (/["']/.test(value)) {
    return value.split(/("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')/)
      .map((part, i) => i % 2 ? part : convertValue(prop, part)).join('');
  }
  const single = value.trim().match(/^(-?\d*\.?\d+)px$/);
  return value.replace(pxRe, (whole, pre, n) => {
    const px = Number(n);
    if (px === 0) return pre + '0';
    if (borderWidthProps.test(prop) && lineWidths[px] && !/radius/.test(prop)) return pre + lineWidths[px];
    const rem = num(px / 14);
    const token = tokenFor(prop, rem.replace(/^-/, ''));
    if (token && !rem.startsWith('-') && (single || prop !== 'font-size')) return pre + token;
    if (token && rem.startsWith('-') && spaceProps.test(prop)) return pre + `calc(-1 * ${token})`;
    return pre + rem + 'rem';
  });
}

export function convertPrelude(prelude) {
  const divisor = /^\s*@media/.test(prelude) ? 16 : /^\s*@container/.test(prelude) ? 14 : null;
  if (!divisor) return prelude;
  return prelude.replace(pxRe, (whole, pre, n) => pre + (Number(n) === 0 ? '0' : num(Number(n) / divisor) + 'rem'));
}

// A small CSS walker: comments and strings pass through, at-rule preludes
// and declarations are converted. Enough for Studio's hand-written sheets.
export function convert(css) {
  let out = '', i = 0;
  const stack = [];
  let buf = '';
  const flushDecl = () => {
    // buf holds "prop: value" text (possibly with leading whitespace).
    const m = buf.match(/^(\s*)([-a-zA-Z]+)(\s*:)([\s\S]*)$/);
    readProps ??= scriptReadProps();
    if (m && !(m[2].startsWith('--') && readProps.has(m[2]))) out += m[1] + m[2] + m[3] + convertValue(m[2].toLowerCase(), m[4]);
    else out += buf;
    buf = '';
  };
  while (i < css.length) {
    const c = css[i];
    if (c === '/' && css[i + 1] === '*') {
      const end = css.indexOf('*/', i + 2);
      const stop = end < 0 ? css.length : end + 2;
      buf += css.slice(i, stop); i = stop; continue;
    }
    if (c === '"' || c === "'") {
      let j = i + 1;
      while (j < css.length && css[j] !== c) j += css[j] === '\\' ? 2 : 1;
      buf += css.slice(i, j + 1); i = j + 1; continue;
    }
    if (c === '{') {
      // buf is a selector or an at-rule prelude.
      out += convertPrelude(buf) + '{';
      stack.push(/^\s*@(media|container|supports|layer|starting-style)/.test(buf) ? 'group' : 'rule');
      buf = ''; i++; continue;
    }
    if (c === ';') {
      if (stack.at(-1) === 'rule') flushDecl(); else { out += buf; buf = ''; }
      out += ';'; i++; continue;
    }
    if (c === '}') {
      if (stack.at(-1) === 'rule' && buf.trim()) flushDecl(); else { out += buf; buf = ''; }
      stack.pop(); out += '}'; i++; continue;
    }
    buf += c; i++;
  }
  return out + buf;
}

export function remainingPx(css) {
  return (css.replace(/\/\*[\s\S]*?\*\//g, '').match(/\d px\b|\dpx\b/g) || []).length;
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const args = process.argv.slice(2);
  const check = args[0] === '--check';
  const files = check ? args.slice(1) : args;
  let left = 0;
  for (const f of files) {
    const css = readFileSync(f, 'utf8');
    if (check) {
      const n = remainingPx(css);
      left += n;
      console.log(`${String(n).padStart(5)} px  ${f}`);
    } else {
      const next = convert(css);
      if (next !== css) writeFileSync(f, next);
      console.log(`${f}: ${remainingPx(css)} -> ${remainingPx(next)} px`);
    }
  }
  if (check && left) process.exit(1);
}
