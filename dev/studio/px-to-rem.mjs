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
//   node dev/studio/px-to-rem.mjs --preludes resources/studio/foo.css ...
//
// --preludes converts only @media/@container conditions. Breakpoints must all
// be in the same unit: a rem @media follows the browser's text size, a px one
// doesn't, so a pair of rules split across units (e.g. the bottom nav) would
// both apply between them when someone has changed their text size.
//
// --check prints the count of px left per file and exits 1 if any remain.
import {readFileSync, readdirSync, statSync, writeFileSync} from 'node:fs';
import {join, dirname} from 'node:path';
import {fileURLToPath} from 'node:url';

const repoRoot = join(dirname(fileURLToPath(import.meta.url)), '..', '..');

// Custom properties that ClojureScript or JS read back as numbers
// (getPropertyValue + parseFloat) keep px; the rest convert like any length.
function scriptReadProps(roots = ['src/studio', 'js', 'dev/studio'].map(d => join(repoRoot, d))) {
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
  // Quoted strings (content: "…") and url(…) are text, not lengths.
  if (/["']|url\(/.test(value)) {
    return value.split(/("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|url\([^)]*\))/)
      .map((part, i) => i % 2 ? part : convertValue(prop, part)).join('');
  }
  const single = value.trim().match(/^(-?\d*\.?\d+)px$/);
  return value.replace(pxRe, (whole, pre, n) => {
    const px = Number(n);
    // A bare 0 is only a length outside calc()/min()/… and custom properties:
    // calc(100% - 0) and var(--x) where --x:0 feeds calc are invalid.
    if (px === 0) return pre + (prop.startsWith('--') || /\(/.test(value) ? '0rem' : '0');
    if (borderWidthProps.test(prop) && lineWidths[px] && !/radius/.test(prop)) return pre + lineWidths[px];
    const rem = num(px / 14);
    const token = tokenFor(prop, rem.replace(/^-/, ''));
    if (token && !rem.startsWith('-') && (single || prop !== 'font-size')) return pre + token;
    if (token && rem.startsWith('-') && spaceProps.test(prop)) return pre + `calc(-1 * ${token})`;
    return pre + rem + 'rem';
  });
}

const leadingTrivia = /^(?:\s|\/\*[\s\S]*?\*\/)*/;
const atName = prelude => prelude.replace(leadingTrivia, '').match(/^@([-a-z]+)/)?.[1];

export function convertPrelude(prelude) {
  const at = atName(prelude);
  const divisor = at === 'media' ? 16 : at === 'container' ? 14 : null;
  if (!divisor) return prelude;
  // style() queries compare token text, not lengths.
  if (/style\(/.test(prelude)) return prelude;
  return prelude.replace(pxRe, (whole, pre, n) => pre + (Number(n) === 0 ? '0' : num(Number(n) / divisor) + 'rem'));
}

// A small CSS walker: comments and strings pass through, at-rule preludes
// and declarations are converted. Enough for Studio's hand-written sheets.
const isRoot = selector => selector != null && selector.replace(/\/\*[\s\S]*?\*\//g, '').split(',')
  .some(part => /^\s*(:root|html|html:root)\s*$/.test(part));

// A custom property script reads keeps px, and so does any property its value
// takes through var() (--slot-col: var(--slot-detail-col, 172px)).
function withIndirect(css, names) {
  const kept = new Set(names);
  let grew = true;
  while (grew) {
    grew = false;
    for (const [, name, value] of css.matchAll(/(--[\w-]+)\s*:([^;}]*)/g))
      if (kept.has(name)) for (const [, ref] of value.matchAll(/var\(\s*(--[\w-]+)/g))
        if (!kept.has(ref)) { kept.add(ref); grew = true; }
  }
  return kept;
}

export function convert(css, {preludesOnly = false} = {}) {
  readProps ??= scriptReadProps();
  const keep = withIndirect(css, readProps);
  let out = '', i = 0;
  const stack = [];
  let buf = '';
  const flushDecl = () => {
    // buf holds "prop: value" text (possibly with leading whitespace).
    const m = buf.match(/^((?:\s|\/\*[\s\S]*?\*\/)*)(-?-?[a-zA-Z_][-\w]*)(\s*:)([\s\S]*)$/);
    readProps ??= scriptReadProps();
    const prop = m && m[2].toLowerCase();
    // The root's own size can't be rem (that is the browser's 16px): it
    // becomes a percentage of the browser size, 14px -> 87.5%.
    if (m && !preludesOnly && /^(font|font-size)$/.test(prop) && isRoot(stack.at(-1)?.selector))
      // Only the size: a px line-height after the / is left for a person.
      out += m[1] + m[2] + m[3] + m[4].replace(/^(\s*(?:[^/\d\s][^\s]*\s+)*)(\d*\.?\d+)px\b/, (w, pre, n) => pre + num(Number(n) / 16 * 100) + '%');
    else if (m && !preludesOnly && !(m[2].startsWith('--') && keep.has(m[2]))) out += m[1] + m[2] + m[3] + convertValue(prop, m[4]);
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
      stack.push(['media', 'container', 'supports', 'layer', 'starting-style'].includes(atName(buf))
        ? {kind: 'group'} : {kind: 'rule', selector: buf.replace(leadingTrivia, '')});
      buf = ''; i++; continue;
    }
    if (c === ';') {
      if (stack.at(-1)?.kind === 'rule') flushDecl(); else { out += buf; buf = ''; }
      out += ';'; i++; continue;
    }
    if (c === '}') {
      if (stack.at(-1)?.kind === 'rule' && buf.trim()) flushDecl(); else { out += buf; buf = ''; }
      stack.pop(); out += '}'; i++; continue;
    }
    buf += c; i++;
  }
  return out + buf;
}

export function remainingPx(css) {
  readProps ??= scriptReadProps();
  const kept = [...readProps].map(n => n.replace(/[-]/g, '\\-')).join('|');
  return (css.replace(/\/\*[\s\S]*?\*\//g, '')
    .replace(/"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|url\([^)]*\)/g, '')
    .replace(kept ? new RegExp(`(${kept})\\s*:[^;}]*`, 'g') : /$^/, '')
    .match(/\dpx\b/gi) || []).length;
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const args = process.argv.slice(2);
  const check = args[0] === '--check', preludesOnly = args[0] === '--preludes';
  const files = check || preludesOnly ? args.slice(1) : args;
  let left = 0;
  for (const f of files) {
    const css = readFileSync(f, 'utf8');
    if (check) {
      const n = remainingPx(css);
      left += n;
      console.log(`${String(n).padStart(5)} px  ${f}`);
    } else {
      const next = convert(css, {preludesOnly});
      if (next !== css) writeFileSync(f, next);
      console.log(`${f}: ${remainingPx(css)} -> ${remainingPx(next)} px`);
    }
  }
  // Breakpoints in px anywhere make rem ones elsewhere disagree; name them
  // apart from the property px a half-converted sheet still has.
  if (check) for (const f of files) {
    const bad = readFileSync(f, 'utf8').replace(/\/\*[\s\S]*?\*\//g, '').match(/@(media|container)[^{;]*\dpx/g) || [];
    if (bad.length) console.log(`${f}: px breakpoint ${bad[0].trim()}`);
  }
  if (check && left) process.exit(1);
}
