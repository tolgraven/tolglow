#!/usr/bin/env node
// Record every rendered element's box and resolved sizes in each Studio view,
// or compare two such records. A pure unit change (px -> rem at the 14px
// root) must leave both unchanged, so a CSS migration can be checked against
// the running release build rather than by eye.
//
//   node dev/studio/layout-snapshot.mjs record <origin> <out.json> [views...]
//   node dev/studio/layout-snapshot.mjs compare <before.json> <after.json> [tolerance-px]
//   node dev/studio/layout-snapshot.mjs ab <origin> <git-rev> <sheet.css>... [-- views...]
//
// ab swaps each sheet in the open page between its content at <git-rev> and
// the working tree, recording A, B, A again within a second. Live readouts
// barely move in that time, and a difference only counts when both A records
// agree and B differs from them, so it isolates what the sheets change.
//
// Each view is opened at a phone, a tablet and a desktop size (touch on the
// first two), with the transport paused so live clocks settle. Elements are
// keyed by their DOM path; text content is ignored, so changing readouts don't
// count, but a readout that changes width moves its neighbours: record twice
// before a change to see the noise floor.
import {readFileSync, writeFileSync} from 'node:fs';

const viewports = [
  {name: 'phone', width: 390, height: 844, touch: true},
  {name: 'tablet', width: 1024, height: 768, touch: true},
  {name: 'desktop', width: 1440, height: 900, touch: false},
];
const defaultViews = ['perform', 'compose', 'rig', 'library', 'assistant', 'connections', 'develop', 'debug'];
const props = ['font-size', 'line-height', 'padding-top', 'padding-right', 'padding-bottom', 'padding-left',
  'margin-top', 'margin-right', 'margin-bottom', 'margin-left', 'border-top-width', 'border-left-width',
  'border-top-left-radius', 'row-gap', 'column-gap', 'width', 'height', 'box-shadow', 'outline-width',
  'letter-spacing', 'transform', 'display', 'color', 'background-color', 'background-image', 'opacity',
  'grid-template-columns'];

const snapshot = props => page => page.evaluate(props => {
  const rows = [];
  const path = el => {
    const parts = [];
    for (let e = el; e && e !== document.body; e = e.parentElement) {
      const i = e.parentElement ? [...e.parentElement.children].indexOf(e) : 0;
      parts.push(e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + ':' + i);
    }
    return parts.reverse().join('>');
  };
  for (const el of document.body.querySelectorAll('*')) {
    if (el.closest('svg') && el.tagName.toLowerCase() !== 'svg') continue;
    const r = el.getBoundingClientRect();
    if (!r.width && !r.height) continue;
    const cs = getComputedStyle(el);
    if (cs.visibility === 'hidden') continue;
    rows.push({path: path(el), cls: typeof el.className === 'string' ? el.className.slice(0, 80) : '',
               rect: [r.x + scrollX, r.y + scrollY, r.width, r.height].map(n => Math.round(n * 100) / 100),
               style: props.map(p => cs.getPropertyValue(p))});
  }
  return rows;
}, props);

async function ab(origin, rev, sheets, views) {
  const {execFileSync} = await import('node:child_process');
  const {chromium} = await import('playwright-core');
  const names = sheets.map(f => f.split('/').at(-1));
  if (new Set(names).size !== names.length) throw new Error(`sheet file names must be unique: ${names}`);
  // rev:./path resolves against the current directory, like readFileSync.
  const versions = Object.fromEntries(sheets.map((f, i) => [names[i], {
    a: execFileSync('git', ['show', `${rev}:./${f.replace(/^\.\//, '')}`], {encoding: 'utf8'}), b: readFileSync(f, 'utf8')}]));
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
  const take = snapshot(props);
  let total = 0;
  try {
    for (const vp of viewports) {
      const context = await browser.newContext({viewport: {width: vp.width, height: vp.height}, hasTouch: vp.touch,
                                                reducedMotion: 'reduce'});
      await context.route(/\/studio\/[^/?]+\.css\?ab=[ab]$/, route => {
        const url = new URL(route.request().url());
        const v = versions[url.pathname.split('/').at(-1)];
        route.fulfill({contentType: 'text/css', body: v[url.searchParams.get('ab')]});
      });
      const page = await context.newPage();
      const use = async which => {
        // A sheet with no <link> (e.g. pulled in by @import) or one that fails
        // to load would make A and B the same page: fail instead of passing.
        const problem = await page.evaluate(async ({names, which}) => {
          const links = [...document.querySelectorAll('link[rel=stylesheet]')]
            .filter(l => names.includes(new URL(l.href).pathname.split('/').at(-1)));
          const found = new Set(links.map(l => new URL(l.href).pathname.split('/').at(-1)));
          const missing = names.filter(n => !found.has(n));
          if (missing.length) return `no <link> for ${missing.join(', ')}`;
          const failed = await Promise.all(links.map(l => new Promise(ok => {
            l.onload = () => ok(null); l.onerror = () => ok(l.href);
            l.href = new URL(l.href).pathname + '?ab=' + which;
          })));
          await new Promise(ok => requestAnimationFrame(() => requestAnimationFrame(ok)));
          return failed.filter(Boolean).length ? `failed to load ${failed.filter(Boolean)}` : null;
        }, {names: Object.keys(versions), which});
        if (problem) throw new Error(problem);
        return take(page);
      };
      for (const view of views) {
        await page.goto(`${origin}/${view}`, {waitUntil: 'domcontentloaded'});
        // EXTRA_CSS: a sheet the server doesn't serve yet (tokens.css before
        // it lands), put first in <head> for both A and B.
        if (process.env.EXTRA_CSS) await page.evaluate(css => {
          const s = document.createElement('style'); s.textContent = css; document.head.prepend(s);
        }, readFileSync(process.env.EXTRA_CSS, 'utf8'));
        await page.waitForTimeout(2500);
        await page.addStyleTag({content: '*,*::before,*::after{animation-play-state:paused!important;transition:none!important;caret-color:transparent!important}'});
        const a1 = await use('a'), b = await use('b'), a2 = await use('a');
        const diffs = abDiff(a1, b, a2, 0.5);
        total += diffs.length;
        console.log(`${vp.name}/${view}: ${a1.length} elements, ${diffs.length} differences`);
        diffs.slice(0, 12).forEach(d => console.log('   ' + d));
      }
      await context.close();
    }
  } finally { await browser.close(); }
  console.log(total ? `${total} differences` : 'identical');
  process.exit(total ? 1 : 0);
}

function abDiff(a1, b, a2, tol) {
  const ma2 = new Map(a2.map(r => [r.path, r])), mb = new Map(b.map(r => [r.path, r]));
  const diffs = [];
  for (const r1 of a1) {
    const r2 = ma2.get(r1.path), rb = mb.get(r1.path);
    if (!r2) continue;
    const name = r1.cls || r1.path.split('>').at(-1);
    if (!rb) { diffs.push(`gone ${name}`); continue; }
    const boxSame = (x, y) => x.rect.every((n, i) => Math.abs(n - y.rect[i]) <= tol);
    if (boxSame(r1, r2) && !boxSame(r1, rb)) diffs.push(`box  ${name} ${r1.rect} -> ${rb.rect}`);
    r1.style.forEach((v, i) => {
      if (close(v, r2.style[i], tol) && !close(v, rb.style[i], tol)) diffs.push(`${props[i].padEnd(12)} ${name}: ${v} -> ${rb.style[i]}`);
    });
  }
  // Elements only B renders (e.g. a rule that newly shows something).
  const ma1 = new Map(a1.map(r => [r.path, r]));
  for (const rb of b) if (!ma1.has(rb.path) && !ma2.has(rb.path)) diffs.push(`new  ${rb.cls || rb.path.split('>').at(-1)}`);
  return diffs;
}

async function record(origin, out, views) {
  const {chromium} = await import('playwright-core');
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || undefined});
  const result = {};
  try {
    for (const vp of viewports) {
      const context = await browser.newContext({viewport: {width: vp.width, height: vp.height}, hasTouch: vp.touch,
                                                reducedMotion: 'reduce'});
      const page = await context.newPage();
      for (const view of views) {
        await page.goto(`${origin}/${view}`, {waitUntil: 'domcontentloaded'});
        await page.waitForTimeout(2500);
        // Freeze CSS animation and transitions mid-flight so they can't differ.
        await page.addStyleTag({content: '*,*::before,*::after{animation-play-state:paused!important;transition:none!important;caret-color:transparent!important}'});
        await page.waitForTimeout(300);
        result[`${vp.name}/${view}`] = await snapshot(props)(page);
      }
      await context.close();
    }
  } finally { await browser.close(); }
  writeFileSync(out, JSON.stringify({props, result}));
  console.log(`recorded ${Object.keys(result).length} view/size pairs to ${out}`);
}

// Resolved lengths in a style value, so 9.9998px and 10px compare equal.
// Only px numbers get the tolerance; alpha, scale and the like must match.
const numRe = /(-?\d*\.?\d+(?:e-?\d+)?)(px)?/g;
const close = (a, b, tol) => {
  if (a === b) return true;
  const na = [...a.matchAll(numRe)], nb = [...b.matchAll(numRe)];
  if (na.length !== nb.length || a.replace(numRe, '#$2') !== b.replace(numRe, '#$2')) return false;
  return na.every((m, i) => Math.abs(Number(m[1]) - Number(nb[i][1])) <= (m[2] ? tol : 1e-4));
};

function compare(beforeFile, afterFile, tol) {
  const before = JSON.parse(readFileSync(beforeFile, 'utf8')), after = JSON.parse(readFileSync(afterFile, 'utf8'));
  let total = 0;
  for (const key of Object.keys(before.result)) {
    const a = new Map(before.result[key].map(r => [r.path, r])), b = new Map((after.result[key] || []).map(r => [r.path, r]));
    const diffs = [];
    for (const [p, ra] of a) {
      const rb = b.get(p);
      if (!rb) { diffs.push(`gone ${p} .${ra.cls}`); continue; }
      if (!ra.rect.every((n, i) => Math.abs(n - rb.rect[i]) <= tol)) diffs.push(`box  ${ra.cls || p.split('>').at(-1)} ${ra.rect} -> ${rb.rect}`);
      ra.style.forEach((v, i) => { if (!close(v, rb.style[i], tol)) diffs.push(`${before.props[i].padEnd(12)} ${ra.cls || p.split('>').at(-1)}: ${v} -> ${rb.style[i]}`); });
    }
    for (const p of b.keys()) if (!a.has(p)) diffs.push(`new  ${p}`);
    total += diffs.length;
    console.log(`${key}: ${a.size} elements, ${diffs.length} differences`);
    diffs.slice(0, 15).forEach(d => console.log('   ' + d));
  }
  console.log(total ? `${total} differences` : 'identical');
  process.exit(total ? 1 : 0);
}

const [mode, ...rest] = process.argv.slice(2);
if (mode === 'record') await record(rest[0], rest[1], rest.length > 2 ? rest.slice(2) : defaultViews);
else if (mode === 'compare') compare(rest[0], rest[1], Number(rest[2] ?? 0.5));
else if (mode === 'ab') {
  const split = rest.indexOf('--');
  const sheets = rest.slice(2, split < 0 ? undefined : split);
  await ab(rest[0], rest[1], sheets, split < 0 ? defaultViews : rest.slice(split + 1));
}
else { console.error('usage: layout-snapshot.mjs record <origin> <out.json> [views] | compare <a> <b> [tol]'); process.exit(2); }
