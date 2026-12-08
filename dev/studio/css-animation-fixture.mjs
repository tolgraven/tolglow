// Samples CSS animations in Chromium for tolglow.surface.css-animation-test (#1441).
// Usage: node dev/studio/css-animation-fixture.mjs > test/tolglow/surface/css_animation_browser.edn
// Each case's computed color, background-color and opacity at each time (ms since the
// animation started, delay included) become the browser's side of the comparison.
import {createRequire} from 'node:module';
const require = createRequire(import.meta.url);
const {chromium} = require('playwright');

export const cases = [
  {id: 'bezier-alternate-both', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes a { 0% { color: #ff0000 } 50% { color: rgb(0 0 255 / 50%) } 100% { color: hsl(120 100% 25%) } }',
   animation: 'a 2s cubic-bezier(0.1, 0.7, 1.0, 0.1) 0.5s 2 alternate both',
   times: [0, 250, 500, 750, 1000, 1500, 2000, 2500, 3000, 3500, 4499, 4500, 6000]},
  {id: 'steps-jump-start', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes b { from { background-color: black } to { background-color: white } }',
   animation: 'b 1s steps(4, jump-start) infinite',
   times: [0, 100, 250, 260, 500, 999, 1000, 1600]},
  {id: 'keyframe-timing-reverse', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes c { from { opacity: 0; animation-timing-function: ease-in } 40% { opacity: 1; color: orange; animation-timing-function: step-end } to { opacity: .2; color: teal } }',
   animation: 'c 1s linear reverse forwards',
   times: [0, 100, 300, 500, 599, 600, 700, 900, 1000, 1200]},
  {id: 'transparent-premultiplied', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes d { from { color: transparent } to { color: red } }',
   animation: 'd 1s linear',
   times: [0, 250, 500, 750, 1000]},
  {id: 'default-ease-fractional', base: 'rgb(10, 20, 30)',
   keyframes: '@keyframes e { 0%, 20% { color: #0f0 } 100% { color: #00f8 } }',
   animation: 'e 800ms 1.5 alternate-reverse forwards',
   times: [0, 100, 200, 400, 800, 1000, 1199, 1200, 2000]},
  {id: 'zero-duration-infinite', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes z { from { color: red } to { color: blue } }',
   animation: 'z 0s infinite alternate both', times: [0, 10, 500]},
  {id: 'exact-interior-offset', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes m { 0% { color: red } 50% { color: blue; animation-timing-function: steps(2, jump-start) } 100% { color: lime } }',
   animation: 'm 1s linear', times: [0, 250, 500, 750]},
  {id: 'overshooting-bezier', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes o { from { background-color: rgba(255, 0, 0, .5); opacity: .5 } to { background-color: blue; opacity: 1 } }',
   animation: 'o 1s cubic-bezier(0.5, -1, 0.5, 2)', times: [0, 100, 300, 500, 800, 999]},
  {id: 'steps-before-flag', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes bf { from { color: red } to { color: blue } }',
   animation: 'bf 1s steps(2, jump-start) 500ms backwards', times: [0, 250, 600, 1000, 1499]},
  {id: 'steps-reverse-forwards', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes rf { from { color: red } to { color: blue } }',
   animation: 'rf 1s steps(4) reverse forwards', times: [0, 999, 1000, 1500]},
  {id: 'negative-delay', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes nd { from { color: red } to { color: blue } }',
   animation: 'nd 1s linear -0.25s 2 alternate', times: [0, 250, 750, 1500, 1749, 2000]},
  {id: 'named-colours-hue-units', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes nc { from { color: darkred; background-color: hsl(0.5turn 100% 50%) } to { color: rebeccapurple; background-color: hsl(3.14159rad 50% 50%) } }',
   animation: 'nc 1s linear', times: [0, 500]},
  {id: 'same-offset-timing', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes so { 0% { color: red; animation-timing-function: linear } 0% { opacity: 0; animation-timing-function: ease-in } 100% { color: blue; opacity: 1 } }',
   animation: 'so 1s ease', times: [250, 500]},
  {id: 'important-and-invalid-selector', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes im { from { color: red !important; background-color: lime } 0%, 150% { opacity: 0 } to { color: blue } }',
   animation: 'im 1s linear', times: [0, 500]},
  {id: 'keyword-name', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes reverse { from { color: red } to { color: blue } }',
   animation: '1s linear normal reverse', times: [500]},
  {id: 'quoted-name', base: 'rgb(0, 0, 0)',
   keyframes: '@keyframes q { from { color: red } to { color: blue } }',
   animation: '"q" 1s linear', times: [500]},
];

async function main() {
  const browser = await chromium.launch();
  const page = await browser.newPage();
  const out = [];
  for (const c of cases) {
    // A fresh page per case: a reused element would carry over a running animation.
    await page.setContent('<!doctype html><html><head><style id="s"></style></head><body><div id="x">x</div></body></html>');
    const samples = await page.evaluate(({keyframes, animation, base, times}) => {
      document.getElementById('s').textContent = keyframes + `\n#x { color: ${base}; animation: ${animation}; }`;
      const el = document.getElementById('x');
      const anim = el.getAnimations()[0];
      if (anim) anim.pause();
      return times.map(t => { if (anim) anim.currentTime = t; const cs = getComputedStyle(el);
        return [t, cs.color, cs.backgroundColor, cs.opacity]; });
    }, c);
    out.push({...c, samples});
  }
  await browser.close();
  const s = x => JSON.stringify(x);
  console.log(';; Generated by dev/studio/css-animation-fixture.mjs in Chromium; do not edit by hand.');
  console.log('[');
  for (const c of out) {
    console.log(` {:id ${s(c.id)} :base ${s(c.base)}\n  :keyframes ${s(c.keyframes)}\n  :animation ${s(c.animation)}\n  :samples [${c.samples.map(([t, col, bg, op]) => `[${t} ${s(col)} ${s(bg)} ${s(op)}]`).join('\n            ')}]}`);
  }
  console.log(']');
}

main();
