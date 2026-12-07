// Studio terminal emulator benchmark page (#1334). Bundled and driven by
// dev/studio/terminal-bench.mjs; both engines receive identical bytes in the
// 64 KiB pages Studio's output stream delivers.
import { init as ghosttyInit, Terminal as GTerminal } from 'ghostty-web';
import { Terminal as XTerminal } from '@xterm/xterm';

const enc = new TextEncoder();
function rng(seed) { let s = seed >>> 0; return () => (s = (s * 1664525 + 1013904223) >>> 0) / 4294967296; }
function workloads() {
  const r = rng(42), out = {};
  const words = 'the quick brown fox jumps over lazy dog lighting cue fixture beat phrase'.split(' ');
  let plain = ''; while (plain.length < 4e6) { let line = ''; while (line.length < 100) line += words[(r()*words.length)|0] + ' '; plain += line + '\r\n'; }
  out.plain = plain;
  let sgr = ''; while (sgr.length < 4e6) { let line = ''; for (let i = 0; i < 20; i++) line += `\x1b[38;5;${(r()*256)|0}m${words[(r()*words.length)|0]}\x1b[0m `; sgr += line + '\r\n'; }
  out.sgr = sgr;
  const uni = ['日本語', 'λ→∞', '🦆', 'Ångström', 'ñandú', '👩‍💻', 'देवनागरी']; let u = '';
  while (u.length < 1.5e6) { let line = ''; for (let i = 0; i < 15; i++) line += uni[(r()*uni.length)|0] + ' '; u += line + '\r\n'; }
  out.unicode = u;
  let tui = ''; for (let f = 0; f < 600; f++) { tui += '\x1b[H'; for (let y = 1; y <= 40; y++) { tui += `\x1b[${y};1H\x1b[2K\x1b[48;5;${(f+y)%256}m`; for (let x = 0; x < 118; x++) tui += String.fromCharCode(33 + ((x*7+y*3+f)%90)); tui += '\x1b[0m'; } }
  out.tui = tui;
  return out;
}
const frame = () => new Promise(r => requestAnimationFrame(() => requestAnimationFrame(r)));
async function run(engine, only) {
  const host = document.getElementById('t');
  const t0 = performance.now();
  if (engine === 'ghostty') await ghosttyInit();
  const tInit = performance.now() - t0;
  const opts = { cols: 120, rows: 40, scrollback: 3000, fontSize: 13, fontFamily: 'monospace' };
  const term = engine === 'ghostty' ? new GTerminal(opts) : new XTerminal(opts);
  const t1 = performance.now(); term.open(host); await frame(); const tOpen = performance.now() - t1;
  const wl = workloads(); const results = { engine, initMs: +tInit.toFixed(1), openToFrameMs: +tOpen.toFixed(1) };
  for (const [name, text] of Object.entries(wl)) { if (only && only !== name) continue;
    const bytes = enc.encode(text); const chunk = 65536; // Studio delivers <=64 KiB pages
    term.reset(); await frame();
    const s = performance.now();
    await new Promise(res => { for (let i = 0; i < bytes.length; i += chunk) { const last = i + chunk >= bytes.length; term.write(bytes.subarray(i, i + chunk), last ? res : undefined); } });
    await frame();
    const ms = performance.now() - s;
    results[name] = { MB: +(bytes.length/1e6).toFixed(2), ms: +ms.toFixed(0), MBps: +(bytes.length/1e6/(ms/1000)).toFixed(2) };
  }
  // keystroke-like echo: small write -> first animation frame where it is actually painted
  const canvas = host.querySelector('canvas'); const ctx = canvas && canvas.getContext('2d', { willReadFrequently: true });
  const snap = () => { if (engine === 'ghostty') { const d = ctx.getImageData(0, 0, canvas.width, canvas.height).data; let h = 0; for (let i = 0; i < d.length; i += 64) h = (h * 31 + d[i]) | 0; return h; } return host.querySelector('.xterm-rows').textContent; };
  term.reset(); await frame();
  const lat = [];
  for (let i = 0; i < 120; i++) {
    const before = snap(); const s = performance.now(); let frames = 0;
    term.write(`k${i} `);
    while (snap() === before && frames < 30) { await new Promise(r => requestAnimationFrame(r)); frames++; }
    lat.push([performance.now() - s, frames]);
  }
  const ms = lat.map(x => x[0]).sort((a,b)=>a-b), fr = lat.map(x => x[1]).sort((a,b)=>a-b);
  results.echoPaint = { p50ms: +ms[60].toFixed(1), p95ms: +ms[114].toFixed(1), p50frames: fr[60], p95frames: fr[114] };
  if (performance.memory) results.heapMB = +(performance.memory.usedJSHeapSize/1e6).toFixed(1);
  return results;
}
window.runBench = run;
