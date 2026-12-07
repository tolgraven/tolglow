#!/usr/bin/env node
// Compare the Studio terminal engines (ghostty-web and xterm.js) on identical
// input in a real browser (#1334).
//
//   node dev/studio/terminal-bench.mjs [output-dir] [repetitions]
//
// CHROMIUM_PATH selects the browser binary (default /usr/bin/chromium). On a Mac,
// point it at Google Chrome for a real-GPU run. The script prints per-run JSON,
// then a median table, and writes results.json and one screenshot per engine
// into output-dir (default: a temporary directory).
import {createServer} from 'node:http';
import {mkdtemp, readFile, writeFile, mkdir} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, dirname} from 'node:path';
import {fileURLToPath} from 'node:url';
import {build} from 'esbuild';
import {chromium} from 'playwright-core';

const root = join(dirname(fileURLToPath(import.meta.url)), '..', '..');
const output = process.argv[2] || await mkdtemp(join(tmpdir(), 'terminal-bench-'));
const repetitions = Number(process.argv[3] || 3);
await mkdir(output, {recursive: true});

const bundle = (await build({entryPoints: [join(root, 'dev/studio/terminal-bench/page.js')], bundle: true,
                             format: 'iife', write: false, logLevel: 'warning'})).outputFiles[0].text;
const css = await readFile(join(root, 'node_modules/@xterm/xterm/css/xterm.css'), 'utf8');
const html = `<!doctype html><html><head><style>${css}body{margin:0;background:#262525}#t{width:62.5rem;height:40rem}</style></head>
<body><div id="t"></div><script src="/bench.js"></script></body></html>`;
const server = createServer((request, response) => {
  const js = request.url === '/bench.js';
  response.writeHead(200, {'Content-Type': js ? 'application/javascript' : 'text/html'});
  response.end(js ? bundle : html);
}).listen(0, '127.0.0.1');
await new Promise(resolve => server.once('listening', resolve));

const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
                                       args: ['--enable-precise-memory-info']});
const runs = [];
const browserVersion = browser.version();
try {
  for (let rep = 0; rep < repetitions; rep++) {
    for (const engine of ['xterm', 'ghostty']) {
      const page = await browser.newPage({viewport: {width: 1100, height: 700}, deviceScaleFactor: 1});
      const errors = [];
      page.on('pageerror', error => errors.push(error.message));
      page.on('crash', () => errors.push('renderer crashed'));
      await page.goto(`http://127.0.0.1:${server.address().port}/`);
      const result = await page.evaluate(id => window.runBench(id), engine);
      if (errors.length) throw new Error(`${engine}: ${errors.join('; ')}`);
      if (rep === 0) await page.screenshot({path: join(output, `${engine}.png`)});
      runs.push(result);
      console.log(JSON.stringify(result));
      await page.close();
    }
  }
} finally {
  await browser.close();
  server.close();
}

const median = values => [...values].sort((a, b) => a - b)[Math.floor(values.length / 2)];
const metric = (engine, pick) => median(runs.filter(r => r.engine === engine).map(pick));
const rows = [
  ['plain text MB/s', r => r.plain.MBps], ['256-colour SGR MB/s', r => r.sgr.MBps],
  ['Unicode/ZWJ MB/s', r => r.unicode.MBps], ['TUI redraw MB/s', r => r.tui.MBps],
  ['write → painted p50 ms', r => r.echoPaint.p50ms], ['open → first frame ms', r => r.openToFrameMs],
  ['init ms', r => r.initMs]];
console.log('\n| metric | xterm.js | ghostty-web |\n|---|---|---|');
for (const [label, pick] of rows) console.log(`| ${label} | ${metric('xterm', pick)} | ${metric('ghostty', pick)} |`);
await writeFile(join(output, 'results.json'), JSON.stringify({browser: browserVersion, runs}, null, 1) + '\n');
console.log(`\nresults: ${output}`);
