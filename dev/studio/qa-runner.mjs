// Run Studio browser QA scripts from dev/studio/qa-manifest.mjs (#1290).
//
//   bin/studio-qa                 run every :nightly entry
//   bin/studio-qa knobs timeline  run the named entries (any status but manual)
//   bin/studio-qa --check         fail when a browser script has no manifest entry
//   bin/studio-qa --list          print entries and their status
//
// Each entry gets a fresh JVM host on a free port, its own output directory
// under target/studio-qa/<name>, a timeout, and a line in report.json. Build
// the optimized Studio first (npm run studio:build). CHROMIUM_PATH names the
// browser; the scripts pass it to playwright-core.
import {spawn, execFileSync} from 'node:child_process';
import {existsSync, mkdirSync, readFileSync, readdirSync, rmSync, statSync, writeFileSync, createWriteStream} from 'node:fs';
import {createServer} from 'node:net';
import {createHash} from 'node:crypto';
import {homedir} from 'node:os';
import {join, resolve} from 'node:path';
import {entries} from './qa-manifest.mjs';

const root = resolve(import.meta.dirname, '../..');
const outRoot = resolve(process.env.STUDIO_QA_OUT || join(root, 'target/studio-qa'));
const args = process.argv.slice(2);
const flags = new Set(args.filter(a => a.startsWith('--')));
const names = args.filter(a => !a.startsWith('--'));

// Browser scripts that must have an entry. Helpers imported by other scripts
// and node:test files are listed in the manifest with status 'helper'.
function browserScripts() {
  const list = dir => existsSync(join(root, dir))
    ? readdirSync(join(root, dir)).map(f => `${dir}/${f}`) : [];
  return [...list('dev/studio').filter(f => f.endsWith('.mjs') && !/qa-(runner|manifest)\.mjs$/.test(f)),
          ...list('test/studio').filter(f => f.endsWith('.cjs'))];
}

function check() {
  const problems = [];
  const seen = new Map();
  for (const e of entries) {
    if (seen.has(e.name)) problems.push(`duplicate entry name ${e.name}`);
    seen.set(e.name, e);
    if (!['nightly', 'manual', 'helper'].includes(e.status)) problems.push(`${e.name}: unknown status ${e.status}`);
    if (e.status === 'manual' && !e.reason) problems.push(`${e.name}: manual entries need a reason`);
    for (const s of [e.script, ...(e.covers || [])].filter(Boolean)) {
      if (!existsSync(join(root, s))) problems.push(`${e.name}: missing ${s}`);
    }
    if (e.status === 'nightly' && !e.driver && !e.host) problems.push(`${e.name}: nightly entries need a driver or host`);
  }
  const covered = new Set(entries.flatMap(e => [e.script, ...(e.covers || [])]).filter(Boolean));
  for (const s of browserScripts()) if (!covered.has(s)) problems.push(`${s} has no entry in dev/studio/qa-manifest.mjs`);
  return problems;
}

function freePort() {
  return new Promise((ok, fail) => {
    const server = createServer();
    server.once('error', fail);
    server.listen(0, '127.0.0.1', () => { const {port} = server.address(); server.close(() => ok(port)); });
  });
}

// One `lein classpath` per profile set and Afterglow root, cached against the
// files that decide it (project.clj resolves Afterglow via build_manifest.clj).
function classpath(profiles) {
  const afterglow = process.env.AFTERGLOW_ROOT ||
    [join(root, 'checkouts/afterglow'), join(root, '../afterglow')].find(d => existsSync(join(d, 'project.clj'))) || 'none';
  const tag = createHash('sha1').update(resolve(afterglow)).digest('hex').slice(0, 8);
  const key = (profiles.length ? profiles.join('+') : 'default') + '-' + tag;
  const file = join(outRoot, `classpath-${key}.txt`);
  const inputs = [join(root, 'project.clj'), join(root, 'dev/tolglow/build_manifest.clj'), join(afterglow, 'project.clj'),
                  join(homedir(), '.lein/profiles.clj')].filter(existsSync);
  const newest = Math.max(...inputs.map(f => statSync(f).mtimeMs));
  if (existsSync(file) && statSync(file).mtimeMs > newest) return readFileSync(file, 'utf8').trim();
  const lein = profiles.length ? ['with-profile', profiles.map(p => `+${p}`).join(','), 'classpath'] : ['classpath'];
  const cp = execFileSync('lein', lein, {cwd: root, encoding: 'utf8', stdio: ['ignore', 'pipe', 'inherit']})
    .trim().split('\n').at(-1);
  mkdirSync(outRoot, {recursive: true});
  writeFileSync(file, cp);
  return cp;
}

function fill(values, list) {
  return (list || []).map(a => a.replace(/\{(\w+)\}/g, (_, k) => {
    if (!(k in values)) throw new Error(`unknown placeholder {${k}}`);
    return String(values[k]);
  }));
}

function start(command, argv, {log, env, ready}) {
  const child = spawn(command, argv, {cwd: root, env: {...process.env, ...env}, detached: true,
                                      stdio: ['ignore', 'pipe', 'pipe']});
  live.add(child);
  // Ready patterns are matched as output arrives, on either stream.
  child.output = '';
  const watch = chunk => {
    child.output = (child.output + chunk).slice(-4096);
    if (ready && !child.readySeen && ready.test(child.output)) child.readySeen = true;
  };
  child.stdout.on('data', watch);
  child.stderr.on('data', watch);
  child.stdout.pipe(log, {end: false});
  child.stderr.pipe(log, {end: false});
  // 'close' waits for the output streams too, so nothing writes to an ended log.
  child.done = new Promise(ok => child.on('close', (code, signal) => { live.delete(child); ok({code, signal}); }));
  return child;
}

// Kill the whole process group even when its leader has already exited:
// a driver can leave Chromium or node grandchildren behind.
function stop(child) {
  try { process.kill(-child.pid, 'SIGTERM'); } catch { return; }
  setTimeout(() => { try { process.kill(-child.pid, 'SIGKILL'); } catch {} }, 5000).unref();
}

// Children run in their own process groups, so Ctrl-C reaches only the runner.
const live = new Set();
for (const sig of ['SIGINT', 'SIGTERM']) process.on(sig, () => {
  for (const c of live) { try { process.kill(-c.pid, 'SIGKILL'); } catch {} }
  process.exit(130);
});

function java(entry, ns, argv, opts = {}) {
  const cp = classpath(entry.profiles || []);
  return start('java', ['-Djava.awt.headless=true', '-XX:+UseZGC', ...(entry.jvmOpts || []),
                        '-cp', cp, 'clojure.main', '-m', ns, ...argv], opts);
}

// A host is ready when it prints its `ready` pattern, or else when it serves /.
async function waitForHost(origin, host, ms, ready) {
  const deadline = Date.now() + ms;
  while (Date.now() < deadline) {
    if (host.exitCode !== null || host.signalCode !== null)
      throw new Error(`host exited with ${host.exitCode ?? host.signalCode} before it was ready`);
    if (ready) { if (host.readySeen) return; }
    else try { const r = await fetch(origin + '/'); if (r.ok) return; } catch {}
    await new Promise(r => setTimeout(r, 500));
  }
  throw new Error(`host did not serve ${origin} within ${ms / 1000} s`);
}

function withTimeout(promise, ms, what) {
  let timer;
  return Promise.race([promise.finally(() => clearTimeout(timer)),
                       new Promise((_, fail) => { timer = setTimeout(() => fail(new Error(`${what} timed out after ${ms / 1000} s`)), ms); })]);
}

async function run(entry) {
  const out = join(outRoot, entry.name);
  rmSync(out, {recursive: true, force: true});
  mkdirSync(join(out, 'work'), {recursive: true});
  const log = createWriteStream(join(out, 'log.txt'));
  log.on('error', () => {});
  const port = await freePort();
  const values = {port, origin: `http://127.0.0.1:${port}`, out: join(out, 'artifacts'), work: join(out, 'work'), root};
  mkdirSync(values.out, {recursive: true});
  const env = {TOLGLOW_QA_PORT: String(port),
               ...Object.fromEntries(Object.entries(entry.env || {}).map(([k, v]) => [k, fill(values, [v])[0]]))};
  const started = Date.now();
  const children = [];
  try {
    if (entry.driver) {
      // The driver starts its own host, runs its scripts and exits.
      const child = java(entry, entry.driver, fill(values, entry.args), {log, env});
      children.push(child);
      const {code, signal} = await withTimeout(child.done, (entry.timeout || 600) * 1000, 'driver');
      if (code !== 0) throw new Error(`driver exited with ${code ?? signal}`);
    } else {
      const ready = entry.host.ready && new RegExp(entry.host.ready);
      const host = java(entry, entry.host.ns, fill(values, entry.host.args), {log, env, ready});
      children.push(host);
      await waitForHost(values.origin, host, (entry.host.startup || 240) * 1000, entry.host.ready);
      for (const step of entry.steps || [{args: entry.scriptArgs || ['{origin}', '{out}']}]) {
        log.write(`\n--- node ${entry.script} ${fill(values, step.args).join(' ')}\n`);
        const child = start('node', [entry.script, ...fill(values, step.args)], {log, env});
        children.push(child);
        const {code, signal} = await withTimeout(child.done, (entry.timeout || 300) * 1000, 'script');
        if (code !== 0) throw new Error(`script exited with ${code ?? signal}`);
      }
    }
    return {name: entry.name, result: 'pass', seconds: Math.round((Date.now() - started) / 1000)};
  } catch (error) {
    return {name: entry.name, result: 'fail', error: error.message, seconds: Math.round((Date.now() - started) / 1000),
            log: join(out, 'log.txt')};
  } finally {
    // Hosts that poll for a stop file shut down cleanly; the rest are killed.
    writeFileSync(join(values.work, 'stop'), '');
    await new Promise(r => setTimeout(r, children.some(c => c.exitCode === null) ? 1500 : 0));
    children.forEach(stop);
    await Promise.all(children.map(c => withTimeout(c.done, 10000, 'stop').catch(() => {})));
    log.end();
  }
}

if (flags.has('--check')) {
  const problems = check();
  problems.forEach(p => console.error(p));
  console.log(problems.length ? `${problems.length} manifest problem(s)` : `manifest covers ${browserScripts().length} scripts`);
  process.exit(problems.length ? 1 : 0);
}

if (flags.has('--list')) {
  for (const e of entries) console.log(`${e.status.padEnd(8)} ${e.name.padEnd(36)} ${e.reason || ''}`);
  process.exit(0);
}

const problems = check();
if (problems.length) { problems.forEach(p => console.error(p)); process.exit(1); }
const unknown = names.filter(n => !entries.some(e => e.name === n));
if (unknown.length) { console.error(`unknown entries: ${unknown.join(', ')}`); process.exit(1); }
const unrunnable = entries.filter(e => names.includes(e.name) && (e.status === 'manual' || e.status === 'helper'));
if (unrunnable.length) {
  unrunnable.forEach(e => console.error(`${e.name} is ${e.status}: ${e.reason || 'run by another entry'}`));
  process.exit(1);
}
const selected = names.length
  ? entries.filter(e => names.includes(e.name))
  : entries.filter(e => e.status === 'nightly');
if (!existsSync(join(root, 'resources/studio/js/main.js'))) {
  console.warn('warning: no optimized Studio bundle found; run npm run studio:build first');
}

// The scripts read CHROMIUM_PATH; default it to playwright-core's own browser.
if (!process.env.CHROMIUM_PATH) {
  const {chromium} = await import('playwright-core');
  if (existsSync(chromium.executablePath())) process.env.CHROMIUM_PATH = chromium.executablePath();
  else console.warn('warning: set CHROMIUM_PATH; playwright-core has no browser installed');
}

const results = [];
for (const entry of selected) {
  process.stdout.write(`${entry.name} ... `);
  const r = await run(entry);
  results.push(r);
  console.log(r.result === 'pass' ? `pass (${r.seconds} s)` : `FAIL (${r.seconds} s): ${r.error}\n    log: ${r.log}`);
}
mkdirSync(outRoot, {recursive: true});
writeFileSync(join(outRoot, 'report.json'), JSON.stringify({at: new Date().toISOString(), results}, null, 2));
const failed = results.filter(r => r.result !== 'pass');
console.log(`\n${results.length - failed.length}/${results.length} passed. Report: ${join(outRoot, 'report.json')}`);
process.exit(failed.length ? 1 : 0);
