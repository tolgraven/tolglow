// Every Studio watcher at once (npm run studio:dev, bin/studio --dev):
// shadow-cljs watch for the studio and compute-worker builds, which hot
// reload open pages, plus esbuild watches for the Three.js preview and the
// compute dispatcher, which need a page refresh. Ctrl-C stops them all, and
// so does any one of them exiting.
import {spawn} from 'node:child_process';

const watchers = [
  ['preview', 'node', ['js/preview/build.mjs', '--watch']],
  ['compute', 'node', ['js/compute/build.mjs', '--watch']],
  ['cljs', 'npx', ['shadow-cljs', 'watch', 'studio', 'compute-worker']],
];

const children = watchers.map(([name, command, args]) => {
  // Its own process group, so stopping it also stops what it started
  // (npx → shadow-cljs → its JVM).
  const child = spawn(command, args, {stdio: ['ignore', 'pipe', 'pipe'], detached: true});
  for (const stream of [child.stdout, child.stderr]) {
    let rest = '';
    stream.on('data', chunk => {
      const lines = (rest + chunk).split('\n');
      rest = lines.pop();
      for (const line of lines) console.log(`[${name}] ${line}`);
    });
  }
  child.on('exit', code => {
    console.log(`[${name}] exited (${code ?? 'signal'}); stopping the other watchers`);
    stop(code ?? 1);
  });
  return child;
});

let stopping = false;
function stop(code) {
  if (stopping) return;
  stopping = true;
  for (const child of children) {
    try { process.kill(-child.pid, 'SIGTERM'); } catch { /* already gone */ }
  }
  setTimeout(() => process.exit(code), 500);
}

process.on('SIGINT', () => stop(0));
process.on('SIGTERM', () => stop(0));
process.on('SIGHUP', () => stop(0));
