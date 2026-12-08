// thi.ng.typedarrays checks constructors on self during module initialization.
globalThis.self ??= globalThis;

// A green Studio test run has no unexplained console warnings or errors. A test
// that provokes one on purpose records it with
// tolglow.studio.test-console/capturing; anything else fails the run after
// printing as usual.
const unexpected = [];
for (const level of ['warn', 'error']) {
  const print = console[level].bind(console);
  console[level] = (...args) => {
    unexpected.push(`${level}: ${String(args[0]).split('\n')[0]}`);
    print(...args);
  };
}

process.on('exit', () => {
  if (!unexpected.length) return;
  process.stderr.write(`\n${unexpected.length} unexpected console warning(s) or error(s) during the Studio tests:\n`);
  for (const line of unexpected) process.stderr.write(`  ${line}\n`);
  process.exitCode = 1;
});
