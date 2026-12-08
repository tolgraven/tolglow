import {build, context} from 'esbuild';
import {writeFile} from 'node:fs/promises';

// `--watch` rebuilds on every save (bin/studio --dev); a page refresh loads it.
const watch = process.argv.includes('--watch');
const options = {entryPoints: {'airplay': 'js/preview/airplay.js', 'preview': 'js/preview/index.js', 'preview-worker': 'js/preview/worker.js'}, bundle: true, format: 'esm', platform: 'browser',
  target: ['es2022'], outdir: 'resources/studio', sourcemap: false, minify: true,
  legalComments: 'eof', logLevel: 'info', write: false};

// Three's multiline GLSL chunks contain mixed indentation/trailing whitespace.
// Normalizing physical source lines preserves shader tokens and legal notices;
// escaped whitespace inside ordinary JS strings is untouched.
async function emit(result) {
  for (const file of result.outputFiles) {
    await writeFile(file.path, file.text.replace(/[\t ]+$/gm, '').replace(/^ +(?=\t)/gm, ''));
  }
}

if (watch) {
  const ctx = await context({...options, plugins: [{name: 'normalized-write', setup(builder) {
    builder.onEnd(result => (result.errors.length ? undefined : emit(result)));
  }}]});
  await ctx.watch();
} else {
  await emit(await build(options));
}
