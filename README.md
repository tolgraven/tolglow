# Grid launch instance construction replay

The 64-launch capture-only fixture has 2,112 fixtures and 100 standing instances. These Linux OpenJDK 21 runs compared the Tolglow `437b190d` merge base plus preparation draft #938 at `4416ca00`, with Afterglow `8c4cb064`. The combined Tolglow tree is `81bf8ff5e1848ea22ebaaca98434c5dda24e0725`. The local merge resolved the test namespace registration conflict. [Issue #918](https://github.com/tolgraven/tolglow/issues/918)

The profile used three fully prepared bursts and 30 measured replays. Afterglow's `launch-instance` took 3.163 ms inclusive and 2.074 ms exclusive CPU at the respective medians, with 845.8 KiB exclusive allocation. This was the largest exclusive phase attributed by the instrumented Linux replay. The wrappers affect timing, and these times do not represent Naut.

The scratch change builds the instance and control map entries in one model update. The 90 alternating pairs each admitted all 64 prepared launches with the same model and ordered receipts. All pairs allocated less, by a median 22.0 KiB and at least 18.0 KiB. Paired CPU changed by +0.012 ms at p50 and +4.532 ms at p95. The test did not establish a timing gain.

All 12 output comparisons matched the same 100 ordered ArtDMX frame digests across inline, prepared-ahead and threaded operation, using explicit targets and fixture-ID selectors. The eight prepared cells each installed 128 launches. Aggregate digest `8bb30ba2bc66fe7ca5cc0dd8160df62473281202e2214d20b5fac46edb96ebd1`. Every lighting packet went to memory.

## Reproduce

Use Git with `merge-tree --write-tree`, Bash, Python 3, OpenJDK 21 and a Maven cache containing the jars listed in `maven-classpath.txt`.

```bash
git -C /path/to/tolglow fetch origin master refs/pull/938/head
git -C /path/to/afterglow fetch origin 8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
./replay.sh /path/to/tolglow /path/to/afterglow --verify
TOLGLOW_918_MAVEN_CACHE=/path/to/maven-cache ./replay.sh /path/to/tolglow /path/to/afterglow > replay.edn.log
```

The wrapper validates the source tree, scratch delta and original receipt checksums. It builds the scratch function in a temporary directory, then runs the profile and paired capture scripts. `stages.edn.log` and `paired.edn.log` contain the original raw samples and digests. Wall and CPU measurements will vary on other hosts. The 8 ms quiet-Mac target remains open.

See [instance reuse controls](reuse/README.md) for the separate prototype that reuses common state within one due batch.
