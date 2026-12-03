# Grid launch target-picker allocation replay

These Linux OpenJDK 21 receipts qualify the target-picker update for Tolglow #918. The source change is `0883a341fec58ebf7be029ae5cd19b07d33832b0` on `codex/grid-picker-usage-918`. [Measured result](https://github.com/tolgraven/tolglow/issues/918#issuecomment-7368607809)

- `prepared.edn.log` and `master.edn.log` contain the full raw samples and ordered frame digests. The prepared receipt also includes all 120 paired admission replays.
- `final-pins.txt` identifies the recorded source and companion trees. `candidate-pins.txt` identifies the standalone patch. `SHA256SUMS` checks the receipt and harness bytes.
- `maven-classpath.txt` lists the 156 JVM library jars in recorded classpath order, relative to a Maven cache. The captured run used an offline dependency cache. `replay.sh` accepts a populated cache at `PICKER_MAVEN_CACHE`.

## Replay on Linux

Use Git with `merge-tree --write-tree`, Bash, Python 3, OpenJDK 21, the Tolglow and Afterglow repositories, and a populated Maven cache. Fetch the exact source objects before replay. The named source branches make the Tolglow pins available.

```bash
git -C /path/to/tolglow fetch origin master refs/pull/938/head codex/grid-picker-usage-918
git -C /path/to/afterglow fetch origin 8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
./replay.sh /path/to/tolglow /path/to/afterglow --verify
PICKER_MAVEN_CACHE=/path/to/maven-cache ./replay.sh /path/to/tolglow /path/to/afterglow > replay.edn.log
```

The wrapper reconstructs the prepared tree and checks its SHA, the source variant and raw receipt checksums. It retains master's test namespace registrations and adds the launch-preparation namespace from #938. `--verify` stops after these checks. Full replay drives the actual warmed 2,112-fixture owner in baseline / candidate / candidate / baseline order, with four measured bursts per arm. Every lighting packet goes to memory. Checks cover due-frame launch, admitted models, ordered receipts and the complete ordered ArtDMX digest sequence. The expected aggregate is `8bb30ba2bc66fe7ca5cc0dd8160df62473281202e2214d20b5fac46edb96ebd1`.

The whole-frame measurements used shared Linux hosts with uneven frame compiles. The paired admission allocation result is reproducible with the recorded workload. Quiet-Mac owner wall time remains a separate acceptance check on #918.
