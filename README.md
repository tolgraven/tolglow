# Offline rehearsal worker deadline diagnostic

[Issue #1016](https://github.com/tolgraven/tolglow/issues/1016) tracks a worker timeout on concert take A at logical time 51,000 ms. This package runs the original seeded concert comparison and the independent retarget JFR probe on their pinned sources. It uses in-memory show output and no hardware.

## Run on a Mac

Install a JDK 21, Git 2.38 or newer and Leiningen 2.13.1 or newer. The first run needs access to GitHub and the project's Maven registries. A pre-existing Tolglow or Afterglow checkout is optional. The launcher checks out the required paths in its own temporary directory and resolves the pinned projects' test classpath with `lein classpath`.

Clone this small evidence branch, then run each command from any working directory. On macOS, the JDK selection commands apply when several Java versions are installed. Use Bash with `pipefail` when saving output through `tee` so the shell keeps the probe's failure status.

```bash
git clone --single-branch --branch media/rehearsal-worker-diagnostic-1016 \
  https://github.com/tolgraven/tolglow.git rehearsal-worker-diagnostic
cd rehearsal-worker-diagnostic
export JAVA_HOME="$(/usr/libexec/java_home -v 21)"
export PATH="$JAVA_HOME/bin:$PATH"
set -o pipefail
./run.sh deadline master natural injected 2>&1 | tee deadline-master.log
./run.sh deadline integrated natural injected 2>&1 | tee deadline-integrated.log
./run.sh batch natural natural natural control 2>&1 | tee batch-jfr.log
```

Run the comparison serially when recording performance. The launcher retains the original JVM settings of two active processors, a 1 GiB maximum heap and tier-one compilation. Repeating `natural` makes an intermittent delay easier to observe. For a batch recording you want to inspect with JDK Mission Control, pass a new absolute file path. The default retains only timing and overlap summaries in stdout.

```bash
TOLGLOW_1016_JFR_FILE="$PWD/worker.jfr" ./run.sh batch natural control 2>&1 | tee batch-with-jfr.log
```

## Expected outcomes

| Command mode | Exit success condition |
| --- | --- |
| `deadline … natural` | Seed 670 completes both takes. One test passes all 31 assertions with zero worker faults or report flags. |
| `deadline … injected` | The blocked worker at take A, 51,000 ms hits the original 500 ms deadline. Exactly the existing take-status and report assertions fail. The owner leaves the prior model frame in place, the transport reaches the target tick, the capture repeats the prior DMX hash at that tick, and output resumes on the next tick. |
| `batch natural` | Each requested retarget replay passes all 56 assertions with no worker exception. Slow batches print owner wall and CPU time, per-job queue and running time, and overlapping JFR events. |
| `batch control` | One deliberately blocked job starts and runs into the same 500 ms deadline. The executor emits the exact typed timeout, and the batch appears in the JFR overlap summary. |

Each trial reports `:passed`, `:expected-timeout` or `:unexpected-failure`. An unexpected assertion, timeout or setup failure returns nonzero. The launcher returns 64 on invalid arguments. An unforced timeout is evidence to retain along with the command's nonzero exit status. Thread CPU fields are `nil` if the JVM does not provide them. Linux cgroup totals appear when available. Worker wall time can include scheduler or JVM pauses. JFR overlap windows use the measured monotonic start and end and report the uncertainty of their wall-clock sample. Several JFR events can describe the same pause.

`./validate-cli.sh` checks argument handling and existing-recording protection without resolving project dependencies. The three replay commands above exercise the runner against the actual pinned worker and show owner.

## Exact source and reference evidence

- Concert baseline `046b3e47b697bb54be887858235069206c6fd6c1`.
- Concert integration tree `509fe0322a139a49c24d7454927d1b3d9914277c`, reconstructed with `git merge-tree --write-tree 598206f517216caeeea8c8e5e5ae549afdc6a3a9 1e39c27bd81701742537190b7d6151d838c064f0`. The launcher verifies the result before executing any fixture.
- Retarget JFR source `2b0203237768854fc12a4d12c797fc01e69cefc2`.
- Paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` for all three sources.

`reference/` holds the original shared Linux captures. `validation/` holds the packaged launcher's Linux receipts. The original JFR trace found a 148.71 ms GC pause in a 150.98 ms slow batch. The cause of the original 500 ms miss and the Mac timing remain open. The package pins the historical workload so that ongoing rehearsal changes do not change this comparison.

Optional `TOLGLOW_1016_TOLGLOW_URL` and `TOLGLOW_1016_AFTERGLOW_URL` values point to mirrors with the same pinned commits. The default uses the public repositories. `TMPDIR` selects the scratch location. For a local JFR, use a location outside the temporary source directory.
