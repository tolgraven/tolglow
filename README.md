# Tolglow #1189 frozen envelope profiling

The runner stages `9bbd80749bde3b0dec2f04cbfd94f1df380ecbc3` and `b630fe20995fcadb8fa49918cb48244c566def28` against Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. It checks that the exact revision diff has three source paths and overlays those three baseline files on the shared source. [Draft and source context](https://github.com/tolgraven/tolglow/pull/1189)

Both revisions use the existing in-memory owner fixture to launch two real `:wash` instances and start the same one-beat envelope through either the agent knob tool or the normal performer REPL command. The finished seed model is used offline. The extra instances are copies of a real running record with unique IDs and orders plus a distinct registered `:background` cue. They stay at level 0.237. Agent and performer cases have 0, 256, or 4,096 unrelated instances. Two separate static controls exercise an idle link to the running cue and an inactive link to a cue with no launched instances at 0 and 4,096 unrelated instances. The timings take place after admission and fixture creation.

Before comparing times, the launcher requires matching receipts for all 70 logical frames across the 10 scenario/population cells. Each receipt contains the complete instance-parameter map hash and the real knob projection with the candidate-only `:moving :targets` field accounted for separately. The script verifies the original target values through settlement, the unchanged unrelated parameters, the projected statuses, and equality of the returned model for both no-motion controls. The separate untimed case inserts a same-cue running instance after the initial turn. Baseline agent and both performer paths address it, while the candidate agent keeps its original admission roster. [Baseline frame receipt](baseline-frames.edn) · [Candidate frame receipt](candidate-frames.edn) · [Later instance, baseline](baseline-related.edn) · [Later instance, candidate](candidate-related.edn)

The diagnostic times production `knobs/advance-envelopes` with the same budget-aware owner reducer the show tick uses, and production `knobs/projection` on the corresponding post-advance model. Both operations replay immutable, prepared inputs covering the six mid-motion samples. The full projection keeps the new moving roster in the timed path. Each independent JVM uses eight warmup blocks and 16 measured blocks of 60 operations per cell. The launcher runs baseline, candidate, candidate, baseline in that order under the shared test lock. Each block measures current-thread CPU. Java 21 uses two visible processors, SerialGC and a 768 MiB heap. The receipts describe Linux CPU for these two isolated operations. Playback, admission, full show rendering, and display transfer timings are separate.

## Results

| Operation | Unrelated instances | Baseline CPU | Candidate CPU |
| --- | ---: | ---: | ---: |
| Agent envelope advancement | 0 | 42.4–55.3 µs | 49.2–49.5 µs |
| Agent envelope advancement | 256 | 74.2–89.4 µs | 49.2–49.8 µs |
| Agent envelope advancement | 4,096 | 598.3–633.8 µs | 49.6–54.5 µs |
| Agent knob projection | 4,096 | 501.5–533.7 µs | 477.6–502.0 µs |
| Performer envelope advancement | 4,096 | 629.1–670.8 µs | 585.6–612.7 µs |
| Idle link advancement | 4,096 | 0.34–0.36 µs | 0.33 µs |
| Inactive link advancement | 4,096 | 0.36–0.37 µs | 0.34–0.35 µs |

Each range spans that arm's two JVM medians per logical frame. The candidate's admitted agent advancement has bounded destination work for this two-target fixture. Projection still resolves the cue-wide list of future destinations. The performer path still searches all running instances of the cue. Idle and inactive controls have no moving envelope to advance, while their projections retain their own status and cue checks. [Full median table](summary.md)

The 70 normalized frame receipts are byte-identical. In the separate later-instance check, the baseline agent moved the new launch to level 0.44 and the candidate agent left it at 0.0. Both performer arms moved the later launch to 0.44 and kept it in the eligible target list.

## Reproduce

Set `TOLGLOW_REPO`, `AFTERGLOW_REPO`, and `JAR_CLASSPATH` to the paired dependency JARs, for example from the pinned Leiningen classpath. Set `TMPDIR` to RAM-backed scratch and `REPLAY_LOCK` to a shared `flock` path on a shared host. Copy the runner and its two Clojure files to a fresh directory before collecting another set of receipts there.

```sh
bash run.sh measure > run.stdout 2> run.log
java -cp "$JAR_CLASSPATH" clojure.main summarize.clj . > summary.md
```
