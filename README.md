# Showcase slow-frame capture for Tolglow #387

This capture replays logical seconds 5–15 of the 129-fixture Showcase using the production `show/tick!` and `showcase/play!` entry points. Each fresh JVM runs 200 warm-up ticks and 400 measured ticks, with a logical interval of 25 ms, one effect worker and an in-memory ArtDMX encoder. The source revisions match [the earlier Showcase stage report](https://github.com/tolgraven/tolglow/tree/78be19bae6df801fac1bdd49cf7a3a503143f63f), which used the same excerpt and reported tick p50 / p95 / p99 of 5.063 / 10.313 / 40.007 ms. That report contains aggregate stage timings.

The host was shared Linux x86-64 on an Intel Xeon Platinum 8573C, with a four-CPU cgroup quota, CPU set 0–4, and two processors visible to Temurin 25.0.2+10. The capture used Leiningen 2.13.1 to resolve the classpath and a fixed 768 MiB JVM heap. Each control records tick wall time, owner and worker CPU, and Linux scheduler counters. Each staged run adds nested stage spans. The pinned recorder declined JFR coverage on both staged JVMs because their fast timestamp option could not certify a shared monotonic clock. The JVM collector counters cover the full measured window. The order was control, staged, staged, control.

CPU includes the owner and effect worker where indicated. Owner runqueue delay comes from Linux `schedstat` sampled around each tick. The cgroup throttle counter describes the shared cgroup. Its delta identifies the sample window in which throttling occurred. The counters, receipt bookkeeping and SHA-256 checks are outside the tick wall interval. The stage control compares the combined cost of the staged probes and JFR against lightweight counters. OS scheduling, JIT and GC can vary from run to run.

The publication scope is synchronous packet encoding in process. Logical progress comes from the fixed clock. Deadline counts refer to the duration of those ticks and exclude scheduled wakes, independent output, networks, physical fixtures, GPU, and Studio/browser rendering.

## Results

| Run | Tick p50 | Tick p95 | Tick p99 | Tick max | Ticks over 25 ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| Control A | 7.453 ms | 28.436 ms | 36.446 ms | 187.433 ms | 27 |
| Stages B | 13.727 ms | 49.799 ms | 127.252 ms | 238.473 ms | 79 |
| Stages C | 16.979 ms | 50.575 ms | 110.785 ms | 220.008 ms | 126 |
| Control D | 12.498 ms | 48.103 ms | 145.286 ms | 258.725 ms | 97 |

The controls themselves varied materially. Linux recorded cgroup throttling in 52/52, 84/89, 106/106 and 101/101 of the cgroup periods intersecting the four sample windows. Raw wall differences between modes combine instrumentation and host variation.

Two cue boundaries drove a recurring increase in owner CPU. At 5.650 logical seconds, **Tube sparkle** entered and the engine used 39.73 and 58.92 ms of exclusive owner CPU in the staged runs. At 9.375 seconds, **Beam shafts**, **Aim LFO** and **Bloom halo** entered together and that engine CPU was 34.61 and 37.86 ms. Spatial advance used 0.11–0.16 ms of owner CPU at those boundaries. Both boundaries were also the two longest ticks in both lightweight controls. The increase in total time also includes time waiting for CPU. At 5.650 seconds, the two controls used 50.81 and 57.51 ms of owner CPU and recorded 90.89 and 183.56 ms of owner runqueue delay in the wider counter windows.

Other stalls moved around. At 5.200 seconds, stage run B took 238.47 ms while control A took 7.72 ms and stage run C took 19.43 ms. Run B spent 131.03 ms inside effect worker submission and collection with 0.51 ms of owner CPU in that span. Across the tick the worker consumed 56.21 ms of CPU and its runqueue counter advanced 74.36 ms. At 13.125 seconds of run C, synchronous output occupied 31.97 ms of wall time outside packet encoding and used 0.21 ms of CPU in that span. The sink was in memory. These measurements locate work and waiting in the tick. Exact pause overlap remains unknown for this four-run series.

All four runs produced the same model projection and ordered ArtDMX digest. Each contains 400 frame receipts, 1,200 encoded packets and 636,000 encoded bytes. The detailed records are compressed under `frames/`. `summary.edn` lists the measured stage distributions, changed frames and eight slowest frames per run.

## Program cache and JVM pauses

A second capture compared the existing inline compiler with the production warm-cache path. It injected the supported `:background-compile` task submitter and drained its queue between logical ticks. The first pair ran inline then prewarmed in one JVM. A fresh JVM ran the reverse order. This keeps the same inputs while testing whether moving compiler work ahead of a launch removes that launch's measured CPU. The initial prewarm processed 25 tasks after tick 0, using 237 and 463 ms of CPU before the measured window. The scheduled `show/start!` entry point already enables a background compile worker. [Manual and scheduled runtime options](https://github.com/tolgraven/tolglow/blob/904c9649d69272580980c4460f2afe5b583e7a5d/src/tolglow/show.clj#L977-L998) · [Scheduled defaults](https://github.com/tolgraven/tolglow/blob/904c9649d69272580980c4460f2afe5b583e7a5d/src/tolglow/show.clj#L7320-L7342)

| Launch time | Program lookup and any inline compilation, forward pair | Program lookup and any inline compilation, reverse pair |
| --- | ---: | ---: |
| 5.650 s, Tube sparkle | 32.422 → 0.027 ms CPU | 19.961 → 0.054 ms CPU |
| 9.375 s, Beam shafts, Aim LFO, Bloom halo | 18.938 → 0.060 ms CPU | 11.735 → 0.467 ms CPU |

Both comparisons preserve the full captured model projection and every ordered ArtDMX byte. All eight trials have the same two SHA-256 digests. At 9.375 seconds in the reverse pair, total owner CPU rose from 18.95 to 26.97 ms despite the cache improvement. Output resolution there used 16.71 ms of owner CPU with prewarm and 2.46 ms inline. Whole-window p99 rose from 74.03 to 100.04 ms in the forward pair and from 44.72 to 49.91 ms in the reverse pair. The repeated reduction applies to the measured program stage. The captures establish no whole-window tail improvement.

The compiler comparison disabled the JVM's fast timestamp option and aligned JFR to the tick clock in all four trials. Two of the 1,600 measured ticks overlapped a GC pause. In the prewarmed-first trial the 172.38 ms tick at 10.100 seconds had 149.34–149.36 ms of GC overlap. In the inline-second trial the 121.07 ms tick at 14.200 seconds had 101.78–101.79 ms of GC overlap. The launch spikes had none.

The inline-first trial had a 162.54 ms tick at 10.400 seconds, with 4.28 ms owner CPU and 4.06 ms worker CPU. JFR shows 154.21 ms parked in the effect worker's completion queue and zero GC overlap. The inline-second trial recorded another 142.13 ms park inside its 147.59 ms tick at 12.275 seconds. Those intervals measure waiting observed at the queue. They can include delayed rescheduling after the worker or owner became runnable.

## Replay

Run from this evidence checkout with Bash, Git, Temurin 25, and Leiningen 2.13.1 or later on `PATH`. Set `JAVA_HOME` to the JDK and prepend its `bin` directory to `PATH`. Use existing clones of both repositories to create clean detached worktrees pinned to the captured sources.

```sh
git -C path/to/tolglow worktree add --detach "$PWD/tolglow-replay" 904c9649d69272580980c4460f2afe5b583e7a5d
git -C path/to/afterglow worktree add --detach "$PWD/afterglow-replay" 3895916f043771ccb8765b3af5167b30acf510ee
sha256sum -c SHA256SUMS
./replay.sh --check ./tolglow-replay ./afterglow-replay ./replay-output
./replay.sh ./tolglow-replay ./afterglow-replay ./replay-output
```

The runner writes one EDN per trial and checks the digests of the model projection and ordered ArtDMX across all eight. The projected model includes frame/revision/time, transport, master, ordered active effects with parameters and state, and scheduler outcome status. The digests omit generated runtime identities. Packet order includes the frame order and the encoder's sorted universe order. The summary uses nearest-rank percentiles in microseconds and subtracts directly nested owner spans for the exclusive breakdown. Root stage time includes owner-shell work outside the named child stages.
