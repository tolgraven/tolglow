# Spatial sampling capture for Tolglow #822

The issue tracks the gate and packet comparison. [GitHub results](https://github.com/tolgraven/tolglow/issues/822#issuecomment-7401074270)

The baseline uses Tolglow `904c9649d69272580980c4460f2afe5b583e7a5d` and its CI-pinned Afterglow `3895916f043771ccb8765b3af5167b30acf510ee` on Temurin 25.0.2+10 and Leiningen 2.13.1. `showcase-stages.edn` is the repository's stage split of the 129-fixture Showcase. It warms for 200 ticks and measures the following 400 at a 25 ms logical interval, using one effect worker and an in-memory ArtDMX sink.

Showcase tick p50 was 5.063 ms, p95 was 10.313 ms, p99 was 40.007 ms, and the mean was 6.203 ms. Spatial batch evaluation averaged 0.587 ms per tick (9.46%). All batch evaluation averaged 0.615 ms (9.92%). The largest evaluated batch had 112 targets. The #876 start condition requires spatial evaluation above 25% and p95 above 12.5 ms. Showcase fell below both thresholds in this run.

## Replay

Run from this evidence checkout with Bash, Git, JDK 25 and Leiningen 2.13.1 or later on `PATH`. On macOS with multiple JDKs, `export JAVA_HOME=$(/usr/libexec/java_home -v 25)` and `export PATH="$JAVA_HOME/bin:$PATH"` select JDK 25. On Linux, point `JAVA_HOME` at your JDK 25 installation and prepend its `bin` directory to `PATH`.

Use ordinary checkouts of `tolgraven/tolglow` and `tolgraven/afterglow`. Fetch the repositories if the exact commits are missing, then create detached worktrees from your existing clones.

```sh
git -C path/to/tolglow worktree add --detach "$PWD/tolglow-replay" 904c9649d69272580980c4460f2afe5b583e7a5d
git -C path/to/afterglow worktree add --detach "$PWD/afterglow-replay" 3895916f043771ccb8765b3af5167b30acf510ee
shasum -a 256 -c SHA256SUMS
./replay.sh --check ./tolglow-replay ./afterglow-replay ./replay-output
./replay.sh ./tolglow-replay ./afterglow-replay ./replay-output
```

`--check` verifies the source revisions and reports the Java and Leiningen versions without running the benchmarks. The replay writes both EDN reports to the requested output directory. Compare the packet digests and optical results to `mixed-capture.edn`. Wall time, CPU time and allocation measurements describe the measured host and run.

The published Showcase report omits six machine-local JVM arguments for compile paths and proxy configuration. Its measurements and source metadata are preserved. The mixed capture report and `capture.clj` are byte-for-byte copies of the verified run's files.

## Mixed-rig capture

`capture.clj` runs a controlled variant of the repository's mixed-rig workload through `show/tick!`. It adds one Z-phase term to the lowest-priority sine wash so that all 100 × 100 matrix pixels have distinct coordinate tuples. It adds a half-beat gate to the 16 moving heads' profiled strobe channels. The hard sawtooth overlay still replaces color on every other pixel. The CPU benchmark uses a manual physical clock and an in-memory ArtDMX sink.

The intervention recognizes only the prepared IR for that single wash, validates the matrix geometry, and samples real pixels every four positions plus the end of every row. The X slope of the sine's argument is 0.05 radians per pixel. The maximum second derivative is `0.5 × 0.05²`, so interpolation over four positions has a maximum unquantized red error of `0.5 × 0.05² × 4² ÷ 8 = 0.0025`. The other components are uniform across the matrix and retain their original values. The default production compiler still runs every other field, with its exact coordinate reuse when applicable. Both variants keep the full target set and normal layer, validation, packing, and ArtDMX paths.

The comparison includes every captured packet byte. It requires exact bytes for the later hard edge on covered pixels and for every channel other than the lower wash's red. The two candidate renders use one and two effect workers. The pixel red drive is the 8-bit value divided by 255 because this fixture has no separate dimmer. The OKLab comparison uses the captured RGBW channels, adding white equally to the linear RGB primaries as in Afterglow's preview model.

The packet comparison evaluated 10,000 → 2,600 wash samples per frame and checked 8,374,000 bytes per worker count over 200 frames. The largest red error was one code out of 255 and maximum OKLab ΔE was 0.00558. The packed red output changed on 193,736 of 2,000,000 pixel-frames. Every red code on the opaque foreground and every other byte matched, including 3,200 profiled strobe codes and 6,400 pan/tilt words. The one-worker and two-worker candidate packet digests matched.

The clean rerun used primitive arrays with interpolation coefficients calculated during plan setup. It reproduced every optical measurement and packet digest from the first capture. The first capture's reflection-heavy reconstruction timings were discarded.

| Mixed rig on one worker | Full resolution | Interpolated wash |
| --- | ---: | ---: |
| Wash evaluation and reconstruction, mean ms | 1.045 | 0.496 |
| Tick p50, ms | 13.112 | 10.466 |
| Tick p95, ms | 28.865 | 22.840 |
| Owner and worker CPU p50, ms | 12.593 | 9.856 |
| Allocated bytes per frame, p50 | 5,145,424 | 5,215,752 |

The timing is one sequential comparison on a shared host. The capture compared the two-worker candidate for packet determinism. `mixed-capture.edn` retains both worker counts and the full timing distributions.

The capture timestamps measure one owner tick. CPU and allocation counters include the owner and warmed effect workers, plus the small preview projection done by the host benchmark driver. Verification of the recorded bytes runs outside the measured interval. The wash timer includes coarse evaluation and expansion. The measured runs exclude publisher scheduling jitter, network and fixture delivery, GPU execution, Studio/browser work, and physical light measurements. Only the capture process installs the experimental evaluator.
