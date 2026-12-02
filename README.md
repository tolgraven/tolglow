# Desktop Timeline QA readback

This instrumented Chromium replay used QA source `f495ac1fe5208384066f482950a5592e08eed2c8` on the archived #817 fixture. The published QA branch merges the same diagnostics onto master after #988 at `1fceaf5a77ecf816d585dc920996cb46dfccee48`. The stock desktop assertions and #988 waveform modes keep their existing behavior.

Two stable probes placed the owner-confirmed beat 16 on the phrase line with 0 px error. Six probes lacked a stable source bracket. Forty-six of 49 display intervals moved (0.9388), including 19 between commits. Two intervals held at the latest committed beat. The trace contains 27 fresh acknowledged query samples, zero stale samples, a 190.34 ms maximum fresh arrival gap, and zero extrapolation, backtracking, or observer faults. Both original scalar gates passed during this sample. [Report](report.json) · [Raw rAF and acknowledged samples](desktop-diagnostics-trace.json) · [Product and host hashes](exact-build-and-host.txt)

The older integrated run remains red at 118.875 px. At 951 px across 64 beats, that equals eight beats. The stock check requires confirmed sections to land on 16-beat phrases, while the analyzer can confirm on its two-beat grid. The original failing report retained the viewport and scalar error, so it cannot locate the mismatch in analysis or drawing. A separate run with pre-header Timeline assets reached the motion check at 0.328 and retained only that fraction. Its host cadence and stale sample intervals are unknown. The green replay covers its own phase and timings. Full Room-open frame-budget measurements and real iPad Safari qualification remain open.

## Reproduction

In a Tolglow checkout with the published diagnostics and current optimized Studio build, use the stock synthetic loopback fixture and select the separate mode. The fixture generates audio and uses no physical outputs or devices.

```sh
npm ci
npm run studio:build
lein run -m tolglow.qa.timeline 4191 target/timeline-qa/control
```

In a separate shell, with `CHROMIUM_PATH` pointing to the Chromium executable, use:

```sh
TIMELINE_QA_ONLY=desktop-diagnostics \
  node dev/studio/timeline-browser-qa.mjs http://127.0.0.1:4191 \
  target/timeline-qa/out target/timeline-qa/control
```

The exact historical content tree was `c4ffd26811f896b999e145e0e8bbd41976a204d7`. It comes from starting at `9db9b5b7ca54f7a13bcb0ca2a2464f9b4cae56d9` and merging, in order, `d8aa5438911311a0597ebb59ca0aec5cc8bad922`, `f25771870d1f7b15a4ad1bef4349611427140e2f`, and `e6a8390be38571fa6dca8df76cea5748f8e3fa3b`. Use paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. For the historical replay, run the diagnostic CLI from the diagnostics checkout against that fixture's URL and control directory while the fixture serves the historical product. The recorded JavaScript and stylesheet hashes identify the served assets. [Asset hashes](served-sha256.txt) · [Chromium](chromium.txt) · [Java](java.txt)

The observer unit suite runs with `node --test dev/studio/timeline-desktop-diagnostics.test.mjs`. It covers typed full/patch ACKs, large-map update correctness, the phase-oracle counterexample, and held versus interpolated motion. All five tests passed. The large-map control failed on the preceding mutable observer.
