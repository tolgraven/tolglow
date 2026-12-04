# Direct track analysis and loop forecasts

Tolglow product head `8d288182c486b139524481079bbbcfc293733f8e`, based on `b043f787972`, ran with CI-pinned Afterglow `dde534b4618eab0747e04ef53177df9b087c9127` on Linux and Java 21.0.13. The source audio is the generated fixture from `tolglow.integrations.track-profile-test` in the same checkout. All show output was preview-only.

## Prepare and reuse a local recording

The normal REPL function, `tolglow.integrations.track-profile/analyze-file`, read 12,004.625 ms of 8 kHz WAV in 736 ms on this run. This measurement excludes JVM startup and fixture generation. `strace` followed one JVM execution, WAV reads and an EDN write. It observed no external player process, audio-device open or audio-server connection. The default 120 BPM grid gave section boundaries at 4 and 8 seconds, each with 0.845 confidence and bass-pattern evidence. The profile recorded three sections in families A, B, A and round-tripped through a 30,105-byte EDN map.

The source WAV was moved away from its original path before a second JVM loaded the EDN. The real Studio WebSocket and `show/timeline` both read the resulting forecast. The synthetic manual position source ran at 1.25×, with its clock 27 seconds ahead of the show clock. Studio shows the sections with eligible confirmed changes. The saved profile also records the opening A.

Two fresh preview shows replayed the same cached profile and emitted the same ordered decisions for section IDs 1 and 2. The decisions chose `:sweep` with seeds `956954577` and `-727981795`, and the matching subscriber launched Ember twice in each show. The manual clock committed the decisions at show beat 8 (4,000 ms) and on the first sampled tick after beat 16 (8,001 ms). The loop cases withdrew the forecast before the next bar and emitted zero patterns and zero launches. The full WebSocket view equalled the REPL projection on all four runs. See `replay-receipt.edn`.

## Known playback boundaries

The regression failed twice on `b043f787972`. A cut inside the current section left its span unshortened. A cut on the next section's first sample left that section visible. The fix passes both cases, the unbounded case and a half-speed position test.

Chromium 156.0.8078.79 used the previously built optimized Studio assets from `6c49aeb47c4e3903d09fdb797319ff9078263277`. The Timeline component, model, shared Timeline sources and style match the product head. The served `js/main.js` hash was `55dcf6d7acdc0a5807d49b892455dd46c7e5f6184834226bd36c825f6ebdcc0d`. The live backend was the product head above. The browser had zero page errors. With no reported boundary it displayed B and the following A. A cut at 7,500 recording ms shortened B and removed A. A cut at exactly 8,000 recording ms kept B through the endpoint and omitted A. The matching waveform and section ended on show beats 8.5 and 9.3 respectively. A loop withdrew both forecasts. See `browser.json` for the DOM checks and `browser-host.log` for the matching REPL geometry.

[Full forecast, then the reported cut](timeline-loop-comparison.png)

The fixture covers a known local file and controlled trusted observations. Automatic library lookup, Studio file selection, persisted app-managed caching, variable-tempo recording grids, authorized mixed music, automatic recognition, measured DJ clock latency and physical outputs are additional acceptance cases.

## Reproduce the JVM checks

Run from the Tolglow checkout with the paired Afterglow source tree available and the Leiningen dependencies installed. Set `receipt` to the directory with `probe.clj`.

```bash
export AFTERGLOW_ROOT=/path/to/afterglow
receipt=/path/to/receipts
qa_dir=$(mktemp -d)
qa_classpath=$(lein -o classpath)
strace -f -qq -e trace=execve,execveat,openat,connect -o "$qa_dir/syscalls.log" \
  java -Djava.awt.headless=true -cp "$PWD/test:$qa_classpath" clojure.main \
  "$receipt/probe.clj" scan "$qa_dir/operator.wav" "$qa_dir/profile.edn"
mv "$qa_dir/operator.wav" "$qa_dir/fixture.saved.wav"
java -Djava.awt.headless=true -cp "$PWD/test:$qa_classpath" clojure.main \
  "$receipt/probe.clj" replay "$qa_dir/operator.wav" "$qa_dir/profile.edn"
lein -o test tolglow.timeline-test tolglow.integrations.track-profile-test \
  tolglow.integrations.reference-position-test tolglow.integrations.section-patterns-test \
  tolglow.event-subscribers-test tolglow.studio.section-reference-host-test
```
