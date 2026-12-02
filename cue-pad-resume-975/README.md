# Cue pad rendering after transport resume

The capture drives the production show runtime and cue pad sampler without a device. A 2-second rising saw runs at 120 BPM on a single red fixture. The transport stops at 1,000 ms and plays at 2,000 ms. The harness feeds synthetic costs to the real governor to hold level 4 through resume and records the committed fixture output and pad preview every 25 ms.

[`baseline.json`](baseline.json) contains 163 samples from Tolglow `dca3df24558867b5a1ac9644d0cb272db29fc6d1`. The baseline resume window is 2,000–4,000 ms. Both of its predictions are 0.5 red. At 2,475 ms the preview is still 0.5 and emitted red is 0.7375. At 3,000 ms the output wraps to 0 while the preview stays at 0.5. Maximum post-resume red error is 0.5.

[`candidate.json`](candidate.json) records the result for `e886fa92c4fee09b523c22a5f98c0bc5b987cf86`. Emitted RGB values matched on all 163 frames. The pad matches the ramp and wrap, with a maximum post-resume red error of `3.33e-16`. The resumed sequence makes two predictions at play, two at the wrap, and zero on the remaining captured frames.

The separate 1-second harmonic control at phase .25 shows that a 1,000 ms saw can still alias against a 2,000 ms lookahead. The measured red was 0.25 on the pad and 0.725 at the fixture at 2,475 ms. This case is tracked in [#977](https://github.com/tolgraven/tolglow/issues/977).

[`independent-probe.txt`](independent-probe.txt) records paired scalar-oracle and shared-budget checks. With six predictions per frame and 21 synchronized previews, the governor settles at level 1 after frame 16 with zero steady deferrals. Narrowing the view to 12 at frame 100 restores level 0 at frame 101. Synchronized bursts still defer some previews at level 0. Studio and Push agree on every sampled frame, the second reader does no extra work, and peak spend is six across the probe.

[`cue-pad-resume.png`](cue-pad-resume.png) and [`cue-pad-resume.gif`](cue-pad-resume.gif) are rendered from the two JSON captures. The GIF uses the exact captured RGB values at each shown sample, with longer display times at selected events. Frame cost values are synthetic. These captures exercise neither a physical fixture nor a browser or hardware controller.

## Reproduce

The captures ran on OpenJDK 21.0.13 with paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Point `AFTERGLOW_ROOT` at that pair and set `bundle` to the absolute path of this directory. The repository's Leiningen classpath or an equivalent cached project classpath can launch the scripts from each Tolglow checkout.

```bash
revision=$(git rev-parse HEAD)
paired=$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)

# Baseline checkout
CUE_PAD_CAPTURE_FILE="$bundle/baseline.json" lein trampoline run -m clojure.main "$bundle/capture.clj" baseline "$revision" "$paired"

# Candidate checkout
CUE_PAD_CAPTURE_FILE="$bundle/candidate.json" lein trampoline run -m clojure.main "$bundle/verify.clj" "$bundle/capture.clj" candidate "$revision" "$paired" > focused.log 2>&1
```

Set `CUE_PAD_RUN_PURE=1` on the candidate command to run the project’s pure suite after the focused tests. To rebuild the graphics, place both JSON files beside `render.py` and run `python render.py` with Pillow and DejaVu Sans available.

Run `lein trampoline run -m clojure.main "$bundle/probe.clj"` to reproduce the independent scalar and budget checks on the candidate. The `baseline-pressure.txt` and `initial-pressure.txt` files retain the pressure comparison against master and the first candidate.
