# Audio LFO paced-input replay for #878

Tolglow master `dcd27378df19bedcf9b5749715a5fcaad6ef122d` with its paired Afterglow revision `0258712873bd04bc8aeced2a44b0ad29095fee27`. OpenJDK 21.0.13, Leiningen 2.13.1, Node 24, npm 11 and Chromium 156 with SwiftShader on Linux. All six JVM pure and parity lanes passed at this revision in CI. [Issue findings](https://github.com/tolgraven/tolglow/issues/878#issuecomment-7370560566) · [CI run](https://github.com/tolgraven/tolglow/actions/runs/47051343145)

The historical bisect identified `a2217145` as the first failing commit. Its final 67 ms analysis window exposed the lead from anchoring the QA passage to delayed first-read time. The fix merged in `f45d6d600c7` takes the capture timestamp and passage phase from the same clock when the source opens. The confidence gate remains 0.8. [Bisect and fix](https://github.com/tolgraven/tolglow/pull/911)

## Reproduce

Use Bash, Python 3, OpenJDK 21, Leiningen 2.13.1 or later, Node 24 and Chromium. Install the dependencies with the ordinary Maven and npm registries available to those tools. Run the following from the checked-out evidence directory. Choose a new results directory for each run. Set `TOLGLOW_CHROMIUM_BIN` if Chromium has a different executable name or path.

```sh
git clone https://github.com/tolgraven/tolglow.git ../tolglow
git -C ../tolglow checkout --detach dcd27378df19bedcf9b5749715a5fcaad6ef122d
git clone https://github.com/tolgraven/afterglow.git ../afterglow
git -C ../afterglow checkout --detach 0258712873bd04bc8aeced2a44b0ad29095fee27
./replay.sh ../tolglow ../afterglow ./results-878
```

The script runs the committed JVM regression and independent capture probe, builds production Studio, starts the preview-only show on loopback and runs the committed browser gates. The Linux Chromium wrapper translates the harness's macOS Metal launcher option to SwiftShader. It preserves the committed browser assertions. The generated synthetic input uses Tolglow's delayed-synth fixture and needs no recording, real audio device or rig.

## Observed results

`lein test tolglow.qa.audio-lfo-studio-test` passed all five assertions. The independent probe sent 48 kHz mono delayed-synth PCM through the real capture and shape workers at 120 BPM. Capture and shape analysis shared the reference transport. The early input advanced the generated passage's transport by 6.375 ms. The probe matched the first captured PCM block to the fixture and measured the expected phase in both runs.

| Input | Measured PCM lead | Complete bar windows | Confidence | Estimated pitch |
| --- | ---: | --- | --- | --- |
| Aligned | 0 samples | 3/3 `:ok` | 0.9758–0.9846 | 82.516–82.554 Hz |
| Early | 306 samples | 3/3 `:low-confidence` | 0.0000 | 30.848–43.676 Hz |

The aligned shapes had 32 points and their first-harmonic phase was within 0.00624 cycles of the rising zero crossing. The early input withheld the shape. Each run reached EOF at 326,400 frames with timing valid, zero dropped or discarded frames and zero possible overflows. [Capture data](paced-probe.edn)

Both optimized Studio bundles built with zero compiler warnings. All six browser gates passed. Both LFOs reached two commits with status `ok`, and the Studio synth-cycle card showed 98% confidence at 82.6 Hz. The waveform catalog, Apply command, silence hold and phone viewport also passed. [Browser report](browser-report.json) · [Desktop](audio-lfo-desktop.png) · [Silence hold](audio-lfo-silent.png) · [390 px viewport](audio-lfo-phone.png)

The rehearsal qualifies synthetic input and the browser gates. Device clock and publication timing remain separately tracked. [#912](https://github.com/tolgraven/tolglow/issues/912)
