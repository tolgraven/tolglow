# Studio waveform period picker

The screenshots and animation show Studio connected over loopback to a running Tolglow show. The demo runs a single Breathe cue. Its level starts with a one-bar LFO. Selecting a pad changes the local draft. Update LFO commits it to the show, and Cancel discards it.

## Repeat the browser check

From the Tolglow source revision listed with the capture, install the paired Afterglow checkout as described in the project guide. In Tolglow, run `npm ci`, `npm run studio:build`, and `lein run -m tolglow.qa.waveform-period-studio`. Set `CHROMIUM_PATH` to the local Chromium executable if it differs from `/usr/bin/chromium`. The fixture starts its own loopback server and writes to `target/waveform-period-qa` by default.

## Check the saved show separately

`exact-period-acceptance.clj` starts a capture-only runtime, submits periods of 1/4, 1/2 and 1/3 through Studio’s Transit command handler, and checks their exact JVM values. It then saves a show containing 1/3, reloads it and checks the published Studio state. Run the script on Tolglow’s normal project classpath with a fresh temporary directory. From the Tolglow checkout, for example, use the following shell commands and supply the path to the downloaded script.

```sh
probe_tmp=$(mktemp -d)
java -Djava.io.tmpdir="$probe_tmp" -cp "$(lein classpath)" clojure.main /path/to/exact-period-acceptance.clj
```

## Recorded revisions and results

Tolglow source and browser QA were captured at `182aeefdc0ccc20568d3fea7aa1107cfc8f349cc`. The companion checkout was `6545eb4569af7c72910a4476627d8614b8c4ba4b`, with the same Git tree as the CI pin `dde534b4618eab0747e04ef53177df9b087c9127`. The separate save/load probe used the CI pin.

The release Chromium session applied one third of a beat, reopened the editor, cancelled a different draft and received a two-bar update from the REPL. A second browser at 390 × 844 then set 8 beats over half a cycle. The owner confirmed 16 beats, and the desktop browser followed. The phone’s grid scrolled horizontally by 111 px, with 44 × 44 px minimum touch targets and no overflow in the editor or page. The caption stayed visible at the end of its scroll range. Each GIF frame is a screenshot from this interaction. The GIF uses a two-second hold per frame for readability.

[Browser assertions](report.json) · [Hashes of the three served release assets](served-assets-sha256.txt)
