# HDR transport stop capture

The plot uses a single dimmer fixture on an in-memory DMX sink. The running
cue sets the dimmer to 30%. A saw raises HDR gain from 1 to 3 over four
seconds. The owner stops at 1.0 s and plays again at 2.0 s in each pause mode.

The baseline is Tolglow `906e5eb0b26084516f75ec7b78ebbac9513901fe`. The fixed
revision is `cb4d3f58953350709b6646ea6b33ea57c4aec9e9`. Both use Afterglow
`dde534b4618eab0747e04ef53177df9b087c9127`. The first field of each captured
pair is host milliseconds. The second is unsigned DMX from universe 1,
channel 1.

The Studio replay uses the same show owner, with requests to the real Ring
handler and direct REPL submissions. Each row captures the action, the DMX
byte, and the fixture intensity in Studio's response. The replay asserts that
Studio and the REPL both view identical transport, pause mode and intensity.

Run from the paired Tolglow repository.

```sh
lein with-profile +benchmark run -m clojure.main /path/to/studio-parity.clj
lein with-profile +benchmark run -m clojure.main /path/to/probe.clj
python /path/to/plot.py /path/to/fixed.edn hdr-pause-capture.png
```

[PR #1180](https://github.com/tolgraven/tolglow/pull/1180) · [Issue #699](https://github.com/tolgraven/tolglow/issues/699)
