# Offline weighted-venue outlier report

![A synthetic timeline of one 71 ms producer render, six publisher deliveries of frame 3, and one missed producer wake.](outliers.png)

The [four-second GIF](outliers.gif) highlights the producer interval, the
publisher receipt at its target, and the delivery lookup for its own source.

The still depicts the checked-in [synthetic timing rows](synthetic-capture.edn)
and [CLI output](outliers.txt). This hand-authored input exercises a slow frame,
a separate publisher that holds an older source, and a missed target whose
actual wake falls after the render. It contains no capture from Naut or a
physical fixture. The command ranks slot 5 first at 71 ms from start to ready,
and its target publishes held frame 3. The measured-window receipt counts are
one current and five held. Per-render GC, stage wall time, and thread CPU stay
unknown in this input. [Tolglow #387](https://github.com/tolgraven/tolglow/issues/387)

## Reproduce the report

Use Tolglow source revision `e547cc19ace5125673cc690c84654ef7ca41e353` with the
normal paired Afterglow checkout. Run this from the Tolglow checkout and point
at the copy of the input on this media branch. The analysis only reads EDN.
[Exact report source](https://github.com/tolgraven/tolglow/blob/e547cc19ace5125673cc690c84654ef7ca41e353/dev/tolglow/perf/weighted_live/report.clj)

```sh
lein with-profile +benchmark run -m tolglow.perf.weighted-live.report \
  /path/to/synthetic-capture.edn 2
```

The saved output was produced by the same `-main` with Java 21.0.13 and
Clojure 1.12.7. US and Swedish JVM defaults produced identical bytes. To
regenerate the still from that text, run `python3 render-still.py` with
Matplotlib 3.10.8 in this directory. Run `python3 render-demo.py` with Pillow
and DejaVu Sans to regenerate the GIF.

## Previously saved Actions captures

The command was also checked against retained local copies of two public GitHub
Actions artifacts. A fresh archive download was unavailable. The Actions API
listed both artifacts and its storage redirect returned HTTP 403, so the
numbers below come from the retained copies. Both captures had 240 nominal
slots. No measured missed producer wakes were recorded. Their slowest render's
target held an earlier source and neither slowest render had an own-source
receipt. Per-render stage wall, thread CPU, and GC overlap were unavailable.

| GitHub Actions artifact | Slowest producer slot | Start to ready on capture clock | Elapsed wall | Current / held |
| --- | ---: | --- | ---: | ---: |
| [45594783299](https://github.com/tolgraven/tolglow/actions/runs/45594783299/artifacts/15012109989) | 181 | 5352.016 ms to 5442.432 ms | 90.415 ms | 56 / 184 |
| [45597282550](https://github.com/tolgraven/tolglow/actions/runs/45597282550/artifacts/15014817311) | 294 | 8405.914 ms to 8553.329 ms | 147.415 ms | 32 / 208 |

- Retained EDN for run `45594783299`, SHA-256 `10cbe167f5298fb757958d5dd1147e590bc648c0bbf710f6def68ca9cdec67d7`.
- Retained EDN for run `45597282550`, SHA-256 `0dc36c04c4c3c7dc5fcc303003c40406993b3bfecc5f9a973d6239110eabb6cc`.

The live Naut ABBA summary concerns a separate capture. That summary does not
publish producer rows, so there is no per-frame Naut attribution here.
[Published Naut summary](https://github.com/tolgraven/tolglow/issues/387#issuecomment-7386346989)
