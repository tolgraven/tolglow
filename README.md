# Native Push 2 vector precision

One Shift detent on Showcase Searchlight Drift moved Centre X from 0 to 0.0001831083 m on both revisions. The master and fix rendered these values through the production Wayang adapter, with a 960 × 160 capture sink in place of the USB transfer.

| Tolglow revision | Centre X before | Centre X after |
| --- | ---: | ---: |
| Master `fc2ad9d36b7bbbf0f71f3fc0d315710581dadb92` | 0.000 | 0.000 |
| Fix `e5ff83a7343823e1cd4752f606592388fc028dfe` | 0.0000 | 0.0002 |

![Master and fix after the same Shift detent](media/native-vector-precision-comparison.png)

[Watch the four-frame demonstration](media/native-vector-precision.gif).

The paired Java 21 suite passed 43 tests and 393 assertions. It covered the shipped 16-bit aim, an 8-bit target in a mixed rig, and updates to the bounds and patch while the vector takeover stayed open. On master, Haze's fog channel advanced from 127 to 128. Can-can's pan advanced from `[141, 245]` to `[141, 244]`, while tilt held at `[114, 57]`. Saving and reopening kept `0.123456789` in the live value and cue preset for both cues. Physical Push qualification remains open.

## Reproduce

Use Java 21 and Leiningen from each Tolglow checkout, paired with Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. Set `EVIDENCE_DIR` and `AFTERGLOW_ROOT` to the absolute paths of this evidence checkout and the paired Afterglow checkout.

```sh
export AFTERGLOW_ROOT
paths="$(lein classpath)"
java -Xmx768m -Djava.awt.headless=true -cp "$paths" clojure.main \
  "$EVIDENCE_DIR/reproduce.clj" "$EVIDENCE_DIR/capture"
```

The harness prints the committed position and native label before and after the detent. It writes the two original PNGs into the capture directory.
