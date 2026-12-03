# Weighted-live producer stage capture

Software diagnostic for [Tolglow #387](https://github.com/tolgraven/tolglow/issues/387) and [draft #1118](https://github.com/tolgraven/tolglow/pull/1118). The capture used Tolglow `53cedcb97cd3788ac2a018206875a45f604e67ac` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`.

The public synthetic rig contains 2,048 RGBW pixels, 64 movers, eight washes and four moving fields. Each process drove the 40 Hz grid, warmed up for 160 slots and measured 240 slots. The render used two effect workers. ArtDMX was encoded into an in-memory sink. Each fresh Linux JVM ran OpenJDK 21.0.13 with G1, two reported processors, a 320 MiB initial heap, a 640 MiB maximum heap and `-XX:TieredStopAtLevel=1`. The stage and JFR work add diagnostic costs. The software capture makes no claim about physical output or comparative throughput.

The EDNs retain raw producer, publisher and stage timing receipts, packet counts and the same-clock JFR pause projection where enabled. `stages.tsv` contains the three slowest completed renders from `producer-stages.edn`. The image shows rank one and the GIF cycles through ranks one to three. Wall and CPU spans are inclusive. Worker-thread CPU is outside the calling-thread measurement.

## Capture results

| Mode | Completed renders | Stage receipts | Sink slots |
| --- | ---: | ---: | ---: |
| Default | 107 | — | 240/240 |
| Producer stages | 110 | 660 | 239/240 |
| Producer stages repeat | 92 | 552 | 240/240 |
| Producer stages with JFR | 103 | 618 | 240/240 |

Each sink receipt covered 18 universes. On the first producer-stage run, slot 321 had no publisher attempt. Slot 320's sink receipt arrived at 8418.100192 ms. Its scheduler handoff finished at 8421.696424 ms and its publisher timing row finished at 8425.474328 ms, after slot 321's target at 8418.277584 ms. The publisher selects the first slot after the completed handoff's finishing slot, so the next publisher row was slot 322 at 8443.485589 ms. All times are from the capture clock. [Scheduler source](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L344-L364)

The combined capture aligned JFR pause data to all 103 completed renders. 7 had a positive pause overlap lower bound. The individual runs illustrate capture behavior and output receipts.

The SHA-256 sums below identify the original CLI EDNs from which the public timing receipts were projected.

| Capture | Original SHA-256 |
| --- | --- |
| Default | `abc1ce927d654c8e2b674455f9078ad3ac9a8dd6aedd2f1c3f3181f385f848bd` |
| Producer stages | `590e4ce5a68316ba8fead1d7342624f82ade5e465717f6f0b0790f7d5fa6ec22` |
| Producer stages repeat | `19115f5685053b70971a1384b27fbd66214d5ce99cc769084800f2cd2cbb11a7` |
| Producer stages with JFR | `036b5c52e550972750ab2e5923ec129a09ef2f1500f24465b0cb5676945b426c` |

## Reproduce

Use the source pair above. From the Tolglow checkout, set `AFTERGLOW_ROOT` to the paired Afterglow checkout. Use a fresh JVM for each capture. The classpath command needs Leiningen 2.13.1.

```bash
cp=$(lein with-profile +benchmark classpath)
args=(-XX:ActiveProcessorCount=2 -Xms320m -Xmx640m -XX:TieredStopAtLevel=1 -XX:+UseG1GC -Djava.awt.headless=true)
java "${args[@]}" -cp "$cp" clojure.main -m tolglow.perf.weighted-live raw-default.edn 2048 160 240
java "${args[@]}" -cp "$cp" clojure.main -m tolglow.perf.weighted-live raw-stages.edn 2048 160 240 --producer-stages
java "${args[@]}" -XX:+UnlockExperimentalVMOptions -XX:-UseFastUnorderedTimeStamps \
  -cp "$cp" clojure.main -m tolglow.perf.weighted-live raw-combined.edn 2048 160 240 --producer-stages --gc-pauses
```

From the archive directory, with a classpath that points to the same Tolglow revision, run the verifier on the archived EDNs and regenerate the graphics with Pillow and DejaVu Sans. The verifier also accepts a fresh raw capture in place of each archived EDN. The timing values from a fresh run will vary.

```sh
java -cp "$cp" clojure.main verify-capture.clj default default.edn
java -cp "$cp" clojure.main verify-capture.clj producer-stages producer-stages.edn replay.edn stages.tsv
java -cp "$cp" clojure.main verify-capture.clj producer-stages-repeat producer-stages-repeat.edn
java -cp "$cp" clojure.main verify-capture.clj stages-and-gc stages-and-gc.edn
java -cp "$cp" clojure.main -m tolglow.perf.weighted-live.report producer-stages.edn 3
python render-evidence.py stages.tsv .
```
