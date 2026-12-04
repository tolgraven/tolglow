# Showcase stop capture

Tolglow `822b2b3bef36d0e41aeaac7e378b3ab23672a222`, paired Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`, OpenJDK 21. Capture-only output, one owner tick every 25 ms. The script uses the real showcase model, runtime, scheduler, parameter sample and capture sink.

The operator launches Haze and Wash tide and starts the Mixed movement macro from the REPL. The operator schedules a Wash tide level ramp. The showcase player launches Beam shafts and schedules a Haze level ramp on the operator's existing Haze instance. At 925 ms `showcase/stop!` is called on the showcase player. The trace records both ramps and cue lifetimes through 3.4 s.

- `frames.csv` contains the committed parameter samples, the capture-sink frame and fog DMX byte, and owner/cue flags for the chart.
- `receipt.edn` records the held value and the scheduler's cancellation result.
- `showcase-stop-capture.gif` shows the measured values and lifetimes in capture order. `showcase-stop-capture.png` is the static plot.

From the cited Tolglow checkout with the cited Afterglow fork configured, generate the data, static plot and GIF using `capture.clj` and `render.py` from this evidence branch. The Python step requires Matplotlib and Pillow.

```bash
lein classpath /tmp/showcase-stop-classpath
java -Djava.awt.headless=true -cp "$(cat /tmp/showcase-stop-classpath)" clojure.main /path/to/capture.clj target/showcase-stop
python3 /path/to/render.py target/showcase-stop
```
