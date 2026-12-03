# Forecast packets across one bar

[Tolglow #1128](https://github.com/tolgraven/tolglow/pull/1128) at `f6aea8b253be8fcd00cfed843b3897f51cfe5efa`, paired with Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. OpenJDK 21.0.13. These are in-memory DMX captures from two synthetic RGB fixtures with a virtual 120 BPM clock. There is no camera or hardware exposure in the replay.

The three series are an untouched owner without the candidate, a copied forecast for the registered candidate at each corresponding clock, and an independent owner that actually launched it. The first sample is the launch clock at 125 ms. The owner advances by one quarter beat per sample through 2,125 ms. Every displayed value comes from a captured or forecast packet at one of the 17 clocks.

`packets.json` retains the complete universe vectors for each arm at all 17 clocks. `capture.clj` calls the real public forecast separately for each prefix of the schedule, retains the full packets and asserts that they match the actual launch. It also verifies that the inspected owner's packets and model digests match the untouched owner's. `render.py` checks full packet equality again before producing the plot and five-second replay.

To reproduce, check out the Tolglow and Afterglow commits above. Resolve the Tolglow Leiningen classpath with `AFTERGLOW_ROOT` pointing at the paired checkout. Run `clojure.main` with that classpath and Tolglow's `test` directory, passing `capture.clj` followed by a path for `packets.json`. Put the exported JSON beside `render.py` and run that script using Matplotlib and Pillow.
