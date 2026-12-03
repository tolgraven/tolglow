# XR8 shutter and dimmer fidelity

Tolglow `f4a74ab9d701de7c3ef11313f8ed46f24f8c65f7` with Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The show owner ticked against an injected clock and sent all packets to memory.

- The Cameo wash's source envelope targets a literal strobe output. The 200 ms attack changes the shutter bytes to 0, 3, 6, 8, 11 at 50 ms intervals. The capability table returns `:unsupported-strobe-write`.
- Moving that envelope to the authored dimmer and color leaves source shutter byte 11 steady. The destination follows the attack during the 1 Hz pulse high and switches its dimmer to 0 at 500 ms.
- When an envelope targets a dimmer the source cue never writes, the destination gate uses full high level.
- The standalone HDR fixture pair uses a direct 1.25 dimmer drive and full red. The pulse high preserves the source RGB and dimmer bytes, including byte 64 on green and blue after HDR whitening. The low phase has dimmer 0.
- An incomplete fixture function profile returns `:source-strobe-profile-unavailable`. The focused owner test also checks that a zero lighting budget dims the admitted HDR pulse.

The original cadence and flash-guard comparison in this evidence branch uses a 40 Hz owner clock. Replaying its complete packet data against the corrected head gives the same bytes. Fixture optics remain unmeasured.

## Reproduce

Use the exact Tolglow and Afterglow revisions listed above and the repository's standard Leiningen setup. From the Tolglow source root, pass paths to this evidence tree's scripts and a writable output directory. An optional third argument to the Clojure script writes the previous cadence comparison into a separate existing directory.

```sh
lein -o run -m clojure.main /path/to/fidelity.clj /path/to/capture.clj /path/to/output
lein -o test tolglow.rig.capability-substitution-test tolglow.flash-guard-test
python /path/to/plot-fidelity.py /path/to/output
```

`fidelity-packets.edn.gz` contains complete captured packets by arm. The CSV and plots use the recorded channel bytes at the seven labeled sample times, held until the next sample for display.
