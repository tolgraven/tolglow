# Agent retarget limit capture

The synthetic show runs at 120 BPM. It uses the existing #831 acceptance fixture and encodes real ArtDMX into an in-memory sink. The charts use the unsigned byte for universe 1, channel 1. Dots mark captured packets at logical owner ticks. Horizontal segments carry the most recent byte to the next tick. GIF pacing is for viewing.

- Direct writes in 4/4. Agent A and Agent B consume two allowances on one destination. The following proposals are refused and the dimmer stays at 204. The next bar lets an agent set it to 102. Later in that bar, Push 3- and REPL-sourced commands reach 51 and 0 after two agent writes have used the allowance.
- Scheduled writes in 3/4. The first ramp contributes one retarget while continuing through its samples. A direct set fills the second slot. A subsequent scheduled set and ramp start are refused at their due beats and the dimmer stays at 153. Another scheduled set fires on the next bar and changes the dimmer to 102.

## Reproduce

Requires Java 21, Leiningen, Tolglow and Afterglow checkouts containing the pinned commits, and Python with Matplotlib and Pillow.

```sh
bash capture.sh /path/to/tolglow /path/to/afterglow
MPLCONFIGDIR="$(pwd)/mpl-config" python3 render.py capture.json .
```

The capture defaults to Tolglow `9bbd80749bde3b0dec2f04cbfd94f1df380ecbc3` with pinned Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. The launcher accepts an optional output path and puts its temporary checkouts under `TMPDIR` when set. It resolves the paired classpath through Leiningen. To reuse a saved classpath, set `TOLGLOW_JVM_CLASSPATH` to the file containing the output of `AFTERGLOW_ROOT=/path/to/afterglow lein classpath` from the matching Tolglow checkout.

The JSON contains every captured datagram as base64, the sampled channel byte, the proposed command, and the owner receipt when applicable. The renderer decodes and checks the ArtDMX headers and byte offsets before plotting.

## Comparison with the earlier capture

The earlier evidence archive `70e197e` used Tolglow `0d7e91339135051dea727d9d6d96cb3c1b85916c`. The repeat on `9bbd80749bde3b0dec2f04cbfd94f1df380ecbc3` produced the same 64 encoded datagrams and the same logical tick times, actions, proposed values, and owner receipts across both scenes. The static chart's changed pixels are confined to the Tolglow revision printed in the footer. `comparison.json` records the two capture hashes and checks. Both scenes exercise the ordinary dimmer destination used by the original capture.
