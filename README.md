# Candidate forecast purity and input fidelity

This probe uses Tolglow `3097d6e878a736c8b1875bdba10496682c882f04` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. It exercises the real show owner with a synthetic fixture, explicit clock ticks and an in-memory sink. It connects to no lighting hardware or output network.

## Reproduce

With Java 21, Leiningen 2.13.1 and Git, run this from the evidence checkout. Supply Tolglow and Afterglow repositories that contain the pinned objects.

```sh
bash run.sh /path/to/tolglow /path/to/afterglow
```

The runner exports both revisions to a temporary directory, resolves their Leiningen classpath and deletes the temporary source on exit. For an offline run, set `TOLGLOW_CLASSPATH_FILE` to an already resolved classpath from `AFTERGLOW_ROOT=/path/to/afterglow lein classpath` on the same pair. The recorded run used OpenJDK 21.0.13 and pre-resolved dependency jars.

## What the assertions cover

- Both virtual shows run the same seed-7 controller, registered waveform bound to a cue parameter and compiler phase accumulator. At 124 ms, one show runs four zoom-candidate previews and four general active-frame forecasts. The previews preserve the identical committed owner state, exported model digest and sink history.
- The untouched show and the previewed show have identical complete model and DMX digests at 124, 125, 250, 375 and 500 ms. At 125 ms the controller's next seed is `3923423697`, its next value is `0.9134932646993548`, the registered waveform phase is `0.25` and the accumulated phase is `0.33710312026019124`. All four subsequent draws, phase values and packets match the controls in [latest.log](latest.log).
- The copied general forecast of the 125 ms frame uses authored defaults and produces dimmer/red bytes `[51 102]`. The real owner uses its random and waveform overrides and delivers `[233 77]`. Explicit forecast launch parameters do affect the copy. A function substituted for a portable effect expression is refused before it runs.

The results support the narrow read-only prediction check in [#884](https://github.com/tolgraven/tolglow/issues/884). The broader [#850](https://github.com/tolgraven/tolglow/issues/850) look fidelity check still needs the host's resolved input overlays and the layered look comparison. The [general forecast](https://github.com/tolgraven/tolglow/blob/3097d6e878a736c8b1875bdba10496682c882f04/src/tolglow/automation/prediction.clj#L27-L54) advances the copied model without the [owner's waveform and modulation middleware](https://github.com/tolgraven/tolglow/blob/3097d6e878a736c8b1875bdba10496682c882f04/src/tolglow/show.clj#L3993-L4007).
