# Measuring the cost of a predictive interval

A cheap interpolation can still make an effect more expensive. At a stride of two, one worker frame builds the next endpoint and one blends toward it. Comparing the mean cost of this pair with two direct evaluations answers whether lowering this effect's sample rate bought worker time.

Recorded results: [#1241](https://github.com/tolgraven/tolglow/issues/1241). Post new runs there as comments.

## Reproduce

Use the paired Afterglow revision `3fd49ef6877cac57dbc5f0e185fedd2dc7607f39`. The standalone process instruments two functions while it owns the show workers.

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run \
  -m tolglow.perf.admission-cost target/profiles/admission-cost.edn 1024 128 48 80
```

Every measured run compared all universe bytes against the full-rate show. Projected linear RGB and native 3D aim agreed within 1e-9. All eight lit pulse frames, ten shutter transitions, one-shot lifetimes and emitted intents matched. The EDN includes counts, mean, p50, p95 and maximum stage cost, both decision pairs, holdout measurements and output traces. [Captured report](https://github.com/tolgraven/tolglow/blob/72284ace9c217dcec0c7e29d70b2cfe8816d46aa/docs/performance/captures/admission-cost.edn)

## Can a losing two-frame trial hide a useful interval?

Measure the finest interval that actually saves worker time **within the effect's permitted maximum**. At 40 Hz and 120 BPM the tested intervals of one, two, four and eight output frames correspond to 1/20, 1/10, 1/5 and 2/5 beat. An artist can cap an effect at any of them. A movement or pulse fidelity constraint can lower that cap before any cost decision. [Floor-footprint bounds for predictable aim](aim-curvature.md)

Let `D` be the cost of evaluating directly, `E` the cost of a complete endpoint frame, and `I` the cost of an in-between frame, all in worker CPU milliseconds. If the two stage costs hold at stride `s`, the per-frame cost is `(E + (s − 1) × I) / s`. The experiment checks each permitted stride and chooses the first one with a cost below `D`. It keeps full rate when every permitted interval ties or costs more. It also records what happens if a losing stride-two trial immediately keeps the effect at full rate.

Each scenario first calibrates the two stages at stride two, then commits its choices for all four caps. Independent show runtimes measure the actual worker costs at strides one, two, four and eight in forward and reverse order. One report uses the measured means. A second uses the stage medians weighted by their measured frequency, which describes a typical sampling cycle and resists individual timing spikes. Both remain available in the capture.

The spatial fields change by fixture position. Their motion over the measured beat range is affine, so each schedule can be checked against exactly the same full-rate scene. Predictive scheduling affects one effect at a time while a pulse and shutter one-shots continue on the output clock. The spatial wash runs across the strip, and the aim cases use either one shared target or separate shallow and deep expressions at each moving head.

Use Afterglow `14abdf9630baba74bbf70029a07609a14686eb01`. Its source tree matches the measured PR head `57c0056cc77cfb0c9230bc1906c784032275ec61`.

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run \
  -m tolglow.perf.stride-break-even target/profiles/stride-128.edn 1024 128 48 80
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run \
  -m tolglow.perf.stride-break-even target/profiles/stride-512.edn 1024 512 48 80
```
