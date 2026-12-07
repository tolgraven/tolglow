# Venue fog and the 40 Hz frame budget

This capture measures what tracking four half-on foggers costs while Tolglow animates 2,048 RGBW pixels. The independent publisher spent an extra 0.027 ms of median CPU time and allocated an extra 9,640 bytes per publication in the fixed-heap run. The complete show exceeded its 25 ms budget with tracking both enabled and disabled.

## Reproduce the capture

From the full Tolglow checkout, with the paired Afterglow checkout beside it, run

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run -m tolglow.perf.venue-fog 2048 125 300
```

The arguments select pixels, warmup frames per case and measured frames per case. The existing master performance workflow publishes the EDN report as `venue-fog.edn` in its performance artifact. Timings are observations. A mismatch in the emitted fog integral or paired ArtDMX packets fails the benchmark.

The host runs the existing spatial RGBW, gain and accent effects, two effect workers and a four-nozzle cue. Each nozzle has a rated output of 60 m³/min and receives the same 50% demand in all cases. The fixture count, effects, packet encoder and capture sink are identical. Each control fixture omits only its fogger model. A completed block checks every byte of all 17 ArtDMX packets against the paired control and each nozzle's accumulated volume against its captured DMX level. No network traffic or fixture hardware is involved.

A full iteration advances the show clock by 25 ms and calls `show/tick!`. The direct case includes the sink call in the tick. The independent case invokes the normal `scheduler/publish!` after the tick, timing that operation separately. This arrangement measures how much work each call takes. Real-time thread wakeup, network transmission, browser preview and air movement in a venue are outside the capture. Both configurations warm together, and measured blocks alternate which configuration goes first.

Recorded results: [#1247](https://github.com/tolgraven/tolglow/issues/1247). Post new runs there as comments.
