# Dense 3D venue

Run the complete show at both pixel counts with 64 moving heads.

```sh
AFTERGLOW_ROOT=../afterglow bin/profile-master --layout sculpture \
  --heads 10000,20000 --movers 64 --workers 2 --warmup 12 --samples 32 \
  --output /tmp/dense-venue.edn
```

The pixels occupy 24 curved RGBW strands in metre-space. An animated color
field samples all three axes. The heads occupy a ring truss, each with its own
position and mounting rotation. They aim at a moving world-space target. An
envelope controls rig-wide gain and a tween accents 16 pixels. The two rigs
span 80 and 158 ArtDMX universes respectively.

Each candidate frame runs through command admission, the effect worker pool,
fixture rendering, the output sink and compact preview projection. The preview
reads the first 16 pixels and all 64 moving heads. The independent-output run
also exercises frame completion, the publisher's direct presentation policy and
packet materialization. A deterministic physical clock advances by 25 ms each
frame. Real thread wakeup jitter, network delivery and browser rendering require
separate measurements.

The reference runs the scalar compiler and general renderer. It checks every
packet byte, model and intent and compares preview fields within `1e-9`.
Generating the reference for 20,000 pixels can exceed the show worker's 500 ms
deadline. The untimed reference has a 10-second deadline. Measured workers use
the production default. The EDN report includes each sample, GC counts, owner
and worker allocation, revisions and JVM options. CI archives the run as
`dense-venue.edn`.

Recorded results: [#1237](https://github.com/tolgraven/tolglow/issues/1237). Post new runs there as comments.
