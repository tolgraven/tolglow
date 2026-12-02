# Independent whole-show signal admission checks

`manager-race.clj` ran on Tolglow `0d3eeef0e14b4395e82832b1b3ba74743dff0f53`. `verify.clj` and `wire-bound.clj` ran on `216769250e175982e480dfe50ddc70dddae1b540`. Both Tolglow checkouts used Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The show probes used Java 21 with no capture or physical devices. The small cap was 26,211 bytes and exercises the same UTF-8 limit check as the production cap.

The first revision accepted a recording after an independent scratch edit made the save 28,835 bytes. The fixed revision rejected that put, kept the scratch edit, and saved 24,479 bytes. Ordinary frame progress on every attempt caused the bounded stale-basis rejection. An accepted restore fenced the old result. The new-epoch put waited for the parked old check, then committed. The Transit check covered escaped strings, Unicode, tagged values, map keys and dictionary rollover. These receipts establish ordering and serialization size.

The useful entry points are `clojure.main manager-race.clj`, `clojure.main verify.clj`, and `clojure.main wire-bound.clj` with the paired sources on the normal Tolglow classpath.

[Issue #969](https://github.com/tolgraven/tolglow/issues/969#issuecomment-7357122783)
