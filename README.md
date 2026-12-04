# Cue launch on a fractional bar line

The still and slowed replay show captured ArtDMX dimmer values from an in-memory sink. With five sevenths of a beat per bar at 500/7 BPM, the first bar ends exactly 600 ms after launch. The two JSON traces include the source revisions and the output of posting at the nearest sample before, on and after the bar line.

The regression runs through the real show owner. With the matching Afterglow revision on the classpath, run `lein test :only tolglow.beat-scheduler-test/posting-a-cue-on-a-fractional-bar-line-fires-on-that-owner-tick` in Tolglow. The animated timeline holds each sampled result long enough to read it.
