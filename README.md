# Push vector zero and tiny-value readouts

A hardware-free replay of the native Push 2 vector takeover and the standard
Push 3 tethered renderer, holding the committed parameter values constant
between surfaces. The replay uses Tolglow PR #1200 at `e5ff83a7343823e1cd4752f606592388fc028dfe`,
PR #1202 at `49fbf573edd417e22d3776e2e6e39ddfd49d0e53`, and the merged
Afterglow companion `bf798e99af8ff9f86a67e24d4e17ab58e0107dad`.
[Tolglow #303](https://github.com/tolgraven/tolglow/issues/303)

| Committed axis | Native Push 2 | Push 3 tethered renderer | Studio formatter |
| --- | --- | --- | --- |
| Continuous `-1.234e-7` | `-0.000` | `-1.23e-7` | `-1.23e-7` |
| Continuous IEEE `-0.0` | `-0.000` | `0` | `0` |
| 16-bit Searchlight Drift Centre X `-1.234e-7` | `-0.0000` | `0` | `0` |
| 16-bit Searchlight Drift Centre X IEEE `-0.0` | `-0.0000` | `0` | `0` |

The first stored number is nonzero, with raw bits `be808ffde1023e12`.
The second is numerical zero, with the negative IEEE sign bit
`8000000000000000`. Push 3's semantic takeover data carries the same fixed
text as native Push 2. The tethered browser renderer computes its visible
label from the numeric slot and schema. Studio and tethered Push therefore
show compact scientific notation for very small continuous values and zero
when a patched value rounds to the zero label. Every captured edit retained
the committed parameter value.

![Native Push 2 takeover showing minus zero for a nonzero continuous value](continuous-native-push2.png)

![Native Push 2 Searchlight Drift takeover showing minus zero at four decimal places](showcase-aim-native-push2.png)

The headless JVM replay launches each cue, commits an ordinary `:param/set`,
injects encoder-touch MIDI through each profile, captures the semantic
display and renders the native Wayang panel. The ClojureScript replay runs
the captured Push 3 view through the production renderer and compares its
markup with the Studio numeric formatter. No device acquisition takes place.
The Studio suite passed 787 tests and 6,162 assertions.
[Exact captured displays and stored values](observed.log)

Run with Java 21, Leiningen, Node, npm and both local Git checkouts. The script
builds in a temporary directory.

```sh
bash run-replay.sh /path/to/tolglow /path/to/afterglow ./signed-zero-capture
```
