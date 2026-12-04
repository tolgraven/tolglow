# Native Push 2 vector readouts

The show commits the same exact tiny value and then accepts the same injected
encoder touch on a bounded continuous vector and on Searchlight Drift’s
16-bit Centre X. Separate continuous controls receive the positive and
negative finite double limits and integers up to the column’s character limit.
The images are produced by the native Wayang panel.
[Original signed-zero diagnostic](https://github.com/tolgraven/tolglow/issues/303#issuecomment-7412741139)

![Before and after native Push 2 captures for a continuous value](native-vector-precision.png)

![Before and after native Push 2 captures for a large negative value](native-vector-wide-precision.png)

![Native Push 2 replay for tiny continuous, 16-bit and large vector parameters](native-vector-precision.gif)

The [reference log](before.log) and [candidate log](after.log) contain the
committed double bits, both Push profiles’ projections and the native text.
The reference and candidate use the same Afterglow revision. The correction
leaves the vector and its displayed bar position at the committed value.

The [capture script](replay.clj) uses the production renderer and the
hardware-free Push replay harness. With the chosen Tolglow checkout, its paired
Afterglow passed as `AFTERGLOW_ROOT`, and Java 21 plus Leiningen available:

```sh
java -Djava.awt.headless=true -cp "$(lein classpath):test" clojure.main /path/to/replay.clj ./capture
```
