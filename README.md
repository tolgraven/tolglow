# Refused sample retirement · Tolglow #959

The still and GIF show four observations from a controlled Java 21 run of the real `tolglow.studio.query-stream` retirement code. The revised test waits for the retirement task to return before asserting that both retirement sets are empty. The production JVM source is identical across the two commits. [Master `91834cdf`](https://github.com/tolgraven/tolglow/commit/91834cdfe29db8a3de9e399e6bb8e2ce6037f85d) · [Test fix `5e99f6d3`](https://github.com/tolgraven/tolglow/commit/5e99f6d36ee1ffec811509459e0c9f85f2625246) · [Issue #959](https://github.com/tolgraven/tolglow/issues/959)

For both a shut-down executor and a saturated single-worker executor, `sample!` recorded one refused start and ran zero samples. The probe held the close hook immediately after its counter incremented. At that checkpoint, close and detach each counted one and `retiring-queries` still contained the query. The original wait predicate was already true and its subsequent assertion about `retiring-queries` would fail at that checkpoint. The revised wait predicate was pending. After the probe unblocked close and the retirement task returned, both sets were empty and both counts were still one.

The GIF reveals the recorded observations in order. The frame duration is for reading. This is a deterministic JVM test probe with an injected callback hold. `Old wait` and `Revised wait` report the results of evaluating the corresponding test predicates on the observed states.

## Reproduce

Use Java 21, Leiningen 2.13.1 or later and Python 3 with Pillow and DejaVu Sans. Check out Tolglow `5e99f6d36ee1ffec811509459e0c9f85f2625246` and the paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The shell wrapper obtains the checkout's `lein classpath`. `TOLGLOW_CLASSPATH_TEMPLATE` can point to an existing `lein classpath` output to reuse its jars.

```bash
media=/absolute/path/to/this/capture
export AFTERGLOW_ROOT=/absolute/path/to/afterglow
"$media/capture.sh" /absolute/path/to/tolglow
python3 "$media/render.py"
```
