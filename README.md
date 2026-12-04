# Reproduce the Push 3 display timeout diagnostics

On Java 21, check out Tolglow `a61060a5186ace5b5fd8ce99eecdabb173447cd7` with the paired Afterglow `dde534b4618eab0747e04ef53177df9b087c9127` in the sibling directory. From Tolglow, use the regular Leiningen test profile and the harness beside this document.

```sh
lein test :only tolglow.authoring.variation-control-test/push-3-pad-selection-waits-for-transfer-and-compares-the-presented-owner-basis
lein with-profile +test run -m clojure.main /path/to/observe.clj
```

The first command exercises the normal interaction. The second delays the first capture and then, in a fresh fixture, injects a capture error. In each case the original test throws at its two-second queue poll. The harness checks the worker state in the exception and exits successfully when both match expectations. Elapsed times vary. The USB and MIDI transports use the test's existing capture sinks.
