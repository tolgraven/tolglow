# #913 staged cue owner guard review

Exact Tolglow `e2377ead888be17a3e476ef29c5af7c4667c1f85`, paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`, Clojure 1.12.7. Studio revision `fc6a6c5225` has the same JVM implementation. Two tests passed with 68 assertions on a capture-only runtime and an actual Jetty listener bound to a loopback ephemeral port. [Test log](probe.log)

## Observed behavior

- A reopened stage kept its new sequence, cue and staged level of 0.32 when the previous opening sent edit, direct set, any gesture phase, immediate or grid launch, or cancel. All ten route variants returned HTTP 422 `stage-replaced` in both JSON and Transit. An exact retry of an earlier accepted edit returned its historical receipt. Sharing the old gesture ID did not alter or end the replacement's gesture.
- The unchanged grid launch retry returned a duplicate pending receipt for beat 4. The owner fired instance `0:1` at beat 4 with level 0.32. The exact retry after firing returned that same instance, including after another reopen. In pending and fired states, changing the opening sequence or changing or omitting either launch version returned HTTP 422 `command-id-conflict`.
- A deferred click with an old cue version returned HTTP 422 `stage-revised` for immediate and grid launches. The same held for a changed effect version. The current versions admitted and fired.
- A changed grid with the same command ID and launch preconditions still returns the original pending or fired receipt. The original grid and instance are preserved. This retry behavior predates the owner guard.

Run the isolated probe from this directory.

```sh
./run.sh "$PWD/probe.clj"
```

The runner archives the exact paired revisions into a fresh temporary directory and uses the existing workspace classpath. [Probe source](probe.clj) · [Runner](run.sh)
