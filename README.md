# Measure the target picker on Naut

Tolglow remembers which fixtures a performer selects when launching a cue. PR #1194 changes how it increments those counters. This comparison measures the cost on a beat that launches 64 cues on the 2,112-fixture rig. Each timing run drives the original show owner and captures its output in memory. [Product change](https://github.com/tolgraven/tolglow/pull/1194) · [Performance criterion](https://github.com/tolgraven/tolglow/issues/918)

## Reproduce

Use the existing Naut Tolglow session, its usual host CPU wrapper, and the same Microsoft JDK 25.0.2 as the earlier quiet run. Reserve a quiet CPU slot. The inputs are existing repositories containing the source objects below, the Maven repository used for the previous #918 runs, and a new results directory. The runner reads the repositories and builds its two variants in temporary directories. It checks the source blobs before starting Java. Each JVM uses one effective processor, a 2 GiB maximum heap and G1.

```sh
shasum -a 256 -c SHA256SUMS
export TOLGLOW_918_MAVEN_CACHE="$HOME/.m2/repository"
tolgraven-cpu run --mode host -- python3 compare.py "$TOLGLOW_REPO" "$AFTERGLOW_REPO" "$RESULTS"
```

Set `TOLGLOW_918_JAVA` to the JDK's absolute `bin/java` if the pinned runtime is outside the current path. The four correctness runs cover both explicit and selector-based targets under inline, prepared-ahead and threaded launch preparation. Each must reproduce the known digest of 100 ordered ArtDMX frames. The next four fresh processes measure 20 bursts each in baseline, picker, picker, baseline order. Each runs the stock entry point `tolglow.bench-reload-takeover 20 mixed background bursts`. The controller records start and end times, one-minute system load every two seconds, the EDN digest and exit status. Preserve the EDN, JSON and stderr for each arm. Recheck a complete set with the same invocation and `--verify-only`.

For each arm, compare owner wall time, owner CPU, owner allocation, grid admission time and the maximum number of frames late. Check all 1,344 preparations including warm-up, the compile counts and sampled load before interpreting the wall times. The tracked quiet-host target is a median owner time below 8 ms with sampled load below 4. The tested wall time covers the launch beat. The hardware result for this candidate is pending. [Earlier Naut comparison](https://github.com/tolgraven/tolglow/issues/918#issuecomment-7370707621)

## Source identity

Both arms use the stock Tolglow harness at `4416ca0063fae640e8730d7d3017e634a8ae5bf4` and Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. These pins match the prior grid-launch diagnostic. Archived checkouts print nil for their own Git revisions, so each arm writes the pins and verified file blob to its stderr receipt.

| Arm | Source of the change | Effective Git blob for spatial/targets.clj |
| --- | --- | --- |
| Baseline | Stock harness | `00c6ebe93b9b51712402f4f5fb05a12f5b534ef6` |
| Picker | Diff from the parent of `0883a341fec58ebf7be029ae5cd19b07d33832b0` to that commit | `925972e08872c5d02c995bd9038f11c72d9bed58` |

The PR's complete file includes fixture-role support introduced after the stock harness. Applying only the PR diff preserves the stock group selection in both arms. This package includes that diff as `picker.patch`, so the Naut checkout only needs the two stock source revisions. The 156 relative Maven jar paths are identical to the earlier replay. [Original paired allocation measurements](https://github.com/tolgraven/tolglow/tree/29228012a63a10a14ec9ae42d954cb109c2020c2)

## Linux rehearsal

All four capture reports matched the expected sequence across 100 frames in each of the three preparation modes. Both prepared modes installed 128 launches per case. The final launcher also reproduced the selector capture from the bundled patch. The checksum reader rejected a deliberately altered report.

The first stock timing arm exited at its existing first-frame publication check. The stock owner requires the new effect revision to be accepted in the first frame after submission. It threw before it printed any burst timing distribution. Maximum sampled one-minute load was 8.44 on this shared Linux host. The collector kept the failure and stopped before starting B1. These files provide an output comparison and an example of a rejected timing run. Naut's quiet wall-time comparison remains open.
