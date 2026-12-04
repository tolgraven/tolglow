# Grid launch picker allocation

The chart shows how much owner-thread allocation the picker patch saved in each of 120 paired admission replays for Tolglow #918. Every pair saved at least 100.4 KiB. The range was 100.4–102.5 KiB and the median saving was 101.5 KiB. The archive reports individual-arm p50 values of 2,790.1 KiB stock and 2,688.8 KiB with the patch. The median saving comes from the pairwise differences.

## Measurements

- The receipt contains three committed owner snapshots, each with 64 fully prepared cue launches due on the same beat. The harness cycled through the snapshots and alternated which variant ran first. It warmed up for 100 pairs and recorded the next 120.
- For each replay, the harness measured bytes allocated by the calling JVM thread around the admission call using `ThreadMXBean.getCurrentThreadAllocatedBytes`. Each dot is the stock allocation minus the candidate allocation from the same pair in recorded order, using 1,024 bytes per KiB. The animated version reveals the same points in order on a fixed scale. The dashed line marks the median.
- Each measured invocation installed all 64 preparations and returned the expected complete owner model and ordered receipts. The comparison ran on Linux with OpenJDK 21, one effective JVM processor, and a 2 GiB heap. It measures isolated admission allocation. Whole-frame wall time and the quiet-Mac target have separate acceptance checks. [Harness](https://github.com/tolgraven/tolglow/blob/29228012a63a10a14ec9ae42d954cb109c2020c2/target-usage-final.clj) · [Measured scope](https://github.com/tolgraven/tolglow/blob/29228012a63a10a14ec9ae42d954cb109c2020c2/measurements.md)

## Provenance

The chart uses the `:raw` pairs from the `:admission-replay-beats` entry in `prepared.edn.log` at evidence revision `29228012a63a10a14ec9ae42d954cb109c2020c2`. The receipt’s SHA-256 matches the published manifest. [Raw receipt](https://github.com/tolgraven/tolglow/blob/29228012a63a10a14ec9ae42d954cb109c2020c2/prepared.edn.log) · [Checksum manifest](https://github.com/tolgraven/tolglow/blob/29228012a63a10a14ec9ae42d954cb109c2020c2/SHA256SUMS)

The stock replay used the prepared Tolglow merge `9024935ea94594f91a13e43b56fd0da9b4c81703` with Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. The candidate replay used the same revisions and swapped in only the `targets/remember` implementation from Tolglow `0883a341fec58ebf7be029ae5cd19b07d33832b0`. [Exact replay pins](https://github.com/tolgraven/tolglow/blob/29228012a63a10a14ec9ae42d954cb109c2020c2/final-pins.txt) · [Recovered picker commit](https://github.com/tolgraven/tolglow/commit/0883a341fec58ebf7be029ae5cd19b07d33832b0)
