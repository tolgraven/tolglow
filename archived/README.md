# Signal-track replay and recorder lifecycle

This capture uses the unmodified [Tolglow #944 head](https://github.com/tolgraven/tolglow/commit/7f89bf8ab2e73d9157a0f2031597be35740c01e4)
and its [Afterglow CI pin](https://github.com/tolgraven/afterglow/commit/c1e1e216f964eb74882ae6bc77d393f8455c13a9).
It was run on Linux x86_64 with OpenJDK 21.0.13 and Leiningen 2.13.1. The real show
owner processes commands and sends DMX to an in-process capture sink. The rehearsal
has no audio input or agent round. Both probes run without connected controllers or powered fixtures.

| Case | Receipt and output |
| --- | --- |
| Two writes on one beat | The authored writes at beats 0.375 and 0.5 both committed to the same instance and track at beat 0.75. The track retained both rows. On replay, the first write was accepted and the second was rejected with `:command-id-conflict`, although the cursor counted both rows as delivered. The committed level was 0.15 on replay and 0.85 in the original. Frame 5, universe 1, channel 301 contained 38 on replay and 217 in the original. |
| Duplicate attachment | A second handle for the same recording ID had a distinct writer in the `NEW` state. Finishing that handle returned zero frames and detached the original writer. The owner accepted and applied all three writes in both runs. The single attachment captured 0.2, 0.5 and 0.8. The original handle in the duplicate-attachment run captured 0.2 and 0.5, with no truncation flag. All five captured output payloads matched the single-attachment run byte for byte. |

[observed.edn](observed.edn) contains the owner receipts, rows, frame
digests, first differing byte and writer progress.

## Replay

Use repositories containing the exact commits above and a local Leiningen
dependency cache. The launcher extracts the JVM sources and resources from Git
into a temporary directory, builds the classpath offline and removes the
temporary files when it exits.

```bash
bash run.sh /path/to/tolglow /path/to/afterglow > observed.edn
```

[replay.clj](replay.clj) checks that the original writes were accepted before
it checks the observed failures. It exits successfully when both failures
reproduce on the pinned commits.
