# Signal-track recovery in Tolglow #944

Two capture-only probes compare the archived PR head and the repaired revision.
Both use the real show owner, authored Push commands, and an in-memory DMX sink.
The rehearsal runs for eight frames without live inputs or an agent round.
No controller or powered fixture is connected.

| Capture | Tolglow | Afterglow CI pin |
| --- | --- | --- |
| [Archived readings](archived.json) | [`7f89bf8a`](https://github.com/tolgraven/tolglow/commit/7f89bf8ab2e73d9157a0f2031597be35740c01e4) | [`c1e1e216`](https://github.com/tolgraven/afterglow/commit/c1e1e216f964eb74882ae6bc77d393f8455c13a9) |
| [Repaired readings](repaired.json) | [`3f7f61ee`](https://github.com/tolgraven/tolglow/commit/3f7f61eeef1c8d514840bb11d4f7184bfc70b2fe) | [`b80b3452`](https://github.com/tolgraven/afterglow/commit/b80b3452fd36fa34712bffc4abcf3521f6c6c5ee) |

## What the show owner captured

At beat 0.75 the original take committed two writes, 0.15 and 0.85, to
the same dimmer. The archive replay rejected the second with
`:command-id-conflict`. Frame 5, universe 1, channel 301 read 38.
The repaired replay accepted both writes and the same channel read 217,
matching the original take. The probe compares every captured payload byte.

The archive returned a second recorder handle for an active ID. Finishing
that handle returned an empty bundle and detached the first observer.
The owner still committed all three writes, but the first recorder retained
only 0.2 and 0.5. The repaired revision rejected the duplicate attach with
`:already-recording`. Finishing the first recorder immediately after the final
write drained all three offered frames and retained 0.2, 0.5 and 0.8.
The five output payloads in each duplicate-attach run exactly matched its
single-attachment control.

[PNG comparison](signal-track-recovery.png) · [Animated comparison](signal-track-recovery.gif)

## Reproduce the capture

The launcher extracts the exact commits from local Git repositories, resolves
the classpath offline, and removes its temporary files when it exits. These
receipts used Linux x86_64, OpenJDK 21.0.13, and Leiningen 2.13.1 with the
project dependencies already cached.

```bash
./run.sh archived /path/to/tolglow /path/to/afterglow > archived.json
./run.sh repaired /path/to/tolglow /path/to/afterglow > repaired.json
python3 render.py
```

[render.py](render.py) uses Pillow and the DejaVu Sans font family. Set
`TOL944_FONT_DIR` if the TTF files are installed outside the default path
shown in the script.
