# Grid launches with a blocked preparation worker

This capture-only replay holds the first worker batch while the real show owner
accepts eight cue-target edits and advances a near burst. It then releases the
worker before the far burst. Each revision runs beside an inline twin with the
same authored launches, cue versions, and logical clock.

| Capture | Tolglow | Afterglow CI pin |
| --- | --- | --- |
| [Archived receipts](archived.json) | [`8900db26`](https://github.com/tolgraven/tolglow/commit/8900db2658ed38e74eff16e412ebec9c032a1120) | [`c1e1e216`](https://github.com/tolgraven/afterglow/commit/c1e1e216f964eb74882ae6bc77d393f8455c13a9) |
| [Repaired receipts](repaired.json) | `73d8748ee0cd8c910e83a274ad56fdaba5e916f6` | [`b80b3452`](https://github.com/tolgraven/afterglow/commit/b80b3452fd36fa34712bffc4abcf3521f6c6c5ee) |

Both runs retain each command's grid receipt, accepted instance IDs, capability
refusals, launch frame, and the final selected target. The in-memory capture
compares every DMX byte and committed instance with inline admission. The digest
covers the ordered sequence of per-universe byte vectors.

The archived runner queues one batch for each cue edit and exposes old results
after the first worker finishes. The repaired runner keeps one pending batch
and rejects obsolete completions. The near burst runs inline at its boundary
while the worker is blocked. The far burst uses preparation on the final cue
basis at its own boundary. After the eight edits, waiting batches fell from
eight to one and obsolete results marked ready fell from eleven to zero.
Both bursts fired nine launches and refused two incapable targets. The
first eligible frames were 500 ms and 2,025 ms, at observed beats 1.00 and
4.05. All 43,520 DMX bytes across 85 frames matched inline.

[PNG comparison](blocked-launch-preparation.png) · [Animated comparison](blocked-launch-preparation.gif)

## Replay

Use local Git repositories containing the exact commits above and a local
Leiningen dependency cache. The launcher extracts selected JVM source and
resource paths, builds the classpath offline, and removes the scratch directories
when done. The capture uses an in-memory sink and logical time.

```bash
./run.sh archived /path/to/tolglow /path/to/afterglow > archived.json
./run.sh repaired /path/to/tolglow /path/to/afterglow > repaired.json
python3 render.py
```

[render.py](render.py) uses Pillow and the DejaVu Sans font family. Set
`TOL938_FONT_DIR` if the TTF files are installed outside the default path
shown in the script.
