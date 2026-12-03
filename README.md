# Studio fixture assignment preview

The capture-only replay uses Tolglow’s repository demo rigs. The temporary source export pins “Wash steps” and its effect at version 1. The target patch assigns three washes to three installed ten-pixel tubes. The read-only query reports occupied RGBW addresses in universe 2.

- Desktop and tablet place cue search and the pinned selector on one row. The phone stacks them. Controls measured at least 44 CSS pixels in all three Chromium profiles.
- Desktop verified the keyboard tab order, a full-width empty search, the pinned cue, the per-head spans and a refusal of the position-dependent cue.
- A deliberate REPL move changed one demo pixel’s address within the same epoch. The open panel cleared the old spans and reported addresses 401–404 on reinspection. The fixture was restored afterward. The owner checks found no committed changes between the REPL edits.

[Still](fixture-translation-still.png) · [Workflow GIF](fixture-translation.gif) · [Raw browser receipt](acceptance.json) · [Span reference](spans.json)

## Reproduce

Check out Tolglow `0af466b228be67b7371cb449b3ffde668b292b27` and paired Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` in sibling directories. With Java 21, Leiningen 2.13.1, Node, Chromium at `/usr/bin/chromium`, and Python with Pillow installed, run `bash /path/to/evidence/repro/run.sh /path/to/local/output` from the Tolglow checkout. The script starts a loopback preview host and creates its demonstration export in a temporary directory.

The recorded run used Chromium 156.0.8078.79 on Linux. It served the six compiled files from `ae59d72b5b4b4c22baf224f916c9d1dc6c92c25a` after verifying that the final revision changed the Rig stylesheet and backend files, and it compared all seven served files with the local bytes. The reused Studio build passed 749 tests and 5,840 assertions.
