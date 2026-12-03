# Operator history acceptance on Tolglow master

- Tolglow host `53380b550a044f70187c98bc6c1502f643601fad`.
- CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`.
- Optimized Studio `acf9719de10b776d0d7cfef9f30c8f7ca736425c`, built with the same Afterglow pin. `run.sh` checks the Studio and shared release inputs against the host revision and checks the served JavaScript hash.

The replay uses a real loopback Studio host and the real Push 2 session. Virtual MIDI supplies notes, encoder detents, palette replies, and LED acknowledgements. Captured DMX shows the effect of accepted commands. Chromium drives the desktop history inspector and a second observer, plus a 390 px touch viewport. The replay writes and restores a disposable native show file. The physical devices and lighting network are outside the replay.

The original implementation merged at `c3459719e675b0571220c2e3b68d33265ab8cae2`. This package extends the archived browser sequence with unattended writes, save/restore across the fork, and duplicate receipt handling. [PR #564](https://github.com/tolgraven/tolglow/pull/564) · [Original browser evidence](https://github.com/tolgraven/tolglow/tree/9d57e892c479805dd5bb4ea77b55b17004ef3a0d/operator-history-510)

The paired Afterglow revision includes the history-position fence and retained target labels, momentary Push 2 edits, and the host target registry used for saved or retargeted edits. [History position and labels](https://github.com/tolgraven/afterglow/commit/78edcb01eee8a7616892d291db953a1bc526b838) · [Momentary Push 2 edits](https://github.com/tolgraven/afterglow/commit/6129663f3ff766f958396ffdbfadd6cc62c0e95a) · [Host target registry](https://github.com/tolgraven/afterglow/commit/df650461545a87ef5833031e73603206b5970bf3)

## Verified behavior

- Five simulated detents moved Ember from `0.5` to `0.75` during touch. Release recorded one edit attributed to Push 2. A second Studio window read the same committed tree.
- Studio undid and redid the next edit, retained sibling branches after a different edit, and required a choice at the redo fork. The keyboard preview left output unchanged and sent zero commands. The 390 px touch layout also supported explicit Apply.
- An unattended Ice edit left the tree intact. A later unattended Ember edit also left the tree intact, and Undo returned HTTP 422 with `history-conflict` while preserving both values. Studio showed the generic message “Edit history command rejected”.
- Native load restored the saved cursor and all five nodes under a fresh epoch. Studio preview stayed read-only. Applying the alternate branch produced dimmers `[99, 59]` with Ice still at `0.23`. A byte-identical repeat received `accepted` with no additional change to cursor, position, parameters or nodes.

## Scope

Studio exposes general branch navigation. Push 2 hands scalar edits to that same tree. The Push history controls added in #1042 are scoped to an active staged cue, which #510 tracks separately. The existing recovery panel exposes working, named and prior checkpoints. A chronological checkpoint browser, general Push tree navigation and optional sampled gesture recording remain outside this acceptance replay. Physical controller and lighting output are pending hardware checks.

## Replay

Run `./run.sh /path/to/tolglow /path/to/afterglow ./release-assets.tgz` from this archive. Supply Playwright Core on `NODE_PATH`, JDK 21, Leiningen, Chromium at `/usr/bin/chromium`, and FFmpeg. The launcher checks out the pinned sources in temporary storage and uses Leiningen's populated offline Maven cache. Set `TOLGLOW_510_TMPDIR` to choose another temporary directory for the host, browser profile, and video frames. The archived bundle has SHA-256 `fdf2a04c67ef318119922cd11535022b0f085e6eda97f79cd8039d92a29f628a`.
