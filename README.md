# Operator history conflict feedback

This capture uses Tolglow `dd6ab68ce8f96e404e3d7193aeaea8bdf0966deb` and Afterglow `e2f156be55e72c87d91221ce38dd0ace3ad51dbd`. The optimized Studio bundle at `acf9719de10b776d0d7cfef9f30c8f7ca736425c` has identical frontend source. [Before the change](https://github.com/tolgraven/tolglow/issues/510#issuecomment-7374602317) · [Afterglow PR](https://github.com/tolgraven/afterglow/pull/187) · [Tolglow PR](https://github.com/tolgraven/tolglow/pull/1062)

The fixture turns a virtual Push 2 knob through the real MIDI session and commits the edit on touch release. Two unattended writes set Ember to `0.44` and Ice to `0.23`. The developer REPL and two Chromium sessions each attempt Undo using the owned runtime. The browser test holds its last HTTP response while the real Studio WebSocket delivers the matching terminal result. The test compares the cursor, position, tree, both parameter values and captured DMX bytes before and after the rejections.

The running REPL and Studio returned `history-conflict` and the same message. The WebSocket result appeared in Studio before the HTTP reply was delivered. The cursor and position both stayed at 1, all nodes and parameters matched, and 843 further DMX packets kept the dimmers at `[112, 59]`. Chromium logged no page errors. [Machine-readable receipt](receipt.json) · [Studio screenshot](studio-history-conflict.png)

## Replay

Run `./run.sh /path/to/tolglow /path/to/afterglow /path/to/release-assets.tgz` with JDK 21, the offline Leiningen dependencies, Chromium at `/usr/bin/chromium`, and Playwright Core on `NODE_PATH`. The launcher verifies the optimized bundle and serves it from a loopback host. MIDI and DMX use capture-only adapters. [Matching archived bundle](https://raw.githubusercontent.com/tolgraven/tolglow/1b1206454eb3a4ecd1de9e609fc7cb631ca1f317/release-assets.tgz)

The 5.4-second clip records the actual Undo press and the WebSocket feedback shown while the HTTP reply is held. The same replay command also produces the GIF when FFmpeg is installed. [Live Studio clip](studio-history-conflict.gif) · [Clip receipt](clip-receipt.json)
