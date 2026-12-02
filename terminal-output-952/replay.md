# Terminal output stream ordering

This protocol diagram summarizes a controlled text trace from the real Jetty and Transit socket test on Tolglow `039737a0276dfbcd13e8c32c342a1b79bb96dd4d` with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`, using Java 21. The diagnostic injected sample delays of 120 ms at cursor 0 and 35 ms at cursor 1. The server used its 50 ms default sampling wait. These are replay settings. Playback holds and diagram spacing are editorial.

Both clients first received empty bootstrap full snapshots. The owner subscribed and received a late full snapshot whose query was unavailable, with one watcher attached. The spectator requested a different repository and received an unavailable full snapshot. When the fixture published output, the first sample completed at cursor 0. The next owner patch still carried the cached empty output and a late marker. The second sample completed at cursor 1. The spectator remained silent during the 90 ms probe.

The owner then requested unsubscribe. An already-queued output patch with a valid base arrived next, while one watcher was still attached. This trace contains that interim patch. The ordinary replay separately verified that watcher count reached zero on the empty full unsubscribe baseline.

[Sanitized trace](trace.json) · [Timeline PNG](terminal-stream-ordering.png) · [Replay GIF](terminal-stream-ordering.gif)
