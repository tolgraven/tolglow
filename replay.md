# Readback grant transitions

The diagram summarizes a controlled replay on Tolglow `b379a156fa2f623ccf6699653415359180f04725` and Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The QA run used the real Jetty/Transit socket. Its latch held each actual observation sample until the first late frame arrived and was acknowledged. It then released that sample and recorded the fresh frame. The subscriber validated each patch’s exact base before acknowledgment.

After the socket’s initial unsubscribed full snapshot, Subscribe returned a late full snapshot reporting the grant unavailable, then a fresh patch with no grants. Acquire returned a late patch with no grants, then a fresh owner grant. Release returned a late patch still reporting the grant, then a fresh patch with no grants.

These are six ordered frames from the controlled reproduction. The CI job recorded assertion results. The diagram’s spacing and the GIF’s playback holds are editorial. The [sanitized trace](trace.json) records only frame kinds, freshness and grant states.

[Timeline PNG](readback-grant-timeline.png) · [Replay GIF](readback-grant-replay.gif)
