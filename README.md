# Perform timeline visibility

The still is the actual Chromium viewport after scrolling back to the timeline. The GIF sequences three screenshots from one capture-only show. The captions report the measured timeline state.

The optimized Studio and paired backend ran at Tolglow e047f572bb50bc9e9b6831a0493b5fce1be77dfe and Afterglow 0258712873bd04bc8aeced2a44b0ad29095fee27. Both release bundles compiled with zero warnings. On the baseline the browser used Studio 808c904d9cb3ae1aae93e1b9d06a68ebda90fa97 with the backend at 4f50c398. Its timeline, visibility and zoom sources match that backend revision.

The Playwright regression runs against the repository's tolglow.qa.timeline capture-only fixture. It counts style mutations on the event layer and 2D context clears on the waveform. The two hidden samples were separated by a 1.2-second wait. It reads outgoing WebSocket demand and verifies canvas identity, panel height, restored zoom, and resumed movement. A second round trip holds incoming frames to test reacquisition. All captures were taken with headless Chromium on Linux.
