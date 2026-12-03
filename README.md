# Perform timeline visibility

The still is the actual Chromium viewport after scrolling back to the timeline. The GIF sequences three screenshots from one capture-only show. The captions report the measured timeline state.

The optimized Studio and paired backend ran at Tolglow  and Afterglow . Both release bundles compiled with zero warnings. On the baseline the browser used Studio  with the backend at . Its timeline, visibility and zoom sources match that backend revision.

The Playwright regression runs against the repository's  capture-only fixture. It counts style mutations on the event layer and 2D context clears on the waveform. The two hidden samples were separated by a 1.2-second wait. It reads outgoing WebSocket demand and verifies canvas identity, panel height, restored zoom, and resumed movement. A second round trip holds incoming frames to test reacquisition. All captures were taken with headless Chromium on Linux.
