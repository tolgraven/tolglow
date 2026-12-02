# Perform timeline zoom

These stills and the browser report show a running synthetic show in Chromium 156 on Linux. The playhead stays centred while the timeline moves from individual bars to a 256-phrase window on either side. At wide zoom, a picker groups overlapping events. Selecting an event opens its ordinary detail and action controls.

Final Tolglow source is 7f1fb64b5cd76b6473f01b323a9075400bcd6cb4, paired with Afterglow b80b3452fd36fa34712bffc4abcf3521f6c6c5ee. The GIF shows the zoom round trip captured at cbc6ea95b242ee4eb2e5a33187620a9012e50708. Later commits corrected how the picker retains a specific ramp through state changes. The final browser run covered 21 scale readings, the native event picker and the selected event detail. The separate pending-to-running check verified that Stop ramp appeared for the same selected event. The show generated its own audio and used a disconnected output.

Build the Studio release with its paired Afterglow checkout, then start the fixture.

```sh
lein run -m tolglow.qa.timeline 4191 target/timeline-qa/control
```

From another terminal, with CHROMIUM_PATH set to the Chromium executable, run the browser check.

```sh
TIMELINE_QA_ONLY=zoom node dev/studio/timeline-browser-qa.mjs http://127.0.0.1:4191 target/timeline-qa/out target/timeline-qa/control
```
