# Studio navigation after a rapid viewport resize

![The 320 px navigation rail after returning from 1024 px on master and the patch](./navigation-resize-before-after.png)

![A two-frame comparison of the same captured master and patched states](./navigation-resize.gif)

The captures show the Debug route after returning from 1024 × 768 to 320 × 640 CSS pixels. The rail covered x = 4–316 px in both releases. On master, Debug remained selected at x = 353.34–397.34 px with a scroll offset of 0 px, outside the rail. The patch restored the offset to 81 px and Debug passed the hit test at x = 272.34–316.34 px.

The master trace shows a wide layout that reset the scroll offset, followed by a single window resize at 320 px and no rail observer callback. The patched trace shows the same event sequence in round 2. Debug passed the hit test 12.3 ms after the window resize event. [Master trace](./master-resize-trace.json) · [Patched trace](./patched-resize-trace.json)

| Source | Revision |
| --- | --- |
| Tolglow master | `4a5417e62a660fc2f162ed2c92735edf15d91200` |
| Tolglow fix | `f3c6ccf907613c3b240f789369cfaa324e3fe516` |
| Paired Afterglow | `dde534b4618eab0747e04ef53177df9b087c9127` |

## Reproduce

Provide Tolglow and Afterglow Git checkouts that contain the pinned revisions, plus Java 21, Leiningen, Node.js, npm, Python 3 and Chromium. The captures used Chromium 156 on Linux. The script archives both revisions into temporary directories, installs their dependencies and builds with `npm run studio:build`. It runs the same shell check against each release on a preview-only Ring fixture. A diagnostic copy records browser events and takes screenshots on the resize path. Master can pass when the browser delivers both observer notifications.

```sh
CHROMIUM_PATH="$(command -v chromium)" bash reproduce.sh ../tolglow ../afterglow evidence
```

The six-profile replay checks keyboard navigation, shortcuts, history, a direct Debug URL, emulated touch and wheel input and six rapid resize round-trips at 320 px. It also checks that a manual pan stays in place through a height-only resize. The captured phone and tablet profiles use desktop browser emulation.

The mount-time viewport setup passed the full `npm run studio:test` suite, including the Studio static-render check. The suite ran 786 tests and 6,149 assertions with zero failures or errors.
