# Detached Perform viewport check

These captures came from the optimized Studio bundle, the real detached Perform
and standalone Room windows, and a JVM show bound to loopback with captured
lighting output. The test measures the canvas's viewport geometry and counts
calls that successfully return from the worker bitmap presentation context.
The headless Chromium run supplies blur and document-hide events explicitly
and supplies the AirPlay and picture-in-picture owner events at the canvas.
The worker, canvas, scroll positions, popup and shared Studio connection are real.
The counts exercise the renderer's activity gate.

| Checkout | Revision | Expected detached behavior at scroll top |
| --- | --- | --- |
| Master | `b4ef447fa99f4336e2fa0c0fecf91f2b4fa93511` | Active and continues to present worker bitmaps |
| Fix | `28fd7179ecc4c63797cc5dd5eb71db4259f5c28c` | Inactive until the canvas returns to the viewport |

## Reproduction

Use OpenJDK 21, Leiningen, Chromium, Node.js and `jq`. Both runs used the
Afterglow source at `60eb97c55751eef2d6414aec282dda9fd2c318aa`. Set
`AFTERGLOW_ROOT` to that checkout if it is outside Tolglow's sibling folder,
or set `CHROMIUM_PATH` if Chromium is installed outside `/usr/bin/chromium`.

Run from the applicable Tolglow checkout. Set `QA_SCRIPT_DIR` to the absolute
directory containing this evidence's scripts. Use `active` on master or
`suspended` on the fix.

```sh
npm ci
npm run studio:build
export TOL_ROOM_EXPECTED=suspended
bash "$QA_SCRIPT_DIR/run-loopback.sh" 0 "$(mktemp -d)" ./target/detached-room-report
```

The GIF replays the visible and below-fold screenshots from the browser run.
The regression at `28fd7179ecc4c63797cc5dd5eb71db4259f5c28c` also exercises
the case where another named output owner presents from a hidden popup.

The `final` directory contains the PR head's browser report and Chromium
screencast. The `candidate` directory retains the first fix run at
`b48474dd1e9ea6043b0aaba7f3f60155704261f4`. Set `TOL_ROOM_RECORD=1` to save
viewport screencast frames during the exact fix run.
