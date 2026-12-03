# Perform timeline pinch in Linux WebKit

WebKit WPE 27.2 ran the production Studio from Tolglow `7b158013d27b1eac2b6d7f5a41fd40794e1851dc` with Afterglow `baf6c3687ebb41400236971a99435c530fb2a937`. A loopback show owner ran an empty preview rig with no output sink. The Studio and compute worker release builds completed with zero warnings. The served Studio bundle matched the build byte for byte.

| Input over the timeline | Bars on each side of Now | New owner commands |
| --- | ---: | --- |
| Initial state | 8 | — |
| Spread with three overlapping Ctrl+wheel events | 4 | `+1` |
| Reverse direction in the same gesture, then end it | 8 | `−1` |
| End a gesture below the zoom threshold | 8 | — |
| Cancel direct touch, then start a fresh pinch | 16 | `−1` |
| Spread in a fresh gesture | 8 | `+1` |
| Gesture outside the timeline | 8 | — |
| Ordinary wheel inside the timeline | 8 | — |

The viewport and the owner's selected window agreed at every step. Now stayed one CSS pixel from the midpoint. Browser scale stayed at 1×. Page scroll stayed at 64 px through the gesture checks, then reached 179 px after an ordinary wheel turn. The four zoom requests returned HTTP 200. No page errors were recorded.

The harness injected cancelable DOM events with the gesture type and scale. Linux WPE exposes a `GestureEvent` global but cannot dispatch instances created through it. The replay verifies Studio's gesture handler in WebKit. Physical trackpad delivery and Safari or iPad behavior require an attended device run.

[Animation](perform-webkit-pinch.gif) · [Browser receipt](browser.json) · [Bundle hashes](assets-sha256.txt) · [Release build](release.log)
