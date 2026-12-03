# First Room video frame after an accepted draw

`before.png` captures the first video-reader callback from Tolglow `2fb289985b4db3a1f559ae81d3f9dbab5f7db529`.
`after.png` captures the same callback from `4a9896b069890a4ce486f9dcac40c3f852f67e84`.

Both use the exact tracked production bundles in Chromium 156 with SwiftShader. The 360 × 270 probe deliberately holds the dark page compositor image as the worker accepts a lit draw. Its independent worker observation provides the expected lit pixels. The adjacent JSON files record the center pixels and whether the callback owned a worker bitmap.

[Issue #1032](https://github.com/tolgraven/tolglow/issues/1032)
