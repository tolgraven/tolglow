# Pulse edge slope precision

The replay compiles Pulse from the real Tolglow and Afterglow source, draws each compiled shader into a one-pixel framebuffer in Chromium WebGL 2, and reads its red channel. Each input is tested with fixed Width and Edge slope and then with both supplied as float uniforms. The fixed path still receives phase as a uniform.

| Source | Commit |
|---|---|
| Tolglow before ramp normalization | `82b52c801638ca70064ed24d92e23dba32c42a10` |
| Tolglow with ramp normalization | `2c1662ff665f94d584d97c24f71dddcf16bb873e` |
| Paired Afterglow | `3261bae1095ad10cc54da229b08ed29c85299542` |

At Width 0.25, Edge slope 0.5, the halfway rise and fall each give red 128. With Edge slope `1e-40`, the phase 0.125 plateau is red 0 before the correction on the fixed path and red 255 after the correction on both paths. Results include zero- and full-width endpoints, zero slope, the smallest normal edge, and slopes whose edge underflows binary32.

At phase 0 and phase 0.25 with Edge slope `1e-40`, the corrected fixed shader gives red 0 and 255 on this replay. SwiftShader flushes the uniform slope and the dynamic shader gives the existing hard Pulse values 255 and 0. Intermediate samples in the subnormal phase region also follow device precision. The receipt records these rows as device-precision cases and keeps the ideal double-precision value beside the observed value. The GPU measurements use SwiftShader's software renderer.

The JVM oracle compares previous hard Pulse bits, fixed and dynamic IR, and the live prepared source against the linear ramp equation. It checks 1,874 sample points and 12 cycle means. The mean remains the authored Width.

## Replay

Have both revisions available locally, and install Java 21, Leiningen, Node 22 or later, Chromium with ANGLE and SwiftShader, and Python 3.

```sh
./replay.sh /path/to/tolglow /path/to/afterglow ./replayed-receipt.json
```

Set `CHROMIUM_BIN` and `TOLGLOW_LEIN_BIN` to override the executable paths. Set `TMPDIR` to a scratch volume if desired. Containers with their own isolation can set `CHROMIUM_NO_SANDBOX=1` if Chromium cannot initialize its nested sandbox. The replay uses an ephemeral profile and the browser's loopback debugging socket. It checks that the current shaders compile, complete without GL errors, and hit each expected byte within one byte outside the device-precision cases.

[Recorded receipt](receipt.json)
