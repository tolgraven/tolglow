# Room startup fallback browser evidence

Chromium 156.0.8078.79 with ANGLE SwiftShader ran the production Room preview bundles from master `64a2479b3ff525ccb87e40481669f7cf6e97c9ed` and candidate `a877932f7754f76506cde53f1e3d73a3b9a75c4e`. The loopback harness injected `document.hidden` and delivered a worker error before its first draw. AirPlay and Picture-in-Picture both held activity leases before that error.

The original fallback stayed suspended with no owners and delivered zero video samples. The candidate rendered its first room image with both owners intact. Its first capture callback produced RGB `86, 88, 92` after scaling the image to one pixel. Either owner alone kept drawing. Releasing the final owner suspended the hidden Room, and disposal removed its canvas owner and activity listeners. The stills show the live browser fixture after startup fallback. The GIF alternates the same stills.

The stock worker browser test passed on the candidate, including the ordinary visible fallback, fenced worker frames, and the injected shared hidden fallback. The 19 focused Node tests passed, and the production bundle rebuild reproduced all three hashes. The software fixture injects visibility at the document API and uses a capture sink. Safari, a packaged host, native hidden scheduling and a physical receiver remain part of [Room host acceptance](https://github.com/tolgraven/tolglow/issues/665).

`node bootstrap-browser-proof.mjs ORIGINAL CANDIDATE NODE_MODULES OUTPUT` replays the capture using the checked-in production assets. `CHROMIUM_PATH` can select another Chromium binary. [Draft](https://github.com/tolgraven/tolglow/pull/1140) · [Issue](https://github.com/tolgraven/tolglow/issues/1139)
