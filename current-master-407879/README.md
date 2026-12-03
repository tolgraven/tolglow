# Push XYZ after the current-master integration

The production Studio and compute worker build passed with zero warnings on Tolglow `407879273c21721b6db00a8c8104f606b8f5d759` and Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. [Build and focus results](build-and-focus.txt)

Chromium 156 replayed the injected MIDI scenario with an in-memory USB display sink. The early press stayed consumed. The show held `[0 1 2]` while the chooser drafted `[3 2 4]`, then committed once on lift. The closing receipt returned to the grid, and the next pad launched Merlot. Studio Undo returned HTTP 200, restored `[0 1 2]` and enabled Redo. The sink recorded 494 matching headers and payloads. [Model/display receipt](receipt.edn) · [Studio HTTP result](studio-http.json)

The retry gave the browser subprocess 90 seconds to return its receipt after the original capture hit a 20-second collection deadline. The browser assertions and product code stayed the same. The four recorded Push frames were byte-identical to the prior exact-pair capture and use the same short replay. [Captured frame sequence](xyz-chooser-replay.gif)
