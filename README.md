# Push 3 XYZ and Studio Undo on the combined companion revision

This replays the [published software capture](https://github.com/tolgraven/tolglow/tree/1df63526bdb3b3d4012530f5e621cd5d61e0fbe0/review) on Tolglow `fd1708a8f7e6e98fd6f731547c446e6018eeba4b` and Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. The two repositories' Studio compilation inputs matched the prior pairing. The replay reused the production Studio JS bundle, SHA-256 `39c50de91b1178b64535576366f51e12d1aff0f21b65f03ef6d52aa7aca5ec16`.

Injected MIDI opened the XYZ pad grid in Chromium 156. The pad and Z detent drafted integer coordinates `[3 2 4]`, and the show held `[0 1 2]` until lift committed the edit. The closing display receipt returned the grid, and the next pad launched Merlot. The in-memory USB sink recorded 255 headers and 255 payloads. Studio History Undo returned HTTP 200, restored `[0 1 2]` and enabled Redo. [Model and display receipt](receipt.edn) · [Studio HTTP result](studio-http.json)

The GIF shows four captured display states at reading pace. Physical Push interaction remains tracked in [#529](https://github.com/tolgraven/tolglow/issues/529).
