# Studio follows an externally saved take

Release Studio and the capture-only show used Tolglow `24031d607edb692a37d2af4a0c09d4fcfce8809a` with Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f`. The final documentation correction in `a5350f0bdc0933b9dc8f60300124f001dabfef2e` changes no program, test or CI pin.

With the Connections panel frozen on take 1, the REPL saved take 2. The displayed download then returned HTTP 409. When updates resumed, clicking the new Download MIDI clip link returned the same 86 bytes as the REPL export, SHA-256 `9c114019dd0463399a347e8fab0720263cc9cb9b852dab40d84f667ed8481c99`. The animation alternates the actual panel screenshots from those two states.

The focused JVM suites passed 52 tests and 540 assertions. The independent suite adds a paused MIDI encoding test and passed 53 tests and 548 assertions. Studio passed 799 tests and 6,297 assertions. Optimized Studio and compute-worker builds reported zero warnings. This run used loopback Chromium and an in-memory show output. [Original browser recipe](https://github.com/tolgraven/tolglow/tree/de80ca92dc8d86abd5bf568fa6938043e27b8c65)
