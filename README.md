# Push vector encoders on current master

The replay tested Tolglow `befbb4d27bb9e2ed9c621837020ebe1804e7d6d0` with the CI-pinned Afterglow `0258712873bd04bc8aeced2a44b0ad29095fee27` on OpenJDK 21. #898 shipped the vector takeover at `9b5552689a6c`. #1024 shipped the Studio panel lifetime change at `3851eae2fb62`. The replay also passed on `3717d7a04a681504158b7faebbd31d964a7ca30a`, the merge of #1042.

The replay runs an ordinary cue through the real show owner and sends virtual MIDI through the real Push 2 and Push 3 codecs and sessions. The fixture bank begins with eight occupied slots. Touching the third encoder spreads X, Y, Z and W onto physical columns 3–6, captured as zero-based encoder IDs 2–5. Four separate turns take the components to 0.05, 0.10, 0.15 and 0.20, changing only one component per turn. The scalar values covered by the takeover stay fixed. After the last lift and 1,001 ms of logical time, all four LEDs go dark and the original bank returns. The next turn on column 5 changes its original scalar to 0.6 and the ring retains its four values.

Push 2 uses captured palette replies and emits a dark base plus a channel-9 pulse for the touched slot. Push 3 uses a synthetic User Mode layout and emits touched white and three per-component palette values. The test scripts use captured MIDI and display transports. The JVM suite includes the Wayang renderer through an image backend.

Both devices run with #1042’s staging option enabled. The replay covers the running-cue bank. Pre-launch staged gesture history covers number and integer parameters. Physical qualification remains under #693.

`replay.clj` saves separate raw LED messages, accepted owner nudges, bank state and display views for each device. Execute it with the Tolglow test classpath and an output directory argument. The focused JVM suite ran 32 tests and 371 assertions with zero failures and errors.

`display-replay.cjs` feeds those captured views through the production `/push-display` route. The Chromium screenshots and `browser-receipt.json` record a stationary 472 px panel through touch, lift and retouch. Each dial center stays within 2.25 px of its encoder center. The panel retains the four committed values after lift and restores all eight bank labels at expiry. The optimized Studio and compute worker build emitted zero warnings.
