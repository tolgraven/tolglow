# Push checkpoint registration

On Tolglow `5e482efb190af1b8d6ccb6678cc59a4ef0313cca` with Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f`, the isolated show owner restored a named checkpoint from virtual Push 2 and a working recovery from virtual Push 3. Both screens are actual production 960 × 160 browser display rasters. The timing gates exercised both legal orderings of presentation and registration. All MIDI and device output were captured in memory.

The baseline registry probe forced the failed test assertion by letting the display present before registration. The separate repeat-confirm probe used the new controller to select a second checkpoint during that interval. The owner rejected it at epoch 1 and accepted a fresh request after registration. The screenshot and animation show the first restore and Back interaction.

![Virtual Push 2 and Push 3 restore](baseline/virtual-push-restore.gif)

## Registered confirmation

The product change at `bb63298ed4f114c5da0476fb88f494055500a492` uses the same Afterglow pin. In the repeat-confirm replay a single press on either captured Push profile stayed pending for three display frames while registration was held. Releasing registration applied that same request and advanced the show to epoch 2. The close and replacement-lease tests verify that another session cannot inherit it. The scope is local capture with virtual MIDI.

[Reproduce the early repeat-confirm and inspect both owner receipts](repeat-confirm/README.md) · [Display event order across all eight cases](order.tsv)

The raster replay uses JDK 21, Leiningen, Node and Chromium. In a fresh checkout at either Tolglow pin, set `AFTERGLOW_ROOT` to the exact paired checkout. Build Studio, then run the replay from the Tolglow project root. On Linux, this fixture expects Chromium at `/usr/bin/chromium`.

```sh
npm ci
npm run studio:build
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/evidence/replay.clj /tmp/push-checkpoint-frames "$(git rev-parse HEAD)" "$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" all
```

![Production virtual Push displays on the final code](combined/virtual-push-restore.gif)
