# Push checkpoint registration

On Tolglow `5e482efb190af1b8d6ccb6678cc59a4ef0313cca` with Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f`, the isolated show owner restored a named checkpoint from virtual Push 2 and a working recovery from virtual Push 3. Both screens are actual production 960 × 160 browser display rasters. The timing gates exercised both legal orderings of presentation and registration. All MIDI and device output were captured in memory.

The baseline registry probe forced the failed test assertion by letting the display present before registration. The separate repeat-confirm probe used the new controller to select a second checkpoint during that interval. The owner rejected it at epoch 1 and accepted a fresh request after registration. The screenshot and animation show the first restore and Back interaction.

![Virtual Push 2 and Push 3 restore](baseline/virtual-push-restore.gif)
