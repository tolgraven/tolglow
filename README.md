# Schedule columns from a running show owner

The diagram and animation read the column names from the full agent observation of the repository's red-show fixture. The regression compares the research examples with the public owner projection. No lighting hardware is required.

Tolglow `3f441608cffbea72b9f9c82485fdd0abdd54d537` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` were used for this recording. The baseline column names came from the research snapshot at Tolglow `152df144f907b3d1cf107439f36ba0b7f9807259`.

From the Tolglow checkout, set `AFTERGLOW_ROOT` to the paired checkout and `evidence_dir` to the directory containing these files. The first command writes the owner and example legends to disk and runs the observation tests. Rendering uses Pillow and the DejaVu Sans fonts.

```bash
export LEGEND_RECEIPT="$evidence_dir/receipt.json"
java -Djava.awt.headless=true -cp "$(lein with-profile +test classpath)" clojure.main "$evidence_dir/replay.clj"
python3 "$evidence_dir/render.py"
```
