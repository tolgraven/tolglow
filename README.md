# Launching a cue from a retained observation

The real show owner accepted the observed cue “Röd tvätt”. Once that cue was removed, trying its original reference again returned `:stale-id` at `[:cue-id]`. The image and animation render the values in [receipt.json](receipt.json). The fixture uses an in-memory sink.

The tested Tolglow tree was `ae2bfee50870ab509e3181374d3d99679c17acce`, the clean combination of master `4d39a24905ad297355bfadc2d85141963ec79e73` and [#1022](https://github.com/tolgraven/tolglow/pull/1022) at `879030a00813ae20d2dfa20ba0700a353338cec0`. Afterglow was `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The Clojure script uses the repository's real-owner agent observation test fixture. It expects the test and development source directories on the project classpath.

From a checkout of the tested Tolglow source, set `AFTERGLOW_ROOT` to the paired Afterglow checkout and `evidence_dir` to this directory. The capture-only JVM can be run with the project's Leiningen test classpath.

```bash
export OBSERVATION_RECEIPT="$evidence_dir/receipt.json"
java -Djava.awt.headless=true -cp "$(lein with-profile +test classpath)" clojure.main -e "(load-file \"$evidence_dir/capture.clj\")(shutdown-agents)"
python3 "$evidence_dir/render.py"
```

The rendering script uses Pillow and the DejaVu Sans fonts installed on Linux.
