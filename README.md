# Named JVM test coverage

This focused run checked the eleven newly registered namespaces along with the project manifest and Push timeline tests. Tolglow `a4dcea3a3267f7f06e5d281f945bc0af51e8455e` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` ran on the cloud JVM. Device checks use the repository's synthetic inputs.

The receipt contains one clojure.test result per namespace plus the sizes of the two named suite lists. Set `evidence_dir` to this directory and `AFTERGLOW_ROOT` to the paired checkout. Run this from the tested Tolglow working tree with its normal test classpath.

```bash
export TOLGLOW_TEST_LANE_RECEIPT="$evidence_dir/receipt.json"
java -Djava.awt.headless=true -cp "$(lein with-profile +test classpath)" clojure.main "$evidence_dir/check.clj"
python3 "$evidence_dir/render.py"
```

The Python renderer uses Pillow and the DejaVu Sans fonts installed on Linux.
