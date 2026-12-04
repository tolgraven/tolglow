# Performer release on a fractional bar

At 500/7 BPM, a bar of 5/7 beat lasts 600 ms. These captures use the same real show owner and in-memory ArtDMX sink on both revisions. A synthetic Push 3 gesture sets a wash to 40%. An agent then requests 80% on the first eligible bar. The sample just before the release line, the line itself and its immediate successor each have a separate run in the JSON.

To reproduce, check out the Tolglow and Afterglow SHAs named in the desired JSON and set `AFTERGLOW_ROOT` to the Afterglow checkout. Apply `owner-test.patch` in Tolglow if the checkout does not already contain `fractional-release-scenario`. With Java 21 and Leiningen available, run from Tolglow:

```sh
lein classpath /tmp/hold-classpath
java -Djava.awt.headless=true -cp "$(cat /tmp/hold-classpath)" clojure.main /path/to/capture.clj /tmp/hold.json "$(git rev-parse HEAD)" "$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" focused
```

The fixed owner uses the new grid calculation. The preceding baseline fails the regression by design. The still is generated from the exact recorded frames with Pillow and the DejaVu fonts. The GIF holds each frame for readability.
