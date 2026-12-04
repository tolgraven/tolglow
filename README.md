# Stems onset removal from an old catalog

Run `lein run -m clojure.main /path/to/probe.clj` from Tolglow at `f518e5eabdefbaa1417b8bc77319c506017d9cb0` with Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f` on its configured classpath. The probe uses synthetic shows, a Transit catalog and an in-memory output sink. It exercises the owner with the payloads Studio can produce. The reported run used the paired JVM classpath and clojure.main.

A subscriber displayed as an Ember launcher was replaced by an Ice launcher using the same ID. The older ID-only remove request deleted Ice. A request carrying the exact displayed subscriber preserved Ice. A request from a prior show epoch also preserved it. The complete current row could still be removed while the independent Flash subscriber survived.

## Studio browser replay

The baseline browser deleted Ice. With the candidate, the same stale click returned HTTP 422 and the refusal appeared on screen. After a show import, Ice reached the tab through the show stream before a withheld Ember catalog response arrived. Clicking the current Ice row then removed it and kept Flash. The fixture restarts synthetic capture after import and sends output to memory.

Use clean Tolglow and Afterglow checkouts at the pins in `revisions.txt`, with Chromium, Node, JDK and Leiningen installed. Set `AFTERGLOW_ROOT` to the paired checkout. In Tolglow run `npm ci` and `npm run studio:build`, then invoke the evidence script from that same directory:

```sh
/path/to/evidence/replay.sh candidate /tmp/onset-candidate
```

For the previous behavior, build Tolglow at `57b0573c9401722ce7ccd07bff4eadece86cc22b` and run the script with `baseline` and a separate output directory. Set `CHROMIUM_PATH` if Chromium is installed outside `/usr/bin/chromium`.

![Stale Ember click, current Ice row and surviving Flash route](stems-onset-removal.gif)
