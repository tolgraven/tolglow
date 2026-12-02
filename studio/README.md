# Replaying the Studio and REPL edits

The replay drives the production ClojureScript UI in Chromium and sends REPL commands to the same running show. The host listens on loopback. Its ArtDMX capture sink uses one synthetic universe.

Use the Tolglow and Afterglow pins in the accompanying reports. Build Studio with Node and Leiningen, then run the checks below from the Tolglow checkout. Set EVIDENCE to the absolute path of this directory and CHROMIUM_PATH to a Chromium executable.

```sh
npm ci
npm run studio:build
capture_dir=$(mktemp -d)
mkdir -p "$capture_dir/control" "$capture_dir/results"
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main "$EVIDENCE/host.clj" "$capture_dir/control" &
host_pid=$!
trap 'touch "$capture_dir/control/shutdown"; wait "$host_pid"' EXIT
PLAYWRIGHT_MODULE="$PWD/node_modules/playwright-core" node "$EVIDENCE/browser-check.cjs" "$capture_dir/control" "$capture_dir/results" fixed "$(git rev-parse HEAD)"
```

The report and screenshots are written to the results directory. To reproduce the original hidden-field failure use the recovered draft at b9afc52d and change the replay mode from `fixed` to `baseline`.
