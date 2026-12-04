# Sending a displayed Capture take to Live

This replay uses a real Tolglow owner, its loopback Studio server and the release browser UI. An in-memory Live Set records companion commands and clip notes. The desktop tab withholds state delivery while the REPL saves a second take. The phone viewport reads the same running show in a new session.

![Desktop sends after the displayed take changes](capture.gif)

![Capture controls on a phone viewport](capture-reload-phone-390.png)

## Reproduce

1. Check out Tolglow at `661603fc8f6cf51f0e4d66b179e1a4f6ae321365` and Afterglow at `dde534b4618eab0747e04ef53177df9b087c9127`. Set `AFTERGLOW_ROOT` to the Afterglow checkout.
2. Check out this evidence branch separately. With Java 21, Leiningen, npm and Chromium installed, run the script below from the Tolglow checkout. Set `CHROME_BIN` to your Chromium executable when needed.
3. Read `combined-browser.json` alongside the screenshots. The receipt includes the stale and accepted request identities, fake companion operations, resulting notes, MIDI byte count and phone layout dimensions. The source tree contains the backend and ClojureScript regression tests.

```sh
bash /path/to/evidence/capture-live-1204-replay.sh /tmp/capture-live-replay
```

The hardware follow-up covers CoreMIDI and the licensed Ableton Live application on a Mac. These captures used Chromium on Linux.

## Replacement after a Send is admitted

The probe pauses a saved-take request after admission and before any Live companion command. A REPL capture replaces the latest take while it waits. Send completes with take 1’s original eight-beat phrase. Take 2 remains the current selection. Run the probe from the same Tolglow checkout. [Raw receipt](admitted-take.txt)

```sh
java -cp "src:src/shared:resources:test:dev:$(lein classpath)" clojure.main /path/to/evidence/admitted-take.clj
```

Use Afterglow `dde534b4` for this combined rehearsal. The earlier Naut rehearsal pin `60eb97c5` predates the Push 2 effect-selection API required by this Tolglow revision and fails during namespace loading.
