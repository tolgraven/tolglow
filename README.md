# Same-bar auto configuration on the show owner

This capture-only probe uses the existing 2023 RGBW test fixture. A REPL operator submits `:auto` with `:at :next-bar`. An agent in a distinct conversation calls the public `configure_auto` tool with `"next-bar"`. Both submit a one-cue automatic selection policy with seed 7, a one-beat interval, and one-beat one-shot launches. The operator selects `:wash-color` and the agent selects `:accent`. These are cue whitelist choices, with no named mood, section, or palette change.

The runner exports only the pinned source trees into a disposable directory. It uses an ArtDMX encoder and memory sink and does not open a device or socket. It records the final owner configuration, committed launch and end commands, live instances, and full encoded packets from the tick before the bar and the tick on the bar.

Run with both repositories available locally, Java 21 or later, and a Leiningen classpath saved from the pinned Tolglow checkout with the pinned Afterglow checkout in `AFTERGLOW_ROOT`.

```sh
AFTERGLOW_ROOT=/path/to/pinned/afterglow lein classpath > /tmp/827-classpath.txt
/path/to/evidence/run.sh /path/to/tolglow /path/to/afterglow /tmp/827-classpath.txt /tmp/827-packets.edn
```

The verified runner uses only the dependency jars from that classpath. It loads all application and companion source and resources from the pinned exports. The classpath file is a local input and is not part of the receipt.

The packet file contains one EDN record per source order. Each recorded tick includes the frame number, beat, packet length, SHA-256, and complete encoded ArtDMX bytes in hexadecimal. The raw stdout reports the same digests without the packet bodies. Frame sequence numbers can differ between runs because the agent tool waits for its receipt by stepping the capture-only owner at the same logical position. Each ordering samples the same logical ticks.
