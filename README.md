# Cue intent evidence for #882

Tolglow `63b4b76685d49452b6a6dc7ce9ab9fe7721dfffa`, paired Afterglow `0258712873bd04bc8aeced2a44b0ad29095fee27`, OpenJDK 21.0.13 and Leiningen 2.13.1.

From the Tolglow checkout, run the proof against the paired CI pin.

```sh
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/proof.clj
```

[The full cue tables](cue-intent.md) come from that command. [The screenshot](cue-intent.png) shows a report rendered from the proof output in headless Chromium. The proof holds saved data only and exercises no physical output or Studio UI.
