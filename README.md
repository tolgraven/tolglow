# Staged cue recovery

Tolglow `29dce12ebcceb04de26ec7b3e8f38d714f3e5f02` integrates Claude’s staged cue branch `05725425` with master `73449eb4`. The paired Afterglow revision is `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`.

The JVM tests use an in-memory show. The staged and saved cases exercise the same commands used by Studio and the running REPL.

- `roundtrip.clj` stages a cue, edits its level to 0.73, exports the show, imports it and exports again. Plain and stepped knobs exercise both backup versions.
- `focused.clj` runs the staged cue, staged revision, typed knob and persistence test namespaces.
- `retirement.clj` repeats the controller retirement regression that failed on the old draft in November. It uses the capture transport in the repository’s test fixture.
