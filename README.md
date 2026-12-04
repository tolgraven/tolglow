# Studio agent retarget allowance (#831)

The Chromium capture uses the optimized Studio build at Tolglow `b43a2b036c4a2a628c7d0daa48c5878aef893b7c` and Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. It shows Perform → Live in 1440 × 900 desktop and 390 × 844 emulated touch viewports. The Ring server and show owner are real. The fixtureless show uses a memory-only output sink and runs on explicit logical ticks.

- The desktop enters `1` using the labeled `Retargets per bar` input and saves with the keyboard. The real Transit settings request succeeds, and both browsers show an active allowance of `2` and a configured allowance of `1`.
- At beat `0.5`, two agents share the two admissions for a running parameter. The third request receives `rate-limited` with bar `0` and limit `2`. The first source’s refusal appears in Studio, and the parameter stays at its second admitted value.
- At beat `4`, the active allowance becomes `1`. The first new request succeeds. The second receives `rate-limited` with bar `1` and limit `1`. Studio shows one refusal for each source.
- A REPL settings command changes the configured allowance to `3`, and both open browsers update. The touch viewport saves `4` and both browsers show it with an active allowance of `1`.

The 8.4-second GIF shows the desktop’s initial state, settings edit, first refusal and next-bar readback. The desktop still is taken after the next-bar refusal. The phone still is taken after the touch save. `browser-report.json` records the setting receipts, underlying agent commands, owner readbacks, control geometry and hashes of the served release assets. Its source names and fixtureless show values are synthetic.

## Reproduce

Use the two Git checkouts, Node.js with npm, Java 21, Leiningen and FFmpeg. Set `CHROMIUM_PATH` to an installed Chromium executable or let Playwright install its Chromium build. The recipe archives the pinned revisions, resolves dependencies using the project manifests, builds Studio and opens the normal `/perform` route on a temporary loopback listener. `TMPDIR` may point to a location with room for the archived trees and build artifacts.

```bash
bash reproduce.sh /path/to/tolglow /path/to/afterglow ./capture
```

The output directory receives the two PNGs, desktop GIF, browser report and build log. The project’s CLJS suite passed independently at the same Tolglow revision, with 792 tests and 6,206 assertions. The optimized build used the project’s release command and cached package dependencies.
