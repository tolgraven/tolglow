# tolglow

[Start a configured show](docs/application-startup.md) with `lein run`. Use `--headless true` to run the same show without Studio.

Lighting-show authoring, performance controls and Studio built on the paired
[Afterglow fork](https://github.com/tolgraven/afterglow). The Studio uses
ClojureScript, re-frame and Reagent; the JVM backend uses Ring.

## Repository map

| To work on | Open |
| --- | --- |
| Linux Bluetooth dance-floor sensor gateway | [linux/audience](linux/audience/) |
| JVM show logic, effects, fixture definitions and programmatic control | [src/tolglow](src/tolglow/) |
| Studio and Push UI components written with re-frame and Reagent | [src/studio](src/studio/) |
| Clojure and ClojureScript code shared across the wire | [src/shared](src/shared/) |
| Three.js renderer, fog, camera and graphics worker | [js/preview](js/preview/README.md) |
| Max for Live patch and companion scripts | [resources/devices/ableton-live](resources/devices/ableton-live/README.md) |
| Push display capture worker shipped in the JVM artifact | [resources/devices/push-display](resources/devices/push-display/README.md) |
| Browser assets, CSS and generated preview bundles served by Ring | [resources/studio](resources/studio/) |
| iPhone and Apple Watch companions | [native](native/) |
| JVM tests, JavaScript tests and browser workflows | [test](test/) |
| Profilers, development tools and command entry points | [dev](dev/) and [bin](bin/) |

The canonical JVM/build manifest is [project.clj](project.clj); JavaScript
dependencies and commands live in [package.json](package.json). Run `npm run preview:build` after editing
the graphics engine. It produces the two files the Studio loads at
`/studio/preview.js` and `/studio/preview-worker.js`.

The paired Afterglow fork is pinned as the `checkouts/afterglow` submodule. See the
[architecture and feature documentation](docs/README.md),
[test commands and verification limits](docs/testing.md), and
[open development issues](https://github.com/tolgraven/tolglow/issues). Physical lighting and device output
are explicit operations; starting the Studio does not activate a rig by itself.

## Run the studio

`make init` installs the pinned Java, Node and Leiningen versions into
`subsystems/` (nothing system-wide); `bin/` scripts use them automatically:

```sh
git clone https://github.com/tolgraven/tolglow.git
cd tolglow
make init   # submodules, pinned JDK/Node/Leiningen/XcodeGen in subsystems/, npm ci
eval "$(bin/get-path)"   # optional: use those tools in this shell too
npm run studio:build
./bin/studio --port 8500
```

Open `http://127.0.0.1:8500`. While working on the frontend, start it with
`./bin/studio --dev --port 8500` instead: ClojureScript saves then hot reload
open pages (including LAN devices, which reach shadow-cljs on port 9630), and
preview or compute bundle saves rebuild for the next refresh. The
`checkouts/afterglow` submodule supplies the
fork's source directly; `AFTERGLOW_ROOT` selects another paired checkout (for
example an Afterglow worktree). In an existing clone run
`git submodule update --init`. The Leiningen
project merges explicit application versions with the fork's project data.

```sh
./bin/test pure
./bin/test parity
npm run studio:test
npm run preview:test
npm run studio:build
```

The parity lane includes pure tests. Browser workflows, Docker jobs, physical
controllers and Apple builds have separate gates described in the testing guide.
Read [AGENTS.md](AGENTS.md) before changing source. Independent changes use focused
branches and pull requests targeting `master`. Find the existing issue for your
change, record its scope, then link the PR and verification evidence. Close the
issue after its acceptance checks pass. [Development issues](https://github.com/tolgraven/tolglow/issues)
