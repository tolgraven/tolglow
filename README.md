# Push 3 gradient control on the current paired drafts

The release Studio renderer drove a memory-backed Push display from synthetic MPE MIDI in the cue-gesture profile. The still shows how the first of two held notes changes its gradient stop. The sequence opens the palette, holds two pads, changes each stop independently, reassigns a note to another member channel and lifts the encoder to apply the edit. Studio Undo restores the original three-stop gradient. Unit and controller replays separately cover standard MPE routing.

![First stop after fine hue motion](04-move-first-pad.png)

![Two stops, independent motion and return to the grid](palette.gif)

Tolglow revision: `a8f9e4bd7e0cc3001d490c0481a24e15fc85969a`. Afterglow revision: `1ae8a5d508c19e38a8f9770fc5e1f6fe041fe2c0`. The release inputs and tests are reported on the linked draft PRs. `receipt.edn` records the actual packets, stop values, framebuffer transfer counts, Undo response and subsequent Merlot launch.

With both repositories fetched, set `TOLGLOW_REPOSITORY` and `AFTERGLOW_REPOSITORY` to the two checkout locations and `PUSH_REPLAY_INDEPENDENT` to the absolute path of the supplied independent test file. The runner uses Leiningen, Node and Chromium, and accepts tool cache paths as described in its usage. Run it with the two full revisions, an output directory, and `all` to rebuild Studio and replay the test. The Tolglow checkout also needs the original published capture object `d0c8a1259e7a88c32239cb3ee00a7f08607ecce2`. Firmware-specific pad assignments, LEDs and physical display appearance await the attended device check.

The recorded cue-gesture run processed 18 synthetic MIDI events and captured 61 USB header/payload pairs in memory. Separate tests exercised standard MPE and cue-gesture routing. They included a fixed-channel timeline encoder sharing CC74 with member-channel Slide, two held color stops, and undo independent of the timeline zoom.

| Suite | Tests | Assertions |
| --- | ---: | ---: |
| Afterglow controller suite | 363 | 30,100 |
| Paired palette and controller tests | 140 | 2,080 |
| Independent paired replay | 5 | 197 |
| Tolglow controller integration | 62 | 1,153 |

Each suite passed. Some suites overlap. The additional controller probe checks duplicate note-on during an active target picker and palette. The original voice must keep ownership through its release so a running cue neither stops early nor stays stuck on.
