# Drum Rack palette replay

The still and GIF plot all 64 RGB readbacks from a production loopback HTTP bridge and the shipped Max adapter with a synthetic LiveAPI palette. Each grid tile fills with the RGB bytes returned for its note. The rendering shows note order 36–99. It does not depict a physical Push display. The animation presents the captured request and readback states at a readable pace.

Both revisions read back `#FF3A34` for Ember on note 36 at startup. The replay then requests `#FF3A70` for that note.

| Revision | Note 36 after edit | Chain color writes |
| --- | --- | ---: |
| Master `1e37b88e` | `#FF3A34` | 0 |
| Candidate `5e4982c2` | `#FF3A74` | 1 |

All 63 other pads retain their captured RGB bytes. The repeat readback equals the post-edit readback. The harness asserts that repeat operations issue no writes and the unrelated track retains its name.

## Reproduction

Run `bash reproduce.sh /path/to/tolglow` with Node.js 24 and Python with Pillow and DejaVu Sans. It archives the exact two revisions, drives their actual loopback bridge through the synthetic fixture, stores the returned palettes in `before.json` and `after.json`, then renders the two media assets. For a different DejaVu Sans location, run the capture with `EVIDENCE_CAPTURE_ONLY=1` and use `python3 render.py --font-dir /path/to/fonts`.

The included `cue-page.json` is the exact 64-cue launcher projection. Regenerate it with `lein with-profile +test run -m clojure.main /path/to/page.clj /path/to/cue-page.json` from the exact candidate using Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. The real Ableton Live palette and physical hardware remain outside this capture.
