# Offline rehearsal packet comparison

![Four logical frames around beat 92.75, comparing a timed held frame with the default run](held-frame.gif)

[Still at the held frame](held-frame.png)

At logical time 46,375 ms (beat 92.75), the 500 ms worker deadline held the packet from 46,250 ms. The default logical-time take and replay instead produced the expected packet at that frame. Both paths matched again on frame 371. Frame numbers are zero-based. [Tolglow #1050](https://github.com/tolgraven/tolglow/pull/1050) · [Controlled run and original vectors](https://github.com/tolgraven/tolglow/tree/b3ab0b5fc399d9a45e5a3539e9c139bd1892d1d5)

Each hash is a packet equality marker. Its value has no light-level scale. The measurements came from an in-memory capture of synthetic inputs. The GIF steps through the table for reading and does not model real-time playback.

## Reproduce the illustration

Run `python3 render.py` with Pillow and the DejaVu Sans and Sans Mono fonts installed. Use `--font-dir` if the fonts are outside `/usr/share/fonts/truetype/dejavu`.

The input is the original pair of 512-hash vectors. The first is the timed capture with the single held packet. The second is the published clean replay, which both the default take and replay matched on the reviewed integration. The display selects frames 368–371. Their logical timestamps use the 125 ms frame interval anchored to the measured frame 370 at 46,375 ms. [Original digest vectors](https://github.com/tolgraven/tolglow/blob/b3ab0b5fc399d9a45e5a3539e9c139bd1892d1d5/published-failure-digests.edn) · [Full-vector verification](https://github.com/tolgraven/tolglow/blob/b3ab0b5fc399d9a45e5a3539e9c139bd1892d1d5/compare-deadline.clj)
