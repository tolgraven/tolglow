# Transport offset and pitch extraction

Each EDN file contains one map per line. Each row gives the window index, extraction status, estimated frequency in Hz and confidence for one passage at one tempo and one transport offset. At a negative offset the transport reports a later beat for the same audio sample. At a positive offset it reports an earlier beat. The columns use the numeric offset passed directly to the production replay function.

Both paths use 48 kHz mono input, 480-sample blocks, full-band cycle extraction, eight bars, the default guard, three fixture passages and three tempos. The eleven offsets run from −30 through +10 ms. The capture path quantizes the generated passage to 16-bit PCM, runs both worker threads and advances its simulated host clock at each read. These runs measure extraction correctness. CPU and publication latency require separately paced measurements.

## Results

The two paths agreed on the status of all 666 windows they both completed. The capture worker completed 27 additional final windows. At zero offset, all 63 replay statuses matched master.

| Passage | Real capture and shape worker, over 33 tempo/offset combinations |
| --- | --- |
| 110 Hz sine | All 231 windows qualified. |
| Delayed synth | 226 of 231 windows qualified. All five low-confidence windows occurred at 180 BPM with the transport 30 ms early. At 25 ms early the synth qualified. |
| Plucked guitar | 101 of 117 played windows qualified. Seven fell below 0.8 confidence at 120 BPM and nine at 180 BPM. Guitar rest bars yielded 22 silent and 92 low-confidence windows. |

For the on-time control, the maximum pitch error on the known 82.5 Hz synth note was 0.159 Hz with the guard and 0.116 Hz on master. Both were within the specified 0.25 Hz tolerance. The guitar already produced low-confidence chord windows on master at 120 and 180 BPM. A single pitch reference would be inappropriate for that passage. The strict all-passages confidence criterion therefore remains open.

## Reproduce

Use Tolglow `e27491dab30c0dd8bd009a2534d59b505a1919a1` paired with Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. Set `AFTERGLOW_ROOT` to the paired Afterglow checkout, or put it beside Tolglow as `../afterglow`. Then run these from the Tolglow checkout, where `$report` is the absolute directory containing these scripts.

```sh
lein trampoline run -m clojure.main "$report/replay.clj" replay.edn
lein trampoline run -m clojure.main "$report/capture.clj" capture.edn "$report/worker_fixture.clj"
```

For the on-time control use Tolglow `f23d41127e4ae3761e4128469f011c564eec6624` and the same Afterglow revision.

```sh
lein trampoline run -m clojure.main "$report/replay.clj" master-zero.edn on-time
```

The simulated capture source and worker driver are the three functions from the archived Claude revision `6901c0808131b95a98b830dc3c56980b455f3d16` of `dev/tolglow/qa/audio_lfo.clj`. All analysis, capture and shape-worker code comes from the revision under test. The on-time control preserves the original master defaults.

Guitar plays every even-numbered bar and rests on odd-numbered bars. Its overlapping strings give the played bars multiple pitches. Rest statuses and low-confidence played bars are retained. The known-pitch controls are 110 Hz for the sine and 82.5 Hz for the final delayed-synth note.
