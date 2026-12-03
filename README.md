# A quantized cue across an Ableton Link phase correction

This replay exercised Tolglow `e81da3c1fd81b302da489d2a01b8343ad42f58a6` with Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. It feeds timestamped statuses through the Link handler, advances the show owner and records its schedule, running cue instances and ArtDMX dimmer byte using an in-memory sink. This is a deterministic clock input. A physical Ableton Live session remains a separate qualification.

The operator schedules a wash just after beat 4. A quarter-beat correction crosses the bar line backwards. The wash stays queued at beat 8, fires at the first sample across it and continues running when the clock crosses beat 8 a second time.

| Observation | Beat | Cue state | Dimmer byte |
| --- | ---: | --- | ---: |
| Schedule next bar | 4.03 | Due at 8.00 | 0 |
| Phase correction | 3.78 | Due at 8.00 | 0 |
| Recross previous bar | 4.06 | Due at 8.00 | 0 |
| First tick across the target | 8.02 | Fired once | 255 |
| Recross the target | 8.10 | Same instance | 255 |

The image and animation render the trace in `result.json`. All 99 scheduler, clock, cue timing, scene draft and timeline tests passed with 2,791 assertions on the same pair. Fourteen separate checks also verified held-pad cancellation at the boundary, re-crossing after a release, a true seek and a meter change.

All ten trace rows matched the archived reference. The empty-queue hold case passed all eight assertions after integration.

## Reproduce

Check out the revisions above. Set `AFTERGLOW_ROOT` to the Afterglow checkout and `report` to this evidence directory. From the Tolglow checkout run

```sh
lein test tolglow.beat-scheduler-test tolglow.cue-timing-host-test tolglow.show.scene-draft-test tolglow.clock-test tolglow.timeline-test
lein test :only tolglow.human-holds-test/holds-keep-their-musical-time-across-seeks-with-an-empty-queue
lein trampoline run -m clojure.main "$report/held-pad-checks.clj"
export TOL_REPLAY_REVISION=$(git rev-parse HEAD)
export AFTERGLOW_REPLAY_REVISION=$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)
lein trampoline run -m clojure.main "$report/capture.clj" "$report/result.json"
python3 "$report/render.py" "$report/result.json"
```

The renderer uses Pillow, Open Sans and DejaVu Sans Mono. The original trace is available with [the recovered work](https://github.com/tolgraven/tolglow/tree/abf79a48394f716c18d507fa0838eabea1b27624).
