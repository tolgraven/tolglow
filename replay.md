# PR #945 Link nudge timing replay

Tested Tolglow `8c1de6fb568be80d04d88a600f1ef793a177cc54` with its paired Afterglow `b2acbb233d49b96a896822bfc029a57a8dba2fdf`. The runner injected timestamped `:link/status` events into the real Afterglow Ableton Link handler and advanced Tolglow with `show/tick!`. It submitted one `:schedule/post` for the next bar and collected the owner’s schedule receipts, running cue instances, and ArtDmx packets from an in-memory sink.

| Observation | Playhead beat | Owner schedule | Running cue instances | Dimmer byte |
| --- | ---: | --- | ---: | ---: |
| Cue posted | 4.03 | Due at 8.00 | 0 | 0 |
| Backward quarter-beat Link nudge | 3.78 | Due at 8.00 | 0 | 0 |
| Recrossed beat 4 | 4.06 | Due at 8.00 | 0 | 0 |
| Last sample before target | 7.90 | Due at 8.00 | 0 | 0 |
| First sample across target | 8.02 | Fired at 8.02 | 1 | 255 |
| Second nudge | 7.96 | Queue empty | 1 | 255 |
| Recrossed beat 8 | 8.10 | Queue empty | 1 | 255 |

The firing sample was captured at 2250 ms. Subsequent clock corrections rebase historical beat coordinates. The still and GIF use the firing sample’s actual launch beat and the final sample’s instance count. All samples used the same `:ableton-link` source epoch.

## Reproduce

Use Java 21, the Tolglow and Afterglow sources at the revisions above, and a resolved dependency classpath for those revisions. `lein classpath` in Tolglow with `AFTERGLOW_ROOT` pointing to the paired checkout produces the needed classpath. Pillow and the Open Sans and DejaVu Sans Mono fonts render the assets.

```bash
./replay.sh /path/to/tolglow /path/to/afterglow /path/to/classpath.txt
```

The runner writes `result.json`, `link-nudge-replay.png`, and `link-nudge-replay.gif` beside `replay.sh`. Set `AFTERGLOW_REPLAY_REVISION` to the full paired SHA if you use a source archive without Git metadata. The 6.55-second GIF shows each observed sample and then holds the summary still. Its frame delays are for readability.
