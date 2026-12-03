# Common state within one due launch batch

Each of the three fully prepared 64-launch bursts passed one shared cue, effect definition, transport, command time, source and launch options shape to Afterglow. Each command targeted one fixture. The prototype reused the validated immutable fields for a matching command while allocating its own instance ID, order, source, targets and gesture identity. It rechecked the actual launch arguments and current transport at admission. Its scratch overrides are confined to the replay.

The first version retained the last matching template. All 90 homogeneous replays matched the complete owner model and ordered receipts. The median saved allocation was 717.8 KiB. All 12 ArtDMX capture cells matched all 100 frame digests. Four consecutive parameter cohorts saved 713.0 KiB. Alternating or unique per-launch parameters produced no reuse and each added 91.9 KiB, so those results do not support applying that version across general bursts.

The narrower prototype activates only for multiple decisions at the due fire and drops its template for the rest of the batch at the first mismatch. This keeps the ordinary case's reuse and limits overhead when parameters vary. The pinned source and dependency setup are the same as the parent evidence.

| Input pattern | Reused launches out of 64 | Paired median allocation change | Paired CPU p50 / p95 |
| --- | ---: | ---: | ---: |
| Shared options | 63 | −723.4 KiB | −3.643 / +0.308 ms |
| Four consecutive parameter cohorts | 15 | −178.8 KiB | −0.436 / +3.082 ms |
| Alternating parameter values | 0 | +3.156 KiB | +0.444 / +7.641 ms |
| Unique parameter values | 0 | +3.156 KiB | +0.138 / +4.070 ms |

The 19 direct launch controls compare stock and scratch results for target validation, launch and cue parameters, changed definitions, timing, system envelopes, ID collisions, source and gesture handling. The real owner run of the first prototype is in `owner.edn.log`. All 16 measured bursts landed on their due frame. The loaded Linux host varied between 14.7 and 18.4 one-minute load, and frame compiles varied across arms. These data describe the Linux experiment. The quiet Naut target remains open.

Run `../replay.sh ... --reuse` from this directory for the narrower prototype, or pass `--reuse-unrestricted` for the first prototype, the parameter-mixing controls and the warmed owner test. The usage, source pins and Maven-cache setup are in the parent README.

All six narrower-prototype capture cells matched the same 100 ordered ArtDMX frame digests. Both fixture target forms used an inline control and the two prepared modes. Each prepared cell installed 128 launches and reused the common state 126 times, once for each launch after the first in each of two bursts. The aggregate digest matched `8bb30ba2bc66fe7ca5cc0dd8160df62473281202e2214d20b5fac46edb96ebd1`.
