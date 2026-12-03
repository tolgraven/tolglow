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

## Matched Naut screen

`../replay.sh /path/to/tolglow /path/to/afterglow --naut` runs the reference, guarded reuse, and reference arms in one warmed JVM. Each arm measures eight ordinary 64-cue bursts, two bursts with four consecutive parameter cohorts, and two bursts with unique parameters. Setup and output use an isolated temporary source archive and a capture sink. The run uses the repository's 25 ms logical tick fixture. Separate tests check all 60 ordered ArtDMX frames per scenario against the reference and verify template hits. It does not measure live 40 Hz publishing.

Use the stock 25.0.2 JDK and existing dependency cache on Naut. `TOLGLOW_918_JAVA` can select an existing JDK executable, and `TOLGLOW_918_MAVEN_CACHE` sets the cache location. Check the original [#918 quiet-host criterion](https://github.com/tolgraven/tolglow/issues/918) before interpreting wall time. This small screen and its raw per-burst observations are separate from the 20-burst absolute acceptance run. The same runner's `--naut-smoke` mode uses one measured burst per scenario and arm, yields at the logical tick boundary, and gives the background publication worker 120 ms of lead time for loaded Linux smoke checks.

The Linux smoke passed all nine measured due beats with zero extra frames and 960 installed preparations including warmup. Its six packet runs matched all 60 ordered frames within each scenario. The candidate reused 63, 15 and zero launches for the ordinary, mixed and unique scenarios, respectively. Raw smoke output is in `naut-linux-smoke.edn.log`.
