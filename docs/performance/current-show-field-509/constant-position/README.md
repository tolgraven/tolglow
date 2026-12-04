# Position validation in coordinate-free typed fields

Afterglow's batch evaluator fills coordinate-free outputs before entering the per-head loop. The loop also validates the caller’s positions, even if its program has no spatial instructions or stores. A flat array of malformed positions must still fail with the same target index. The test patch scans complete flat XYZ triples for finite values without copying them into the register array. Mixed spatial or UV plans and vector position input continue through the ordinary evaluator. [Candidate patch](validation-only.patch)

The paired correctness workload evaluates the published Showcase color expression at 32 beats with changing resolved level. It pairs single and multiple constant outputs, mixed ordinary color with position and UV outputs, vector coordinates and an empty selection. It recompiles the DMX patch after moving and readdressing the first fixture. The mixed field changes at the new position and the constant field retains its values while the packet moves to the new universe. The paired comparison checks field digests over raw float64 bits, ArtDMX digests over complete packet bytes and exception data for malformed XYZ/UV inputs. The renderer and encoder run entirely in process. [Recipe](compare.clj)

The stage timings use fresh Java processes in ordinary/candidate/candidate/ordinary order. Each arm warms all six workloads and records 11 windows for each. Counters cover only the typed numeric evaluator and its returned arrays. The untimed check covers frame composition and packet encoding. The actual Showcase color field has 126 targets. The 2,048- and 20,000-target controls measure scaling of the same kernel. [Runner](run.sh)

## Results

All four JVMs produced identical field and packet digests for 224 planned frames and 448 ArtDMX packets per arm. All five rejected XYZ/UV cases matched the expected exception type and target path. The repatch changed the mixed field and both packet digests. The timed arms also matched their output checksums.

OpenJDK 21.0.13 on the shared Linux host used one effective processor and a 768 MiB maximum heap. One-minute load at the arm boundaries ranged from 3.23 to 4.26. Numbers below are median thread CPU in microseconds per field, in ordinary/candidate/candidate/ordinary order. The raw receipts include wall time and allocation.

| Workload | Ordinary 1 | Candidate 1 | Candidate 2 | Ordinary 2 |
| --- | ---: | ---: | ---: | ---: |
| Showcase color, 126 heads | 15.96 | 37.10 | 14.78 | 36.72 |
| Multiple constant outputs, 126 heads | 20.04 | 39.35 | 30.88 | 39.15 |
| Multiple constant outputs, 2,048 heads | 241.34 | 150.78 | 83.49 | 268.83 |
| Multiple constant outputs, 20,000 heads | 777.57 | 745.50 | 558.99 | 558.52 |
| Mixed position, UV and constant fields, 126 heads | 54.06 | 64.71 | 29.04 | 86.73 |
| Mixed position, UV and constant fields, 2,048 heads | 306.51 | 384.01 | 346.99 | 363.53 |

For the actual Showcase color field the candidate saved 864 and 984 allocated bytes in the two mirrored comparisons. CPU timing moved in opposite directions. The 2,048-head constant plan cut median CPU by 90.56 and 185.34 µs in this run. At 20,000 heads, the second pair was effectively tied. The mixed control uses the ordinary traversal and also varied between arms. The useful measured result is allocation savings for the actual cue and stage CPU savings in the 2,048-head control on this host. Keep this patch in the evidence branch while show-level benefit is unproven. [Matched receipts and medians](receipts/summary.edn)
