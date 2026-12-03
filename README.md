# Charted RGBW and world fallback sharing

This case uses the normal Tolglow compiler and show owner on a 100 × 100 grid of RGBW fixtures with dimmers. The upper half has warped, authored UV coordinates. The other half samples world x/y for its UVs. The same spatial expression appears in two RGB components and the white field. Blue and dimmer move with time and are constant across each frame. Each of the 10,000 tuples is distinct. The batch compiler passes the same packed XYZ and UV arrays to both evaluators.

The comparison uses the retained `afterglow.render.ir-reference` tree evaluator and the merged register evaluator. All 2.4 million raw float64 components match over 48 animated frames. The plan has 7 operations in the whole-field constant prefix, 18 additional hoisted operations, and 15 per-head operations. Only red and green are evaluated per head within the color field.

The two-worker production host matched the complete model, intents, sampled preview fields, and all 4,704 ArtDMX packets across 98 universes. All 48 packet frames differ from one another. The packet stream SHA-256 is `7117bd29c9744a5fd2ba6adc7b97ed71e72d6bb3801a10d4308adbc0859dc66a`. Packets were encoded in memory. The later master repeated both comparisons and produced the identical digest. [Later master capture log](latest-parity.log) · [Issue receipt](https://github.com/tolgraven/tolglow/issues/872#issuecomment-7378241185)

## Reproduction

```bash
./replay.sh /path/to/tolglow /path/to/afterglow
TOL872_TOLGLOW=b38656bd13cbd0aa459de6b3639fdcd0274a0fbd TOL872_PARITY_ONLY=true ./replay.sh /path/to/tolglow /path/to/afterglow
```

The first run pins Tolglow `ac469eb9dd39b554213f511a6b3659e406308f93` and its CI companion `baf6c3687ebb41400236971a99435c530fb2a937`. It uses Temurin `25.0.2+10`, two active processors and a shared four-CPU Linux host. The second command rechecks parity on the later Tolglow master with the same companion. For the same JVM settings as the recorded run, install Temurin 25.0.2+10 and Leiningen, then set `JAVA_TOOL_OPTIONS="-XX:ActiveProcessorCount=2 -Xmx1000m"`. The runner reads the commits from the two Git repositories and runs from scratch space; it can also use Naut’s host wrapper. For a fresh run, the default timing output is `charted-run.edn` in the invoking directory. The parity-only arm prints its result to standard output.

One JVM warms each plan for 180 evaluations, then runs three alternating pairs of 240 evaluations per arm. The wall time and evaluating thread’s allocated bytes use the existing compiled plan and already packed inputs. The table gives the median of each arm’s three percentile values.

| Evaluator | p50 ms | p95 ms | p99 ms | p50 allocated B/frame |
| --- | ---: | ---: | ---: | ---: |
| Unshared tree | 33.868 | 71.629 | 104.091 | 404,680 |
| Shared register | 3.537 | 15.776 | 27.666 | 412,440 |

The median paired p50 speedup was 9.26×, with per-pair speedups of 9.26×, 9.75×, and 8.21×. Allocation increased by 7,760 bytes per evaluation (1.92%). The result arrays themselves account for 400,000 bytes. These exploratory evaluator numbers exclude compilation, presentation, fixture conversion and packet encoding. [Raw timing and allocation samples](measurements.edn) · [Capture and profiler log](run.log)
