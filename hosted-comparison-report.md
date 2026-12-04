# Same-host profile comparison

Status **complete**. Times are wall-clock seconds.

- Provisioning and cache restore took 28.1 s before dependency resolution.
- Elapsed through report generation was 1570.0 s.

| Arm | Tolglow | Afterglow | Report directory |
| --- | --- | --- | --- |
| candidate | `6e9e546ebf7a566b4313ffcfe19282df6d93c1b0` | `60eb97c55751eef2d6414aec282dda9fd2c318aa` | `.` |
| baseline | `6e9e546ebf7a566b4313ffcfe19282df6d93c1b0` | `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924` | `baseline` |
| candidate-repeat | `6e9e546ebf7a566b4313ffcfe19282df6d93c1b0` | `60eb97c55751eef2d6414aec282dda9fd2c318aa` | `candidate-repeat` |

| Dependency resolution | Candidate (s) | Baseline (s) |
| --- | ---: | ---: |
| default | 5.140 | 2.659 |
| benchmark | 2.925 | 2.582 |

| Workload report | Candidate (s) | Baseline (s) | Repeat (s) |
| --- | ---: | ---: | ---: |
| `report.edn` | 117.806 | 111.898 | 117.835 |
| `subscribers.edn` | 89.269 | 87.686 | 88.850 |
| `multirate-quality.edn` | 40.129 | 42.114 | 41.193 |
| `transient-scheduling.edn` | 26.896 | 28.115 | 27.112 |
| `compound-layers.edn` | 29.991 | 30.466 | 30.952 |
| `pixel-modifiers.edn` | 134.656 | 142.462 | 143.711 |
| `movers.edn` | 66.867 | 66.314 | 63.494 |

## Shared workload commands

- `./bin/profile-master --heads 100,1000,10000 --movers 0,8 --workers 1,2 --warmup 40 --samples 120 --output '{report}'`
- `./bin/profile-subscribers --heads 1000,10000 --clients 0,1,4 --movers 8 --workers 2 --warmup 40 --samples 120 --period-ms 25 --output '{report}'`
- `lein run -m tolglow.perf.multirate-quality '{report}' 1024 64 80 160 cpu`
- `lein run -m tolglow.perf.transient-scheduling '{report}'`
- `lein with-profile +benchmark run -m tolglow.perf.compound-layers`
- `lein with-profile +benchmark run -m tolglow.perf.pixel-modifiers 40 120`
- `./bin/profile-movers --heads 64,128 --workers 1,2 --warmup 40 --samples 120 --output '{report}'`
