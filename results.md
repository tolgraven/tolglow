| Workload | Baseline bytes/tick | Candidate bytes/tick | Baseline CPU µs/tick | Candidate CPU µs/tick | Baseline wall µs/tick | Candidate wall µs/tick |
|---|---:|---:|---:|---:|---:|---:|
| stable | 5472 | 13996 | 5.368 | 9.005 | 7.152 | 24.124 |
| jittered | 5472 | 14152 | 4.358 | 9.384 | 6.124 | 19.165 |
| fractional-jitter | 5496 | 15085 | 4.806 | 9.368 | 9.969 | 15.385 |
| tempo-edits | 5474 | 10523 | 4.393 | 7.319 | 6.660 | 10.870 |

stable baseline thread CPU fork medians µs/tick 3.420, 5.524
stable candidate thread CPU fork medians µs/tick 9.619, 8.766
jittered baseline thread CPU fork medians µs/tick 3.114, 5.647
jittered candidate thread CPU fork medians µs/tick 9.124, 9.872
fractional-jitter baseline thread CPU fork medians µs/tick 3.677, 5.545
fractional-jitter candidate thread CPU fork medians µs/tick 7.900, 9.590
tempo-edits baseline thread CPU fork medians µs/tick 3.200, 5.560
tempo-edits candidate thread CPU fork medians µs/tick 6.027, 8.049

| Workload | Targets in beats | Expected logical ms | Baseline fired at ms | Candidate fired at ms | Universe packets, baseline / candidate |
|---|---|---|---|---|---|
| stable | [5 8 9] | [2500 4000 4500] | [2525 4025 4525] | [2500 4000 4500] | 0 / 0 |
| jittered | [5 8 9] | [2500 4000 4500] | [2503 4021 4503] | [2500 4000 4500] | 0 / 0 |
| tempo-stable | [5 8 9] | [2500 4300 4700] | [2525 4300 4700] | [2500 4300 4700] | 0 / 0 |
| tempo-jittered | [5 8 9] | [2500 4300 4700] | [2503 4300 4700] | [2500 4300 4700] | 0 / 0 |
| preceding-fractional-time | [5] | [3250] | [3275] | [3250] | 0 / 0 |
| preceding-fractional-time-no-edit | [16] | [8000] | [7999.999999999999] | [8000] | 0 / 0 |
