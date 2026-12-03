# Live writer receipt test evidence

The PNG and animated GIF are test reports rendered from the two recorded results.

| Run | Tolglow revision | Result |
| --- | --- | --- |
| Hosted JDK 25 pure suite | `b8588029476a32ac66b1a999a10ec6be1c7c15a5` | The owner concurrency test observed zero writer threads where it expected one. Its ordering assertion then called `<` with zero arguments. The lane exited 1. |
| Local JDK 21 focused run | `74bba6b51ec55206a66f54cb3c4fbd3c48dea639` | Twelve exact repeats of the concurrency test passed all 180 assertions. |
| Local JDK 21 namespace | `74bba6b51ec55206a66f54cb3c4fbd3c48dea639` | All 23 tests in `tolglow.integrations.live-devices-test` passed all 273 assertions. |

The local run archived the exact Tolglow revision and paired Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. Both local checks used the existing fake Live connection. The hosted and local results cover different test scopes and JDK versions. [Original hosted job](https://github.com/tolgraven/tolglow/actions/runs/47226100608/job/144680946695) · [Hosted log excerpts](hosted-failure.log) · [Pinned local log](jdk21-pinned.log)

![Side-by-side report of the JDK 25 failure and JDK 21 verification](live-writer-test-report.png)
