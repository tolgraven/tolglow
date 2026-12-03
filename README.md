# Single-target launch comparison on Naut

The plots replay the measured four-JVM baseline, patch, patch, baseline sequence. Each JVM ran 20 measured 64-launch bursts with the stock mixed-rig background profile and an in-memory sink. The chart uses the recorded group estimates and labels 40 frames per arm in the pooled view.

Tolglow stayed at `470845aed17c04fb1a7251b0c61ca7153506e9f3` from #938. Afterglow stayed at `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` with the two-file #180 patch applied in the candidate JVMs. The merged combined pin `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9` contains those exact engine and engine test files. The benchmark used an Apple M4 Pro, Microsoft OpenJDK 25.0.2 with one effective processor and 2 GiB maximum heap, and a recorded macOS one-minute load of 3.99–4.83.

All 80 measured bursts landed on their scheduled beat. The quiet-host under-8 ms p50 acceptance remains open. [Full measured scope and values](https://github.com/tolgraven/tolglow/issues/940#issuecomment-7364201292)
