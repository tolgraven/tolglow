# Audio LFO kernel timing on Naut

This comparison uses synthetic mono PCM at 48 kHz in 480-frame blocks on Apple M4 Pro. No audio or hardware device was opened. See [the published recipe](https://github.com/tolgraven/tolglow/tree/1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5) and [the paired numerical verification](https://github.com/tolgraven/tolglow/pull/1120#issuecomment-7391006234).

Both phases use Tolglow `2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c`, the generation-preserving guard from `2950ad24ec00780a8f7cff36057b080910c923a8`, the YIN change from `8c2698200af525b07de84ae9cda92b42d3c83fb3`, and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The candidate adds the bounded-index change from `2233c5ed1eff43a9c3171c6e731373c757b4e3c5`.

- [Paced results](paced/paced.edn) report the maximum from handoff to completed shape with six LFOs. The eight measured trials at 70 and 180 BPM returned 24 shapes apiece. Status vectors match within each tempo. The target is 5.8 ms.
- [Capture results](capture/capture.edn) measure capture-thread CPU and elapsed time per block on the injected input path. Each measured cell processed 4,500 blocks as fast as the capture loop could read them. The 2 ms target applies to the CPU 99.9th percentile.
- [Summary](summary.edn) records each measured trial's result and target check. [Host load](host-load.csv) records the five-second load samples. Empty process fields indicate that no matching process appeared in the sampled top-process set.

Each phase used a separate Microsoft OpenJDK 25.0.2 process with two JVM-visible processors, a 768 MiB configured heap, ordinary tiering, the paired Leiningen 2.13.1 dependency set and the existing nice +10 wrapper. The raw output files begin with the wrapper's build-slot messages. The EDN records start at the header map. Log files record the process flags. The published load record omits process identifiers and unrelated process names.
