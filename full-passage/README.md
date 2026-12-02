# Full-concert signal replay difference

The Tolglow pure suite at `3f7f61eeef1c8d514840bb11d4f7184bfc70b2fe` used Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. One modified-concert test compared all 512 frames and reported a single difference at beat 66.75. The two same-track Push writes passed their receipt check earlier in the concert. The divergent parameter was the level of agent-launched `:verse-wash`, which the concert routes from the bass stem. At the next sampled frame, both levels were 0.18 again. This establishes the output difference. Its cause is still open.

`observed.edn` contains the compact diff extracted from the failed assertion. `decode-assertion.clj` takes the raw pure-suite log path and regenerates the diff. `reproduced.edn` summarizes the subsequent attempts.

The standalone replay at `3db0d8ba1faa77f3f7fbb4bf5413022713a25836` matched on its first attempt. On its second, the first differences occurred at beat 5.5, where the original showed the kick and snare instances and replay showed them one frame later. Both Push writes were accepted at beat 42.25, and the recording reported 530 frames with zero drops and no truncation.

The three instrumented reruns all matched every frame. They each delivered all 722 recorded rows, refused zero frames and left no writer errors. The recorded and replayed level ports were open at 0.18 at beat 66.75, and both onset gates were closed. The successful traces cannot establish a cause for either earlier difference.

Run `replay.clj` on Tolglow's application classpath with the paired Afterglow source. Pass an optional attempt count. The probe reconstructs the exact concert input, reports output differences alongside the replay's controller receipts, bass rows and delivery records, and exits 1 on the first attempt with a frame difference. The full concert can pass on a subsequent invocation.

Run `trace.clj` to include offered, folded and refused counts, recording truncation, replay completeness and the source/replay gate values around beat 66.75.

From a normal paired checkout, use `lein run -m clojure.main /path/to/trace.clj 3`. The retained offline invocation uses the same classpath and captured output.

```sh
bash /tmp/tol944-run-pure.sh /tmp/tol944-full-passage/trace.clj 3
```
