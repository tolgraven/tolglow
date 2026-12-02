# Planning calls during linked-knob playback

With paired Afterglow `b80b3452`, the recovered draft `b9afc52d` built 78 plans during one continuous move and 130 during a move interrupted by a second knob turn. The changed implementation at `bb577404` built one and two, respectively. All committed values in the instrumented run matched the uninstrumented control. These are counts of calls on the real show owner with a 120 BPM transport stepped at 20 ms intervals. No elapsed-time or physical-device performance measurement was taken.

After resolving the paired project with Leiningen, run the following from the Tolglow source checkout. Replace the evidence path with this directory. The candidate verifies the reduced counts. Omit the environment variable when running on the recovered baseline.

```sh
TOL937_EXPECT_CACHE=1 java -cp "$(lein classpath)" clojure.main /path/to/evidence/planning/verify-cache.clj
```

The two logs include owner ticks, the moving link edit, snapshot reads, the eight-beat rebase and the public import. Rebase kept the plan. Transit save omitted the derived segments, and import rebuilt one plan.
