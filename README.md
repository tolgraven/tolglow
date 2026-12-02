# Studio sampler allocation assertion from #984

The Java 21 pure job for #984 reported seven allocated sampler workers at an assertion that expected at most six. #984 changes one JavaScript browser harness. [Hosted job](https://github.com/tolgraven/tolglow/actions/runs/46969325383/job/143779466529)

## Original test

On `f25771870d1f7b15a4ad1bef4349611427140e2f`, with paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` and Java 21.0.13/Clojure 1.12.7, 1 of 48 executions of the original test failed its live-worker assertion. At that sample the executor reported five active, seven allocated, and a maximum of eight. Its remaining assertions passed. Seven neighboring sampler and retirement tests passed 56 assertions. [Full original probe log](probe.log)

The executor retains idle workers for a second. It publishes a completed result before the worker returns to its synchronous handoff queue. The controlled probe paused completion of a prior worker after its result was visible. The next timeline sample remained fresh and the executor reported six active and seven allocated, with four stuck surface calls. After all gates were released, the open store reached zero active and allocated workers. Closing it then terminated the executor. This demonstrates a worker-count measurement race in the tested workload.

## Reproduce

Check out the named Tolglow revision and the paired Afterglow revision. The harness takes the JVM dependencies from the app's Leiningen classpath. These runs use local in-memory surfaces and loopback-only Jetty for the neighboring stream tests.

```sh
export AFTERGLOW_ROOT=/absolute/path/to/the/paired/afterglow
java -XX:ActiveProcessorCount=2 -Djava.awt.headless=true -cp "$(lein classpath)" \
  clojure.main /absolute/path/to/probe.clj
```

The candidate harness uses the same command with `candidate-probe.clj` and the candidate revision. The one-second idle expiry is exercised in the standalone diagnostic. The ordinary regression waits only for workers to exit after close. [Original probe](probe.clj) · [Candidate probe](candidate-probe.clj)

## Candidate

On `3b333632d21a620e7f5cba67a533dd4435716e83`, the changed regression passed 48 runs and 480 assertions. The seven neighbors passed their 56 assertions again. All 48 natural candidate snapshots had six allocated workers. The separate controlled run still reached seven allocated, served the fresh timeline sample, and retired all workers.

Three isolated policy changes exercised the new assertions. A five-worker surface cap resulted in five actual stuck calls and only one busy refusal. A nine-worker global limit failed the budget check. Removing grouping resulted in two overlapping pad calls. Each policy change was scoped to the probe and produced an intentional red result. [Candidate and mutation log](candidate.log)
