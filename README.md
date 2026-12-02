# Scoped shutdown WebSocket trace · Tolglow #963

The PNG and GIF are diagrams of a controlled Java 21 run over real loopback WebSockets. The probe delayed the `:broken` sampler until the client received the first stale projection. Both test revisions received the same `:full` frame with `{:error :unavailable, :stale {:reason :late}}`.

The original test compared that frame to `{:value :broken}` and failed the assertion, then continued through the healthy scope and shutdown. The revised test acknowledged the stale frame, installed the subsequent `:patch`, and asserted its fresh `{:value :broken}`. Both tests read `{:value :healthy}`. Both sockets closed with code `1001` and reason `Studio stopped`, the clients map was empty, and each scope released exactly once. The `:broken` release threw, and the `:healthy` release returned in each run.

The GIF reveals the checkpoints over nine seconds. The animation timing is for reading. The [sanitized EDN trace](socket-trace.edn) includes the observed frame kinds, installed projection results, sent acknowledgements, release callback outcomes, and assertion values. It includes a metadata form followed by ordered event forms.

[Issue #963](https://github.com/tolgraven/tolglow/issues/963) · [Original test `e2fd3850`](https://github.com/tolgraven/tolglow/commit/e2fd3850167c3a1f65d58f094d48851a43c03103) · [Revised test `4295397d`](https://github.com/tolgraven/tolglow/commit/4295397d150caa7ed15189b88bb9b0178e08e7a7) · [Paired Afterglow `b80b3452`](https://github.com/tolgraven/afterglow/commit/b80b3452fd36fa34712bffc4abcf3521f6c6c5ee)

## Reproduce the trace

Use Java 21, Leiningen 2.13.1 or later, and Python 3 with Pillow and DejaVu Sans. Check out the revised Tolglow commit and paired Afterglow commit listed above. The probe runs the two actual test definitions against the same production sources. For a checkout with a prepared classpath, `TOLGLOW_CLASSPATH_FILE` can point to its classpath file.

```bash
media=/absolute/path/to/this/capture
export AFTERGLOW_ROOT=/absolute/path/to/afterglow
"$media/capture.sh" /absolute/path/to/tolglow
```

To regenerate just the images from the included trace, run `python3 "$media/render.py"`.

## Suggested image descriptions

- **PNG** — Controlled socket trace showing the original test failing on a stale full frame and the revised test acknowledging that frame and reading the fresh patch. Both runs close two sockets and release each scope once.
- **GIF** — Progressive diagram of the same captured frames, acknowledgements, release outcomes, socket closes, and test assertions.

## Two further socket retirement cases

At Tolglow `785b9a1aaf273659b72cdd8456354c7a1e00b007` with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`, both clients had to acknowledge the late full snapshot before the sampler could produce the fresh patch. The probes exercise disconnecting during lease retirement and sending an invalid control while subscribed. All 12 assertions passed. The full Java 21 namespace passed 38 tests with 353 assertions.

Use the classpath from `lein classpath` in the Tolglow checkout with the paired Afterglow sources configured. Run `clojure.main /path/to/retirements.clj` on that classpath. The probe uses the production WebSocket server over loopback. [Recorded counters](retirements.log)
