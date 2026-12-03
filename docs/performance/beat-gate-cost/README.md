# Matched measurements for two-beat effect-field reuse

This development benchmark extends the [original field replay](../beat-gate-replay/README.md). It uses the same structurally verified gate, fixture builder and typed hosts. It scales the capture to 2,048 RGBW pixels in 16 universes. The same show model and authored input enter both arms. The cached arm prepares two read-only field outcomes. The ordinary typed arm uses the existing pure binder with its normal clock-dependent inputs.

## Fixed time

The original 66-tick script runs once in each arm to warm the JVM, then in ordinary/cached/cached/ordinary order in the same JVM. Direct and authored forecast have their own run sequences. The script changes level, tempo, current phase, master, blackout, rig position and universe, and stops, resumes, restarts and releases the show. Each measured arm is checked against ordinary typed output for complete model, ordered intents, command receipts, sample previews and exact ArtDMX bytes. The raw backward Link beat was refused by the original baseline. The fixed script uses a supported forward jump and a separate epoch restart.

The field-group interval starts at the call to select or produce the typed field and ends when that evaluator returns it. Numeric build is the nested batch evaluator interval on a cache miss. Their totals overlap. CPU and allocation use the executing thread's counters. The owner-tick CPU and allocation counters cover the owner thread only. The owner wall clock includes its wait for the single effect worker and its synchronous in-memory send. The separate per-field counters run on the thread that evaluates the field. The tick includes the overhead of those meters. Timestamped parity checks and packet-digest construction run outside the timed intervals. No weighted spatial volumes are configured. Read stage and whole-tick figures separately.

## Paced time

Each workload launches the same cue in the model before `show/start!`. Direct sampling and ordinary authored 0.75-beat forecasting remain separate. At 40 Hz each arm warms for 160 nominal slots and measures the following 240. The real producer and publisher own their respective schedule. No field-level meter runs during cadence capture. The sink encodes ArtDMX in memory and retains the bytes and callback time. Render time stops at the producer's ready timestamp. The CPU and allocation counters cover the entire measured process window, including the in-memory capture and observers.

After all four arms finish, the ordinary typed host replays each arm's actual producer times, in order. Each paced receipt is checked byte for byte against its ordinary typed source at the original logical show time. Idle output is checked against the ordinary unlaunched show. This allows scheduling to change which source reaches a slot while keeping the byte comparison exact for all sources actually sent. The digest covers the observed sequence of packets and may differ across paced arms when the source histories differ.

The report includes nominal slots, completed and on-time renders, current, held and other sends, and packet and send receipt counts per measured window and for the full checked capture. The scheduler and replay use the same synthetic effect, patch and capture boundary. They omit network output, physical devices, subscribers, Studio and weighted spatial work. This is a complete scheduled owner cycle for the gate workload. It is a one-effect benchmark.

## Reproduce

Check out the source of this recipe and Afterglow `a1f0a2951eb94ca6419162c439d09838dc0d5811` in adjacent detached checkouts. Use a verified JDK and Leiningen. Commands run in sequence from the Tolglow checkout. On the physical Mac, use the existing `tolgraven-cpu run --mode host` wrapper for each JVM and keep other benchmark and device traffic out of the capture window. Record the actual CPU wrapper, JVM, heap, host load and concurrency.

```sh
export AFTERGLOW_ROOT=../afterglow
capture_root=$(mktemp -d "${TMPDIR:-/tmp}/beat-gate-cost.XXXXXXXX")
for mode in fixed paced-direct paced-forecast; do
  tolgraven-cpu run --mode host -- lein with-profile +benchmark run \
    -m tolglow.perf.beat-gate-cost "$mode" "$capture_root/$mode.edn" 2048 160 240 \
    > "$capture_root/$mode.log" 2>&1
done
```

Keep each raw EDN and report its SHA-256 alongside the two Git revisions. Retain any failure and its workload. A field or cadence gain requires consistent improvements across the two mirrored arm pairs. A successful byte match by itself qualifies correctness for the workload.
