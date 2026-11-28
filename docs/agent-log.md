# Agent decision log

Status: implemented for the tool loop (#856, first slice). The Studio chat and
the proposer path do not write a log yet; see [Gaps](#gaps).

Every provider round of `tolglow.integrations.agent/run!` is one decision.
With the option `:on-decision`, `run!` hands the caller one portable map per
round after its tools ran. `tolglow.agent-log` turns that map into a bounded
record, and `tolglow.agent-log.writer` appends it to a JSON Lines file. Replay
feeds the logged reply back in place of the model.

The design is in the research report,
[interface.md, section 5](research/native-agent/interface.md#5-determinism-and-replay).
The implemented schema is
[`resources/schemas/agent-log-1.schema.json`](../resources/schemas/agent-log-1.schema.json).

## The record

`tolglow-agent-log/1` keeps the research schema's fields and adds `round`,
`session.run`, `session.conversation`, `request`, `omitted` and `redacted`.

| Field | Holds |
| --- | --- |
| `session` | Show, epoch and runtime from the host, plus the run and conversation. A command ID is `<run>/<tool call ID>` |
| `actor`, `policy` | The role and profile from the host. Backend and model come from the provider config |
| `observation` | The token, kind and digest of what the policy received. When no resolver supplies one (#923), the request messages count as the observation: their digest, with their blob as `snapshot_ref` |
| `request` | Digest of what was sent, the messages blob, and the digest of the declared tools. Replay must use the same tools |
| `output` | Blob of the raw streamed reply, byte for byte; blob of the parsed text and calls |
| `validation` | `accepted`, or `rejected` with per-call path errors (at most 16) |
| `commands` | Each call's command ID, tool, validity, argument digest and arguments. Arguments over 1 KiB go to a blob. Each dispatched call also has a bounded receipt (status, code, message, event IDs, due beats) with the digest of its full result. `redacted: true` marks arguments that needed redaction |
| `outcomes` | Outcomes known at once: invalid calls and owner refusals. Later scheduled-event fates are not joined yet |
| `clock` | Beat, frame and revision the round was requested on. `run!` calls `:decision-basis` before each round's request, so a later round records the show after the earlier rounds' commands. `basis` is `round` when the clock was taken that way (or for round 0), and `run` when only the host's pre-run context was available; replay refuses `run`. `latency_ms.policy` is the provider round; `latency_ms.admit` is validation and dispatch. Both are kept apart from frame timing |

Bounds: one JSON line is at most 64 KiB and one blob at most 4 MiB. A blob
over its bound is not written and is named in `omitted`. A record over the
line bound first moves every argument map to a blob, then every receipt
(keeping status, code, digest and the blob's `ref`). Only then is it refused,
never truncated: the hook counts it as `refused` on the writer and the run
goes on unchanged. Any other failure while building a record is counted the
same way. `validate-record` checks the schema
(through `validate-arguments`), the live and offline rule, and the size.

Digests use `afterglow.runtime.replay/digest` over JSON data, so key order and
keyword or string keys do not change them. Blob addresses are the SHA-256 of
the exact UTF-8 bytes.

## Private data

- `run!` replaces the provider credential in every whole string before the
  hook sees the decision, and marks the decision `:redacted?`. A streamed
  reply can split the credential across events, where no string holds it
  whole, so when the reply's assembled text or tool arguments contain it,
  `run!` drops the raw reply. Provider headers never reach the log. The raw
  reply is only captured when `:on-decision` is given.
- `scrub` replaces map entries with secret names (authorization, API keys,
  passwords, access tokens and similar) and secret-shaped text (provider key
  prefixes and bearer tokens, each starting at a word boundary, so a cue named
  `dusk-fade-to-blue-wash` is kept).
- The raw reply is never scrubbed in place. `decision-record` decodes it and
  leaves it out (`omitted: ["raw-redacted"]`) when the decoded text or tool
  arguments needed scrubbing, including a secret-named field split across
  argument fragments. The parsed reply blob keeps the scrubbed text and calls.
- A record with anything replaced has `redacted: true`. Replay refuses a
  record whose reply was left out (`:redacted-reply`) or any command to be
  sent with redacted arguments (`:redacted-arguments`): a replay never writes
  `[REDACTED]` into a show.
- The log stays local and keeps full fidelity apart from secrets: goal text,
  show names and the request messages are kept, as in a backup. Writing a log
  shares nothing. The training export (an explicit selection, with provenance
  and removal) is not built yet.

## The writer

`writer/open!` starts one daemon thread that drains a bounded queue (default
256 records). `writer/log!` uses `offer` and never blocks: when the queue is
full, the writer is closed or its thread has stopped, the record is dropped
and counted. Blobs are
written once to a temporary file, then moved atomically to
`blobs/sha256/<hex>` beside the log. Then the line is appended. Nothing runs
inside `swap!`. An append after a torn line starts on a fresh line, and
`read-records` skips a line that does not parse, listing it under `:torn` in
the result's metadata. `stats` reports accepted, written, dropped, refused
and failed counts. `close!` writes what is queued and waits for it.

```clojure
(require '[tolglow.agent-log :as log] '[tolglow.agent-log.writer :as writer])
(def w (writer/open! "target/agent-log/night-1.jsonl"))
(def context (log/model-context (:model @(:state rt)) {:runtime "studio-1"
                                                      :actor {:role "orchestrator" :profile "default"}}))
(agent/run! config credential messages agent/default-tools dispatch! emit!
            {:on-decision (log/decision-hook w context)
             :decision-basis #(log/model-context (:model @(:state rt)) {})})
(writer/close! w)
```

`model-context` takes show, epoch, beat, frame and revision from a committed
model. As `:decision-basis` it is read before each round's request; the
fixed context supplies the rest (runtime, actor, policy).

## Decision replay

`replay-decision` never calls a model. It decodes the logged raw reply with
`agent/decode-reply`, the decoder a live round uses, then validates each call
with `agent/call-problems`. The result is compared with the logged commands:
command ID, tool, validity and argument digest. Replay refuses, in this order:

| Code | When |
| --- | --- |
| `:invalid-record` | The record fails `validate-record` |
| `:epoch-mismatch` | The show is in another epoch |
| `:basis-missing` | The basis has no revision, or the record's clock is the run's rather than the round's |
| `:basis-mismatch` | The supplied revision, observation digest or token differs from the record |
| `:tools-mismatch` | The tool declarations differ from the logged digest |
| `:redacted-reply` | The reply needed redaction and was not kept |
| `:missing-reply` | The reply was left out, is missing, no longer matches its address, or was cut at the capture bound |
| `:reply-unreadable` | The reply does not decode |
| `:commands-differ` | The reply no longer yields the logged commands |
| `:redacted-arguments` | A command to be sent has redacted arguments |

`replay!` then sends each valid, first-time command through a dispatcher.
Each command keeps its logged command ID, run, conversation and
`:expected-epoch`, so the show owner refuses another epoch as well. A tool
the owner applies as a `:command` (launch, stop, parameter set, knob
candidate, schedule post and cancel) also carries `:expected-revision`.
`show/dispatch-tool!` passes it to the owner, which refuses the command as
`:stale-revision` if anything else committed since. The first command
expects the basis revision, and each later one the revision the previous
replayed command left. `replay!` stops at that refusal and returns
`:stale-revision`. Other tools (`publish_effect`, `put_cue`, `configure_auto`,
scene, budget and autopilot settings) are checked against the basis only,
before dispatch, so a commit between that check and their dispatch is not
caught. It returns the receipts and whether they match the logged ones, read
from their blobs when the record spilled them.

```clojure
(log/replay! (first (writer/read-records "target/agent-log/night-1.jsonl"))
             {:blob (writer/blob-loader "target/agent-log/night-1.jsonl")
              :basis (log/model-basis (:model @(:state rt)))}
             #(show/dispatch-tool! rt %1 %2 %3))
```

## REPL and Studio

The REPL owns the whole path today: `decision-hook`, the writer,
`read-records` and `replay!`. Studio has no log view. Its chat
(`agents/start-chat!`) does not pass `:on-decision` yet: where a show keeps
its logs, and how long, are operator decisions (D6 covers thumbnail
retention).

## Gaps

- Studio chat, background tool jobs and the proposer path (#917, #924) are
  not wired to a writer.
- Show replay byte for byte against a #670 take's `replay-signature` is not
  claimed. The test replays one decision onto a fresh owner and compares the
  receipts and the scheduled events.
- The full snapshot at least every 32 decisions needs the observation resolver
  (#923).
- Later outcomes from the schedule's `:recent` list, feedback, the look before
  and after, `window` and rankers are not written. Neither is the training
  export.
- A round cancelled during its tool calls, or failed by its provider stream,
  logs no decision.
- A decision whose reply needed redaction cannot be replayed.
