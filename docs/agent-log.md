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
| `commands` | Each call's command ID, tool, validity, dispatch status, argument digest and arguments. `dispatched: false` marks invalid calls, cached repeats and conflicting tool IDs. Non-object argument values and arguments over 1 KiB go to a blob. Each valid call can have a bounded receipt with the digest of its full result. `redacted: true` marks arguments that needed redaction |
| `outcomes` | Outcomes known at once: invalid calls and owner refusals. Later scheduled-event fates are not joined yet |
| `clock` | Beat, frame and revision the round was requested on. `run!` calls `:decision-basis` before each round's request, so a later round records the show after the earlier rounds' commands. `basis` is `round` only when that basis carried a revision, and `run` when only the host's fixed context was available, round 0 included; replay refuses `run`. `latency_ms.policy` is the provider round; `latency_ms.admit` is validation and dispatch. Both are kept apart from frame timing |

Each JSON line including its newline is limited to 64 KiB of UTF-8. Each
blob is limited to 4 MiB of UTF-8. `omitted` names dropped blobs, including
`arguments` and `receipts` for those spills. A round with more than 128 calls
records its first 128 commands and marks `omitted` with `commands`. A record
over the line bound first moves every argument map to a blob, then every receipt
(keeping status, code, digest and the blob's `ref`). Only then is it refused,
never truncated: the hook counts it as `refused` on the writer and the run
goes on unchanged. Any other failure while building a record is counted the
same way. `validate-record` checks the schema
(through `validate-arguments`), the live and offline rule, and the size.

Digests use `afterglow.runtime.replay/digest` over JSON data, so key order and
keyword or string keys do not change them. Blob addresses are the SHA-256 of
the exact UTF-8 bytes.

## Private data

- `run!` replaces the provider credential in every whole string and keyword,
  map keys included, before the hook sees the decision, and marks the
  decision `:redacted?`. A streamed reply can split the credential across
  events. `agent/reply-channels` keeps choices, tool calls and content blocks
  separate as it joins fragments by JSON field and stream index. This includes
  thinking and reasoning deltas the decoder ignores. `run!` drops the raw
  reply when the credential appears in a channel value, a decoded JSON key
  or a decoded tool argument. This covers JSON-escaped keys in provider
  metadata. Provider request headers stay at the transport boundary. Raw
  capture requires `:on-decision` and keeps only complete replies within the
  capture limit.
- `scrub` replaces map entries whose key names a secret (any key ending in
  api key, secret, secret key, secret access key, password, auth, access or
  session token, private key, credential or authorization), and
  secret-shaped text in strings and keywords, including map keys. It recognizes provider key prefixes (an
  underscore may precede one, a letter may not, so a cue named
  `dusk-fade-to-blue-wash` is kept), bearer tokens (URL-encoded too), JSON
  fields with secret names (escaped quotes included, plain or nested in
  another JSON string), query and form parameters, and Authorization headers.
  The log also scrubs validation messages and paths, projected receipt values
  and rejection reasons.
- The raw reply is never scrubbed in place. `decision-record` leaves it out
  (`omitted: ["raw-redacted"]`) when any of its channels, or its decoded text
  or tool arguments, needed scrubbing. This includes secret-named scalar
  fields in provider metadata and secret fields split across argument fragments.
  The parsed reply blob keeps the scrubbed text and calls.
- A record with anything replaced has `redacted: true`. Replay refuses a
  record whose reply was left out (`:redacted-reply`) or any command to be
  sent with redacted arguments (`:redacted-arguments`): a replay never writes
  `[REDACTED]` into a show.
- The local log stores goal text, show names and request messages within
  these limits. Training export would share an explicit selection with
  provenance and removal controls.

## The writer

`writer/open!` starts one daemon thread that drains a bounded queue (default
256 records). `writer/log!` uses `offer` to hand off a record without waiting
on storage. The default UTF-8 budget is 64 MiB across queued and in-flight
records and blobs. The writer drops and counts records that exceed either
limit or arrive after closure. Admission and closure share a lock. The worker
drains every admitted record before it exits. Blobs are
written once to a temporary file, then moved atomically to
`blobs/sha256/<hex>` beside the log. Then the line is appended. Nothing runs
inside `swap!`. An append after a torn line starts on a fresh line, and
`read-records` skips a line that does not parse, listing it under `:torn` in
the result's metadata. `stats` reports accepted, written, dropped, refused
and failed counts. `close!` waits up to its timeout. If it returns
`:drained? false` while storage is stalled, the worker finishes draining
and exits when storage resumes.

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
| `:offline` | The record describes an offline decision |
| `:show-mismatch` | The destination show identity differs from the recorded show |
| `:epoch-mismatch` | The show is in another epoch |
| `:basis-missing` | The basis has no revision, or the record's clock is the run's rather than the round's |
| `:basis-mismatch` | The supplied revision, observation digest or token differs from the record |
| `:tools-mismatch` | The tool declarations differ from the logged digest |
| `:redacted-reply` | The reply needed redaction and was not kept |
| `:missing-reply` | The reply was left out, is missing, no longer matches its address, or was cut at the capture bound |
| `:reply-unreadable` | The reply does not decode |
| `:commands-differ` | The reply no longer yields the logged commands, or a dispatch status conflicts with the logged validation or receipt |
| `:redacted-arguments` | A command to be sent has redacted arguments |

`model-basis` supplies the destination show ID, epoch and revision. Explicit
epoch/revision-only bases remain supported for callers that manage show
identity themselves. `replay!` sends each command dispatched by the live
round with its logged command ID, run, conversation and `:expected-epoch`,
plus the destination `:show-id` when supplied. A schema-valid call rejected
for reusing a tool ID with changed arguments stays out of dispatch. For old
records without a dispatch flag, the exact `tool-id-conflict` receipt digest
identifies that refusal, including when its receipt was spilled to a blob.

Before the first dispatch, `replay!` verifies each spilled receipt against
its content address and summary. A missing or corrupt receipt blob returns
`:invalid-receipt-blob` with the command ID.

The revision is guarded from the basis on:

- A tool the owner applies as a `:command` (launch, stop, parameter set,
  knob candidate including Room auditions, schedule post and cancel) carries
  `:expected-revision`.
  `show/dispatch-tool!` passes it to the owner, which refuses atomically as
  `:stale-revision` if anything else committed since.
- An accepted command moves the expected revision to its receipt's
  revision; a refused one leaves it (the owner reports it unchanged); a
  read-only tool (`inspect_show`, `inspect_schedule`, `inspect_lighting`,
  `inspect_connections`, `preview_look`) carries it unchanged.
- Replay stops with `:stale-revision` when the owner refuses the revision or
  a receipt reports a revision other than the expected one, and with
  `:revision-unknown` when a mutating command leaves no revision while
  commands remain.
- Mutating tools the owner cannot guard (`publish_effect`, `put_cue`,
  `configure_auto`, `configure_connections`, scene, energy scene, budget and
  autopilot settings) are refused before anything is sent
  (`:unguarded-tools`) unless the caller passes `:allow-unguarded? true`.
  That option permits sending those operations without an atomic revision
  check.

It returns the actual receipts and compares their bounded fields with the
verified projections. Each projection
also carries the digest of the full result.

```clojure
(log/replay! (first (writer/read-records "target/agent-log/night-1.jsonl"))
             {:blob (writer/blob-loader "target/agent-log/night-1.jsonl")
              :basis (log/model-basis (:model @(:state rt)))
              :allow-unguarded? false}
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
- A decision whose reply needed redaction cannot be replayed. Innocent text
  that looks like a key (`sk-fade-…`, "flag bearer spotlight") is scrubbed
  too, which only costs that decision its replay.
- Replaying a decision with unguarded tools needs the explicit opt-in.
