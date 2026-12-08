# Agent observation

A show-control agent reads the show as `tolglow-agent-obs/1`: one JSON
document projected from the latest committed show state, first as a snapshot
and then as deltas against the token the agent last applied. The design and
its reasoning are in the [interface research](research/native-agent/interface.md)
(section 1) for [#821](https://github.com/tolgraven/tolglow/issues/821). This
page describes what [#849](https://github.com/tolgraven/tolglow/issues/849)
implements.

- Code: [`tolglow.agent-observation`](../src/tolglow/agent_observation.clj)
- Schema: [`resources/agent/observation.schema.json`](../resources/agent/observation.schema.json),
  the one copy, next to the agent wire schemas; the research links to it and
  a test validates the research examples against it
- Tests: [`agent_observation_test.clj`](../test/tolglow/agent_observation_test.clj)
- Measurement: [`tolglow.perf.agent-observation`](../dev/tolglow/perf/agent_observation.clj)

## Reading it

From the REPL, on a running show:

```clojure
(require '[tolglow.show :as show])

(def snap (show/agent-observation runtime {:profile :compact :session "planner"}))
(get snap "kind")                      ; => "snapshot"

;; After applying snap, ask for what changed since:
(def delta (show/agent-observation runtime {:profile :compact :session "planner"
                                            :base (get snap "token")}))
(get delta "changes")                  ; => [["set" ["clock" "beat"] 20] ...]

;; Continue the rig table at the next offset from that same observation.
(show/agent-observation-page runtime ["rig" "fixtures"]
  {:offset 25 :limit 25 :profile :compact :session "planner" :base (get snap "token")})
```

Over HTTP, from the Studio server of the same show (read-only, `GET`):

```
/api/agent/observation?session=planner&profile=compact
/api/agent/observation?session=planner&profile=compact&base=o-8fcd98e1c53c3ae5
/api/agent/observation?session=planner&profile=compact&have=sha256:4e4857325ebe6a67,sha256:f85bd19d032930ee
/api/agent/observation/page?path=rig.fixtures&offset=25&limit=25&session=planner&profile=compact&base=o-8fcd98e1c53c3ae5
```

Both return the same projection of the same committed state, through the same
token store: the HTTP body is the canonical wire JSON of what
`show/agent-observation` returns, and a session started at the REPL continues
over HTTP.

In Studio, **Debug → Agent observation** reads snapshots and deltas from
these endpoints on demand. The view shows its session ID and the wire token,
digest, and wake reasons for each read. See the
[Studio Debug guide](studio-debug.md#agent-observation).

## WebSocket transport

Studio's same-origin WebSocket delivers the same JSON envelopes as the HTTP
endpoint. Use the same session name and profile across Studio and the REPL.

```text
/api/agent/observation/stream?session=planner&profile=compact
/api/agent/observation/stream?session=planner&profile=compact&base=o-8fcd98e1c53c3ae5
```

Opening with no base starts a snapshot. Supply an applied token to continue
reading from it. The server falls back to a snapshot for an expired token
or a different profile, show or epoch. After applying each envelope, send
`{"op":"ack","token":"…"}` with that envelope's token. Each socket has one
outstanding envelope. An ACK after a wake advances from its applied token
to the latest committed frame without replaying the intervening frames.

The worker projects on bar boundaries and committed wakes for transport,
rig, catalog, goals, running cues, schedule structure, master, blackout,
performer holds, audio sections and flash guard transitions. Ordinary ramp
progress rides the musical grid. Close the socket to release its lease on
pause, leaving the view or changing profile. With no leases, frame commits
leave the observation worker idle. Manual HTTP reads remain available for a
fixed capture.

## Sessions and bases

Each consumer names a `session` (a short identifier). A reader without one
gets snapshots, nothing is kept for it, and a `base` without a session is
refused, so sessionless pollers never share or evict anyone's bases.
The runtime keeps each session's last four observations per profile, and a
base the consumer cites is refreshed, so it stays held however often other
sessions read. At most 64 sessions are kept, least recently used first out.
There is no consumer queue: a delta always describes the newest committed
state, however long the consumer took.

A base unknown to that session and profile (never seen or evicted), another
show or epoch, a delta over the profile's token cap or more than 4,096 changes
yields a snapshot.

## Envelope

```json
{"schema": "tolglow-agent-obs/1", "kind": "delta", "profile": "compact",
 "token": "o-3bbf304bb68eaac8", "base": "o-8fcd98e1c53c3ae5",
 "digest": "sha256:1ea2eef328aa6d69",
 "id": {"runtime": "…", "show": "gig-2023", "epoch": 0, "rev": 28, "frame": 81, "gen": 0},
 "blocks": {"rig": "sha256:4e48…", "catalog": "sha256:f85b…", "goals": "sha256:4f53…"},
 "wake": ["grid:bar", "run"],
 "changes": [["set", ["clock", "beat"], 20],
             ["set", ["run", "rows", "0:22", 9, "level"], 0.45],
             ["remove", ["run", "rows", "0:19"]]]}
```

- `token` names this observation; an action cites it as its basis. `base` is
  the token the delta applies to.
- `digest` covers the observed state (block digests and the dynamic
  sections), not the envelope. The same take replayed, or run with one or two
  effect workers, gives the same digest at every frame.
- `id` is the show identity, the committed frame number and the transport
  generation.
- `blocks` gives the digest of each slow section. With `have`, a snapshot
  sends a held block as its digest alone.
- `wake` says why this observation differs from its base: `grid:bar`,
  `grid:phrase`, `block:rig`, `block:catalog`, `block:goals`, `run` (a launch
  or an end), `sched` or `human`. A snapshot names `start`, `resync`,
  `epoch` or `overflow`. The schema also reserves `event:<type>`, `budget` and
  `reply` for push cadence, which is not implemented.

Deltas use `set` and `remove` with a path of keys and indices, as the
[state stream](state-stream.md) does. Map entries and table cells are
addressed one by one. A numeric vector (a colour, a position) and a row or
array whose length changed are replaced whole, so a consumed schedule event
costs one operation. A changed inline slow block is replaced whole. If a
compact rig goes to digest-only, the delta removes its former inline value.

### Canonical JSON and digests

A digest is `sha256:` and the first 16 hex digits of the SHA-256 of the
value's canonical JSON:

- object keys sorted by UTF-16 code units at every level; two keys with the
  same text (a keyword and a string) are refused, never merged;
- numbers rounded to at most six decimals and written without exponent or
  trailing zeros, as ECMAScript's `Number#toString` writes them (and so
  RFC 8785): `2.0` is `2`, `0.0001` is `0.0001`, `-0.0` is `0`; non-finite
  values and magnitudes of 1e21 or more are `null`;
- no whitespace, strings escaped as JSON requires.

A consumer in another language reproduces it with `JSON.stringify` of a
key-sorted value (or any RFC 8785 implementation), since every number the
projection writes is already in that form. `content-digest` does the same on
the JVM.

## Sections

Sections run from least to most volatile, so a prompt or KV cache keeps its
prefix. Tables are `{legend, rows}` with rows keyed by the show's own IDs.

| Section | Content |
| --- | --- |
| `rig` | Raw metres (`pos`, scene contract axes) and normalised `npos` (-1…1 over the rig's bounding box), fixture types with kind, capabilities, beam angle and watts, patch groups and declared roles with normalised centroid and extent, counts by kind, density, room size and the rig descriptor `sig` |
| `catalog` | Effects as `[ver, cats, params]` with each parameter `[type, default, bounds, unit, recommended]`, and cues as `[effect, prio, params]`. Scene-owner, show-control and code-cue entries are left out |
| `goals` | Operator goals from #857, in `order` with `by`. This is an ordered array when it fits, or a marked first page when it exceeds the section budget |
| `clock` | Beat, zero-based position, bpm, meter, playing, source, the next bar and phrase lines, the tempo map (one open segment) |
| `run` | Running instances: cue, effect, version, phase, priority, opacity, start and end beat, owner, parameter values, and `operator` (true for a scene-owner, show-control or code-cue instance, which stays with the operator) |
| `sched` | Upcoming events `[due_beat, id, op, owner]` in due order, ramps `[id, dest, progress, value, to, end_beat, owner, end_ms]`, the last eight outcomes `[id, status, reason]` with a fourth `code` when both a reason and a code are available |
| `audio` | `ok: false` without fresh analysis (older than two seconds); otherwise energy, RMS, relative energy, bands, breakdown and class with their age in beats |
| `look` | L0 meters and L1 group rows, below |
| `budgets` | Frame deadline, instance count, schedule capacity, scheduled agent launch limit, lighting budget when set, and the scheduled launch forecast in `compact` and `full` |
| `humans` | Master (0…1), blackout and [active performer holds](#performer-holds) |
| `feedback` | This session's recent outcomes, newest last (at most 8, the newest that fit the budget): `event`, `status`, `reason`, `at_beat`, and `decision` when an agent decision posted the event (#853). `decision` names the posting decision even when a later one moved or cancelled it. Other sessions' outcomes are not listed |
| `signals`, `agents` | Present and empty |

`owner` is the adapter that launched or posted something (`push`, `studio`,
`agent`, `auto`, …). A source whose session is the consumer's own `session`
reads `agent:self`. Another agent session reads `agent:` and an opaque alias
such as `agent:a3f9c1d`: `a` and six hex digits of the SHA-256 of the
runtime store's random salt and that session's ID. Agents can tell each
other's work apart, the alias is stable while the runtime runs and differs
in another runtime, and it cannot be turned back into the conversation ID.
Human surfaces are named by adapter only. No session or conversation ID is
projected.

Units follow research decision D7 (an engineering default): a parameter's
`unit` is its declared `:unit` when the schema has one, `rgb` for colours and
gradients, `norm` for a number that drives a 0…1 output attribute directly,
`m` for a vector that drives aim, otherwise `null`. Nothing here writes or
validates `:unit`.

Quantisation: normalised values and beats to three decimals, metres and
colours to two.

### Performer holds

`humans.holds` lists the active holds from the same committed show state as
`(:holds (show/schedule runtime))` and Studio's **Held from agents** list.
Rows are ordered by `dest`, then `target` and `instance` when needed.
A parameter uses `<instance>/<param>`, instance opacity uses
`<instance>/opacity`, and a show variable uses `var/<variable>`. Each part
uses the observation's wire ID. `target` distinguishes a parameter named
`opacity` from instance opacity, and an instance named `var` from a show
variable. For a parameter, read the instance ID before the first `/`, or
from `instance` if the ID itself contains `/`.

`by` names the source adapter, such as `push-3` or `studio`, and defaults
to `unknown`. `since_beat` is the touch beat. For an open gesture,
`released_beat` and `until_beat` are absent. When a release is known, they
give its beat and the beat at which the grace ends. A backwards seek or loop
can put a touch or release anchor before beat zero. Hold beats use the
canonical JSON precision of up to six decimals. The show owner checks holds
at full beat precision. [Performer holds in the scheduler](scheduler.md#performer-holds-and-the-order-of-writes-on-one-line)

Touch, release, expiry and clear change `humans.holds` and can wake a live
reader with `human`. When the array is paged, `humans.more` is `true`,
`holds_total` counts every active hold, and `holds_source` digests the full
ordered array. A change to a hold outside the inline slice still changes
the digest. An empty slice with `more: true` can be continued from offset 0.

Pass the same session, profile and base token to read from the end of the
inline slice. The page carries hold objects in `rows` with an empty `legend`
and accepts a `limit` from 1 to 256.

```clojure
(def snap (show/agent-observation runtime {:profile :compact :session "planner"}))
(show/agent-observation-page runtime ["humans" "holds"]
  {:offset (count (get-in snap ["humans" "holds"])) :limit 32
   :profile :compact :session "planner" :base (get snap "token")})
```

Use `path=humans.holds` at `/api/agent/observation/page` for the same read
over HTTP. A page can continue on a later frame in the same show epoch when
the full hold array matches the base. If the holds change, read a fresh
observation before appending rows.

### Rig roles and descriptor

The rig and its group geometry use the same normalised coordinates as
[fixture roles and retargeting](fixture-roles.md). The fixture rows list
patch groups and declared role groups together. On a rig with declared
roles, the groups legend appends a boolean `role` column. A true row is
usable as an ordinary group selector. An ordinal declaration such as
`front.wash.1` also supplies its base role when the rig has no explicit
base declaration. Proposed roles appear in the role authoring workflow.

Observation `rig.sig.v` 2 carries the 16 fields of canonical
[`reference/signature` v1](fixture-roles.md#reference-rigs-and-rigsig) in `x`,
rounded to three decimals. `class` gives the nearest canonical rig class,
calculated before rounding. An observation with `sig.v` 1 uses the earlier
15-field vector. Compare descriptors using their version's field order.
For a paged rig, read the descriptor at page path `rig` and role membership
at `rig.fixtures` and `rig.groups`.

### Look

Version 3 of the look reads the complete committed DMX packet using the
calibrated fixture meter. A closed shutter contributes zero visible light.
The meter applies each emitter's response and any shared dimmer channel.
Only visible light sources contribute to these counts. The observation and
`(show/look runtime)` use the same projection on the reader's thread.
If the frame owner reports an error, the look carries `status: unavailable`
and empty meters and rows until a successful frame.

- **L0 meters** include `lit`, the share of visible heads delivering more than
  1/255 of their own capacity, and `level`, the mean of their local brightness.
  `global_level` averages the same delivered outputs against the brightest
  full-white source in the rig. A weaker head can reach local level 1.0 while
  its global level remains lower. `brightness` weights each source by its
  full-white capacity, as the stage meter does.
- **Stage activity** supplies `brightness`, `coverage`, `flashing`,
  `movement`, `strobe` and `activity` when the lighting activity meter runs
  (`:settings :lighting-activity :enabled?`). The committed budget supplies
  `budget_use_w`, `budget_limit_w` and `budget_active` when enabled.
- **L1 groups** give `n`, `lit`, `level`, `rgb`, `aim`, `spread`, `zoom`,
  `strobe`, `motion` and `global_level` per patched group. `rgb` gives the colour of the
  summed visible output from lit heads and scales the largest component to
  1.0. `aim` averages calibrated world-space beam directions of lit moving
  heads. `spread` is one minus the length of that mean direction.
  `zoom` and `strobe` use the decoded 0–1 channel controls.
  `motion` uses the stage activity meter, when enabled. Spatial rows average
  the measured movement with the same fixture-capacity weights as patched groups.
- **Spatial fallback** applies when the rig has no patched groups. The look
  splits visible fixtures at their lateral midpoint in X and by height in Y.
  Height bands start at the lowest visible fixture and span at least 0.5 m,
  widening as needed to fit seven bands. IDs such as `spatial-left-1` count
  bands from the bottom. A fixture on the midpoint belongs to the right side.
  Fixtures with omitted positions share `spatial-unpositioned`. The bounds use
  only authored positions, including an explicitly patched origin. The look
  shows only occupied buckets, up to fifteen, and keeps their
  membership fixed until the rig changes. These IDs describe the look.
- **L5 fixtures** (`full` only) gives paged `[level, rgb, strobe]` rows per
  lit head.

Strobe rates in Hz, palette, luminance and rhythm
statistics (L2), and coverage maps (L3) remain open under
[#850](https://github.com/tolgraven/tolglow/issues/850).

### Candidate look

Call `show/hypothetical-look` with the registered cue launches and tick offsets
for the [owner-backed forecast](headless-modules.md). The copied launch starts
at the committed clock. With no offsets it measures that instant. With offsets
it measures the final supplied tick. Include intermediate ticks for stateful
effects whose output depends on the evaluation cadence.

The Studio HTTP preview and the `preview_look` agent tool accept one cue with
optional launch parameter overrides and up to 16 offsets. For example, POST
this JSON to `/api/agent/observation/preview`.

```json
{"cue-id":"ember","params":{"level":0.6},"offsets":[{"bars":1}]}
```

The response schema is `tolglow-look-preview/1`. Its `id` identifies the
captured committed frame and `v` is the look layer version. With status `ok`,
`baseline` and `candidate` use the same compact look fields, rig plan and
captured frame number. Both measure the packet through the calibrated fixture
meter. They omit temporal activity and budget reports. Group motion is null.
The candidate uses the raw copied forecast. Live output shaping, guard and
budget policies may change the eventual delivered packet.

`changes` uses the observation's set/remove paths rooted at `look`. Apply it
to `{"look": baseline}` to get `{"look": candidate}`. If the changes exceed
the observation operation cap, a single set replaces `look`. An unavailable
preview returns the capture identity, look version and refusal `reason`.
Examples include a missing owner render, a failed effect, unsupported
captured input and a future offset while transport is stopped.
If the complete preview exceeds 128 KiB as canonical UTF-8 JSON, the
response reports `look-preview-too-large`.
Rendered views are tracked under [#851](https://github.com/tolgraven/tolglow/issues/851).

## IDs in the observation and in commands

An ID that is a short identifier is sent as it is. Any other ID (one with a
space or a non-ASCII letter, such as a cue `Röd tvätt`, an event
`phrase 3 drop`, or one longer than 64 characters) is sent as `~` and twelve
hex digits of its digest. Within each kind of ID (cues, effects, running
instances, fixtures, groups, events, and the parameters of one definition or
instance), when two IDs would share a wire ID (a keyword `:a` and a string
`"a"`, say), both are sent as `~` and the digest of their type and name
(`tagged-id`, through `wire-names`). No plain name is ever shown for one of
several IDs, and the observation no longer fails on such a pair. A tagged ID
stays valid after its twin is removed.

An agent names what it saw. `show/dispatch-tool!`, the agent and REPL tool
boundary, checks the show and `:expected-epoch` before resolving the references
each tool declares in the normalised arguments
(`agent-observation/tool-references`) against the latest committed show,
inverting exactly the naming above. Only declared paths are read: a cue,
effect, instance, event, fixture or group ID; an event's `select.ids`; a
`param`; the keys of a parameter map (`launch.params`, a cue's `params`, a
lighting scene's `params`); and `scope.cue-ids` in an auto configuration or
one of its sections, including scheduled configurations. A
`~` digest resolves to the ID it names. A plain ID resolves by its wire form,
else by the show's own name for it, so the text `"wash"` names the cue
`:wash`. A parameter resolves among the parameters of the instance, cue or
effect named beside it. Resolving after normalisation keeps a resolved
string-keyed ID from being turned into the keyword of the same name.

`select.ids` matters on an instance action (a `param/ramp` that selects a
cue, say): the owner matches running instances against the keyword cue ID
when the event is due, so before this step such a ramp was accepted and then
always rejected. A selector ID may name a running instance, a cue or an
effect.

A call is refused whole, before anything is submitted, when:
- a digest names nothing;
- a plain name means two different IDs (a keyword and a string, or an
  instance and a cue);
- a plain `select.ids` entry on an instance action names nothing.

Other plain IDs that name nothing keep the command's own validation and its
messages (`select.ids` on a launch, which the owner checks at once, among
them). The refusal has the owner's refusal shape, so callers such as
`agent-wire/post-proposal!` map it to their own paths:

```clojure
(show/dispatch-tool! runtime "schedule_events"
                     {:events [{:id "gone" :op "cue/launch" :cue-id "~000000000000" :in {:bars 1}}]} metadata)
;; => {:status :rejected :code :unresolved-id
;;     :message "Event 0: ~000000000000 names no cue in the committed show: ..."
;;     :details {:index 0 :errors [...]}
;;     :errors [{:path [:events 0 :cue-id] :kind :cue :id "~000000000000" :reason :unknown-id :message "..."}]}

(show/resolve-observed-ids runtime "launch_cue" {:cue-id "~5e7cb0d6de07"} {:session "planner" :basis token})
```

Reasons are `:unknown-id`, `:ambiguous-id` and `:stale-id`. A host can supply
the retained observation in the metadata for `show/dispatch-tool!`.

```clojure
(show/dispatch-tool! runtime "launch_cue" {:cue-id "~5e7cb0d6de07"}
                     (assoc metadata :observation {:session "planner" :basis token}))
```

The token must still belong to that session, show and epoch. Otherwise the
call returns `:stale-basis` at `[:basis]` before resolving any references. A
valid basis gives a removed ID it showed the reason `:stale-id` at its
argument path. Calls without a basis use the committed show's identities.
Venue tools (`set_lighting_scene`,
`set_lighting_budget`) pass an identity the boundary resolved through
unchanged instead of looking it up by name again.

`agent-observation/resolve-decision` is the same step for one
`tolglow-agent-act/1` decision ([#853](https://github.com/tolgraven/tolglow/issues/853)),
over `decision-references`:
- `post` events, with `select.ids` and `launch.params` keys;
- `post` guards' `human_idle.dest`, given as `<instance>/<param>`;
- `cancel` selectors (`ids` are event IDs) and destinations;
- `move[].id`;
- `configure` scopes;
- authored cues' `effect-id` and parameter keys;
- `inspect[].id` for a cue, effect, instance or fixture.

A decision that names `basis.obs` must also name the observing session. Its
basis must be an observation that session still holds, for the same show
and epoch; otherwise the decision is refused with `:stale-basis` at
`[basis obs]`. Scopes, quotas, the `rev`/`strict` check and the rest of the
lowering belong to #853.

## Profiles and caps

| Profile | Contents | Cap (estimated tokens) |
| --- | --- | ---: |
| `tick` | Dynamic sections only; slow blocks by digest. For a policy between snapshots | 800, every envelope |
| `compact` | Everything, sections paged to their budgets | 4,000, every envelope |
| `full` | Budgets tripled, L5 fixture rows | 12,000, every envelope |

Section budgets (compact tokens, 3,490 in all, leaving room for the envelope):
rig 800, catalog 1,000, goals 200, clock 90, run 300, sched 250, audio 120,
look 400, budgets 150, humans 60, signals, agents and feedback 40 each.
`clock` and `audio` are fixed sets of fields. A section
over budget pages its largest table in ID order (the schedule's arrays in due
order) and marks it: `more: true` and `total` on a table, `more: true` and
`upcoming_total`/`ramps_total` on the schedule. `humans.holds` has at most 64
inline rows and may page sooner to fit the section budget. `inspect` reads
rows marked as paged.

Paging encodes each row of a pageable table once and finds the page size by
summing row sizes, in one pass; a section without pageable tables is a fixed
set of fields and is not measured.

The compact `rig` section is bounded at 800 tokens and `goals` at 200 tokens in
compact and 600 in full for both [pinned Qwen model-lab pilots](https://github.com/tolgraven/tolglow/tree/eedc35db730c866851a992197b627b5be22bc136/docs/benchmarks/agent-observation-tokenizers).
Their tokenizer starts from one symbol per UTF-8 byte after NFC normalization.
Splitting preserves those bytes, added tokens replace a nonempty span, and
byte-pair merges only reduce the count. The compact rig is ASCII and is
bounded by its canonical byte size. Goals allow Unicode and use an upper
bound on NFC byte size. The bound sums the larger of each scalar's UTF-8 size
and its canonical decomposition size, using 12 bytes (the pinned tokenizer's
maximum canonical decomposition) for scalars unknown to the JVM. Unicode
normalization stability covers scalars known to both implementations.
Reordering preserves byte size, and every NFC-stable scalar in the pinned
normalizer uses at most the bytes in its canonical decomposition. These bounds
can page rows that would fit if counted with the tokenizer directly.

The encoded envelope uses the research estimate of UTF-8 bytes divided by
three. For `tick` snapshots, paging also targets 800 estimated tokens when
each ASCII digit counts as a whole token. This adds two bytes of weight per
digit before dividing by three. The runtime ID and token reserve the same
weight for each hexadecimal character so regenerated identifiers cannot
change the page for the same show state. The sizing pass reserves the
longest snapshot wake and selects the same `tick` sections for a snapshot
or delta. Applying a delta to its base reconstructs those sections. Both
calculations are estimates. Section budgets and the cap check on emitted
deltas continue to use the byte estimate.

If a delta exceeds the byte cap, the reader can receive a snapshot with
wake `overflow`. A snapshot over its sizing target retries with budgets
scaled by 0.7, and below a fifth of the budgets with every pageable table
cut to nothing. Fixed paging metadata can exceed a scaled section budget.
At that floor, `tick` returns a snapshot with its slow blocks by digest if it
meets the byte cap, even if the digit-weighted estimate still exceeds its
target. Compact and full can send their slow blocks by digest, as for `have`,
with wake `overflow`. The reader can recover the tables with `inspect`.
A snapshot is refused if even its smallest envelope exceeds the byte cap.

A ramp has either an `end_beat` on the musical clock or an `end_ms` on the
show's millisecond clock. The other value is null.

Recent schedule outcomes include the lifecycle reason when present. A refusal
code fills `reason` when it is the only detail. When an outcome has both, a
fourth `code` cell follows `reason`.

An `inspect` response is a schema-valid page. With no base token it identifies
the fitted snapshot of the latest committed frame. Obtain a retained token
with `show/agent-observation` or its HTTP equivalent. To append to a particular
observation, pass its `base` token, session and profile. The page retains that
observation's `id`, `token`, `digest` and `blocks`, including when its budgets
were reduced to fit the wire cap. A successful page refreshes its retained
base. Rig and catalogue tables, goals and performer holds can continue
across frames while their full content is unchanged. A running, schedule or
look table needs the original committed frame. If a base is unavailable, Studio
returns HTTP 409 and the REPL raises `:observation-page-stale`. Ask for a new
observation before appending rows.

In compact rig observations, fixture rows, type definitions, then group rows
can page in ID order. The rig carries the `source` digest of its original
values when paged. Paged type definitions keep their map under `types` and
add `more: true` and `types_total` at the rig level. Continue at
`["rig", "types"]` (HTTP `path=rig.types`) from the number of inline types.
Each row is keyed by type ID and has one cell, the original type object.
If the fixed rig metadata cannot fit, the compact observation carries the rig
by digest in `blocks` with wake `overflow`. Use `["rig"]` (HTTP `path=rig`) for
the fixed metadata, with one cell per field, and `["rig", "fixtures"]`,
`["rig", "groups"]` and `["rig", "types"]` for the original rows.

All paged rig and catalogue blocks include the `source` digest of the
complete section. An edit outside the inline rows changes the block digest
and wake reason and expires the previous page basis. A `tick` reader sees
the change through the block digest.

A paged goal block carries its leading `items`, `more: true`, `items_total`, and
the `source` digest of every ordered goal. Read the remaining goal objects at
`(show/agent-observation-page runtime ["goals"] opts)` or
`/api/agent/observation/page?path=goals`, starting at `offset` equal to the
number of inline items. A tiny scaled budget can fit zero rows. A block that
is sent inline still includes its fixed paging metadata and the snapshot
still has to fit the profile's wire cap. Explicit page reads return complete
rows, including long goal text, and accept a `limit` for the number of rows.
Editing a goal retained only on a page changes the slow block digest and
invalidates the old page basis. A `tick` observation carries the slow block
digest and wake reason.

## Ownership, privacy and safety

- The projection is pure. It reads the committed model, the delivered output
  frame and the meters already published on it. It evaluates no effect,
  waveform, signal or random source again, and never writes show state. A
  test checks the state reference is identical after every profile.
- It runs on the caller's thread (the REPL, an HTTP request), never on the
  frame owner. A test blocks a projection mid-way while the owner commits 20
  frames; the observation then describes the one state it captured.
- Slow sections are built once per input identity, unpaged, and shared by
  every profile and `inspect`; paging is cached per profile. The rig's
  nearest-neighbour and mirror searches use a uniform grid hash.
- Only IDs, numbers and enumerations are projected. The interface research
  uses the show's own IDs as they are and treats text from the operator, from
  names in the show and from other profiles as data that never widens what a
  session may do. This implementation goes one step further for text that
  is not an ID: schedule labels, names, notes and descriptions are not read at
  all, and an ID that is not a short identifier (letters, digits and
  `_.:/+-`, at most 64 characters) is sent as `~` and twelve hex digits of its
  digest, stable across frames. So an instruction written into a label or an
  ID by one agent never reaches another as text. Goals supply operator-authored
  text and attribution as data. Goal contents grant no action authority.
- Provider configuration, credentials, integration settings and session IDs
  are never read. A value of an unknown type is dropped or refused, never
  written as its `toString`. A test plants a sentinel in settings, a fixture
  name, an effect name and description, the agent manager's credential, an
  agent's conversation ID on a launch and a schedule label, then sweeps every
  profile and four pages for it. A sentinel in the show ID is projected,
  as `id.show` only, because it is an ID.

## Measured cost and size

`$W/bin/repl run tolglow.perf.agent-observation 400` on the M4 Pro, JDK 25.0.2,
load average about 20 from other lanes, 400 frames after 200 warm-up frames.
Each call is one `show/agent-observation` on the reader thread after an
untimed owner tick, including the cap check on the encoded envelope. Studio's
`show/snapshot` is timed the same way.

Mixed rig (1,000 RGBW pixels, 48 dimmers, 48 pars, 16 moving heads, 26
instances):

| Read | p50 ms | p95 ms | Bytes p50 | Tokens p50 / max |
| --- | ---: | ---: | ---: | ---: |
| `tick` delta | 1.22 | 2.64 | 1,019 | 340 / 424 |
| `compact` delta | 1.03 | 1.73 | 1,022 | 341 / 425 |
| `compact` snapshot | 1.12 | 1.70 | 7,375 | 2,459 / 2,463 |
| `full` delta | 3.48 | 5.83 | 6,104 | 2,035 / 2,122 |
| `full` snapshot | 3.70 | 6.15 | 16,792 | 5,598 / 5,607 |
| Studio `show/snapshot` | 0.98 | 2.00 | | |

R1o red show on the 2023 gig rig under auto (16 fixtures):

| Read | p50 ms | p95 ms | Bytes p50 | Tokens p50 / max |
| --- | ---: | ---: | ---: | ---: |
| `tick` delta | 0.27 | 0.37 | 500 | 167 / 611 |
| `compact` delta | 0.17 | 0.21 | 503 | 168 / 612 |
| `compact` snapshot | 0.25 | 0.32 | 4,897 | 1,633 / 1,681 |
| `full` snapshot | 0.27 | 0.34 | 5,273 | 1,758 / 1,906 |

Cold rig block on a 2,048-fixture grid rig: `rig-section` 20–29 ms (five
runs); the first observation on a fresh store 38 ms (`compact`, which builds
the unpaged rig) and 15–16 ms for `full` and `tick`, which reuse it; an
`inspect` page 0.1 ms. Before the grid hash and the shared cache these were
about 2.2 s per profile and per page.

The research estimated a 7,462-byte (about 2,500-token) compact snapshot and a
1,059-byte (about 350-token) bar-crossing delta for a 14-fixture rig with all
look layers. Deltas here are 0.5 kB on the gig rig and 1.0 kB on the mixed
rig. The `full` cost is the L5 fixture table, its paging and the cap check.

The `full` rows were remeasured after one-pass paging (#923), with the same
command and 400 frames, JDK 25.0.2, load average about 11: `full` delta
3.48 / 5.83 ms (p50 / p95), `full` snapshot 3.70 / 6.15 ms; the other rows
and all sizes were unchanged within noise. In one A/B run in the same JVM
(200 frames, load average about 27) the binary-search paging gave 7.43 ms
p50 for a `full` delta and one-pass paging 3.38 ms, with identical pages on
200 frames × 3 profiles × 4 budget scales.

Excluded: wire transfer, the consumer, and any tokenizer. Timings come from a
loaded machine and are not a frame-deadline measurement: the projection never
runs on the owner.

## Scheduled agent launch limit

Every profile reports `budgets.sched.agent_launches_per_beat`. The default is
8 across all agent sessions for each due beat. The limit covers scheduled cue
and effect launches. A first or random selection takes one slot. An explicit
`all` selection takes one slot per distinct ID and is admitted as a whole.
An `all` selection without explicit IDs cannot be admitted while the limit is
enabled. The count is independent of fixture count and launch time estimates.

In Studio, open **Perform → Autonomy → Agent goals**. Enter **Launches per beat** or
select **Unlimited**, then choose **Save limit**. The form shows the committed
value. If another operator changed it during your edit, review the new value
and edit again or choose **Use configured limit**.

Use the REPL to change and read the same limit on the running show.

```clojure
@(show/configure-agent-launch-budget! runtime 12)
(show/agent-launch-limit runtime)
```

Use `0` to refuse all scheduled agent launches or `:unlimited` to turn off the
per-beat count limit. Studio reports `null` and the REPL reports `nil` for unlimited.
In application EDN, configure the initial model with
`:show {:agent-launch-budget {:launches-per-beat 12}}`. Show files save the
setting. An older file without the setting uses the default when restored.

## Scheduled launch forecast

In `compact` and `full`, `budgets.forecast` reads committed pending agent
actions from the same show state as the rest of the observation. Its
`beats` rows follow the forecast's `legend`. Each due beat has a count of
supported launches, a count of unestimated events, and an estimated cost for
the supported launches. A `null` estimate means no applicable cost is
available. An empty `beats` array without `more` means there are no rows.
Due beats outside the canonical JSON number range are sent as decimal text.

When the runtime has an explicit `:launch-unit-cost`, `calibration` reports
its value and unit per supported launch. The runtime configuration and REPL
retain the measurement provenance. Without a configured cost, `calibration`
is `null` and counts still appear. The HTTP read takes its calibration from
the runtime. The forecast estimates supported single-fixture launches using
the configured measurement. It leaves GPU and other owner costs unestimated
and has no effect on command admission.

If `more` is true, the view includes the earliest rows that fit and
`beats_total` counts all due lines. `beats_source` is the digest of the
complete row list when nonempty, including rows outside this view. Use
`(show/launch-forecast runtime)` for the full read. [Issue #830](https://github.com/tolgraven/tolglow/issues/830)

## Not implemented

Projected audio sections and feel, recent human commands, a time-based owner-tick
forecast and admission policy, L2–L4 look layers, the reserved budget and
inspect-reply wake reasons, the
`translation` kind ([#888](https://github.com/tolgraven/tolglow/issues/888)),
and a catalogue limited per session to the cues that session may use.
