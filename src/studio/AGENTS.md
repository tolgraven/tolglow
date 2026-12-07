# Studio ClojureScript

The application is Reagent components over re-frame events/subscriptions.
Application state belongs in app-db. Keep asynchronous HTTP, timers, DOM focus,
pointer capture, files and device/graphics ownership at registered effect or
component lifecycle boundaries. Do not reintroduce a parallel imperative DOM
application in JavaScript. JavaScript WebGL and Neovim are specialized interop
engines only; they do not own lighting commands or application UI state.

Component, event and naming conventions are in the
[style guide](../../docs/style-guide.md).

For a changed Studio show control, identify its REPL equivalent, send the shared command and display the committed state or rejection. Verify that a REPL edit reaches the open view. See [REPL and Studio parity](../../docs/repl-studio-parity.md).

Studio owns one same-origin Transit WebSocket for show state. Apply a patch to
the exact acknowledged token of the same runtime, show and epoch. Keep the
decoded data in `:server-projection`, except high-rate frame lanes
(`frame_stream.cljs`: Room fixture and audition values, per-frame clock and
scheduler fields, remote query results, live Connections status and sampled
audio signals), which install outside app-db at the same token. A frame that changes only lane fields writes nothing to app-db.
Read lane fields through their subscriptions (`clock.cljs`,
`:studio/remote-result`) in the smallest component that shows them, and inject
`:studio/clock` or `:studio/remote` in events. Do not subscribe to the whole
app-db from the root component; give a panel its own slice
(`db_slice.cljs`) or a derived subscription instead of the whole db. Lane consumers attach with an owner, pause while
inactive and receive whole frames, notified after the ACK and coalesced to
their window's animation frames. Adapt values for widgets above that
baseline and acknowledge a frame only after installation, lanes included. Request Connections
status on this socket while the page is visible and release that interest on
hide or navigation. The waveform shares this subscription. Request a fresh
snapshot through the socket when the baseline is missing. Preserve drafts until
their acknowledged revision arrives. Every asynchronous authoring/chat result
must remain tied to the request/session that produced it; imported shows and
replacement server processes invalidate prior work. Restoring chat history must
never start generation automatically. Persist portable UI preferences through
the settings API, not provider credentials or editor drafts.

Use stable string property access at custom JavaScript interop boundaries; the
optimized Closure build can rename undeclared engine methods. Verify the release
bundle as well as development compilation. Treat musical duration maps as the
default authoring representation, with milliseconds only when explicitly chosen.

Coordinate event/db contracts between `events.cljs`, `views.cljs` and
`interop.cljs`. Preserve instance IDs, session leases and epochs across held
gesture acknowledgements/cancellations. See `docs/studio-ui.md` and
`resources/studio/AGENTS.md`. Build with `npm run studio:build`, then browser-test
actual semantic operations against the local captured-output Ring application.

The passive `/push-display` route consumes supplied snapshots. Only its mounted
simulator or rig view acquires WebGL, renders on capture and releases it on exit.
Show sockets, editors and physical-device acquisition belong to their own routes or owners. Keep its synchronous snapshot API and 960×160
layout bounded. REPL snapshots/history never trigger evaluation; capture the
clicked source immediately and keep later typing intact. Stream callbacks belong
to one request/session/runtime; closing a view must not masquerade as a hard
interrupt. Workspace drafts retain exact baseline hashes and stay separate from
live files. Terminal identity follows the process runtime, not the show epoch.
Every editor/terminal listener, worker, observer and stream needs an explicit
owner and teardown path. Render actual hardware capability and data availability;
never turn an absent sensor or port into a synthetic live reading.
