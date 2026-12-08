# Studio Debug

Open **Debug** from the workspace or press **8** while the page has focus outside an editor. The direct URL is `/debug`.

## Event feed

The line beside the title is the feed's status: its connection, how many events the browser holds (and that the list is paused), and how many the host dropped before they arrived. Each event is one line: local wall-clock time with milliseconds, the event type, its category and emitter, and its subscribers. Rows are dense with a mouse and a finger tall on touch; a phone's line leaves the emitter to the event's detail. Open a row for its timestamp with time zone, show epoch, frame, musical beat and emitted metadata. The delivery field distinguishes an observed callback, a matching subscriber and an unobserved delivery. **None** means the producer reported an empty subscriber list.

Open **Filters** to narrow the journal by event type, category, emitter or subscriber. Selectors combine, and the button shows how many are active while the controls are folded. **Clear filters** restores the full journal. **Pause feed** holds the displayed list so that new events cannot move a row while you inspect it. The client continues acknowledging batches. **Resume** displays the most recent events. The browser retains 320 rows and initially shows the latest 50 matching rows. **Show older events** expands that window; while the list shows fewer events than the feed holds, a count beside **Filters** says how many. A missed-event count in the status line indicates the server's retained history was exhausted during a gap.

The Debug socket connects on entering this page. A reconnect supplies the last acknowledged runtime ID and cursor. A replacement runtime starts a fresh feed. Navigating away closes the socket. The studio show-state socket has its own lifecycle.

## Subscribers

Open **Subscribers** and expand **Registered event types** to inspect the running host's catalog. **New subscriber** accepts a stable ID, event type, event category and emitter. An empty match field admits any value for that field. Prefix a keyword emitter with a colon. Plain text identifies a string emitter.

Add one or more steps, reorder them, then save. A launch step can pick a random, first or all eligible matches in the cue/effect registry. Limit candidates by specific IDs, category and page. A one-shot can use beats, bars or phrases for its duration. Each step can start immediately or after a musical interval such as `1/4` beat. Release, kill and opacity actions use the same selector. Set opacity to 1 for full alpha. Callback steps support a registered function ID, a named Clojure var or a trusted source handler. The host resolves and authorizes callbacks.

An existing registration can be disabled, edited or removed. Editing keeps a local draft. Save and remove attach the original registration, process runtime and show epoch so the host can reject an edit made against a replaced show or changed definition. Push updates supply the current subscriber list to other open studio pages. The initial catalog and post-save refresh are single requests.

## DMX output

Select a patched universe to subscribe to the corresponding 512-byte output packet. The frame counter follows the last packet received. Each bank shows 64 numbered channels and their unsigned values from 0 through 255. Leaving the DMX view unsubscribes that universe. The display is also available on a preview-only host.

Channels are laid out against the committed rig (`tolglow.studio.dmx-map`, same addressing as Afterglow's patch compiler, including spans that carry past slot 512 and `:footprint` reservations). Each fixture's run of channels sits on a framed backdrop with the fixture name above it; neighbouring fixtures alternate backdrop hue, and a dashed edge means the run continues on the next or previous row. The bank picker names the fixtures that start in each bank, and a legend lists the channel functions in view.

- Light emitters (R, G, B, W, amber, UV, lime, cyan, warm/cold white, ...) fill from the bottom like a fader, in a faded tint of their own colour. Dimmer fills the same way in warm grey; a hue channel's tint follows its value.
- Strobe/shutter fills over diagonal hatching. Pan draws a tick at its position along the bottom edge, tilt a tick up the left edge, since a position is a place rather than an amount.
- Other functions (focus, zoom, gobo, colour wheel, fog, fan, speed, control) carry an icon and short name over a level bar. Fine channels are paler and marked "fine"; footprint channels without an attribute are hatched.
- Hover or a screen reader gives the full description, for example "Channel 7, value 218 · Beam 1 · Pan fine". On phones the function name of icon channels is dropped to fit eight columns.

## Agent observation

Choose **Agent observation**, select the `tick`, `compact` or `full` profile, and
select **Read snapshot** to see a committed frame through the agent's read-only
projection. Inspect a section such as `clock` or select **Whole snapshot** for the
complete response. **Read delta** asks what changed since the last successful
read. The latest delta shows its base and new token, digest, wake reasons and
JSON operations. If the server requires a new snapshot, its wake reason
appears in the Snapshot panel. Each button makes one request.

Choose `budgets` from **Snapshot section** to see the scheduled agent limit
under `sched.agent_launches_per_beat`. A `null` limit means unlimited.
With `compact` or `full`, `forecast` lists the earliest due beats, supported
launch counts and events without an estimate. A `null` cost means the
estimate is unavailable. [Launch limit and forecast](agent-observation.md#scheduled-agent-launch-limit)

**Follow live** opens an observation connection and updates the same panels as
frames commit at the observation cadence. **Pause** releases the connection and
keeps the displayed capture available for manual reads. Resuming or reconnecting
continues from the last accepted token when the server still has that basis.
Changing profiles starts with a fresh snapshot. Hiding the page releases the
connection until it becomes visible again. Leaving Agent observation ends the
session.

Use the displayed session, profile and token with
[`show/agent-observation`](repl-studio-parity.md#read-the-show-as-an-agent-sees-it)
to continue in the REPL. [Live follow is tracked in #1116](https://github.com/tolgraven/tolglow/issues/1116).

## Browser checks

Run `lein run -m tolglow.qa.studio-browser event-feed-layout` after a production Studio build to exercise the compact journal at phone, iPad and desktop sizes.

Run `lein run -m tolglow.qa.studio-browser agent-observation` after the same
build to exercise observation reads at those viewport sizes.

The browser regression entry point is [debug_browser.cjs](../test/studio/debug_browser.cjs). Set `STUDIO_URL` to an isolated Studio host that includes the event journal. See the [Studio state stream](state-stream.md) for the show subscription used by the rest of Studio.
