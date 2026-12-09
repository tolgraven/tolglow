# Local studio UI

The browser application lives in `resources/studio/` and is served by the local
`tolglow.studio` Ring application at `/`. It is a working first studio iteration, separate
from the historical Afterglow web UI. It uses ClojureScript, Reagent and re-frame,
with a local WebGL2 preview and an optional real Neovim WebAssembly
editor. It is not a claim of full product completion or AAA rendering quality.

## Performing

The Perform view presents one 8×8 page at a time, a transport/BPM control, master
intensity, blackout, active-instance inspector, and a live rig preview. Page cells
are coordinate records and refer to stable cue IDs. Active pads are projections
of actual instances; releasing instances remain visually distinct until the
engine retires them.

* **Toggle** launches a persistent instance or releases active instances for that
  cue. **One-shot** uses the cue's declared duration. **Hold** sends a launch on
  pointer down and releases it on pointer up or cancellation.
* Touch pointers have independent ownership. Cancellation, lost capture, window
  blur, hidden visibility and page exit release holds. With **Launch grid** off,
  Studio releases the instance by ID. If release precedes acknowledgement, Studio
  ends the instance when its ID arrives, using the original show epoch. With a
  grid selected, Studio releases by the original press command ID. The owner
  cancels the queued launch or ends that press's running instance. The session
  heartbeat supports the final lease timeout if a browser disappears completely.
* A 500 ms long press opens cue actions in toggle/one-shot mode; Edit grid also
  makes ordinary taps open actions. Users can copy a cue,
  paste a new cue into an empty cell, assign an existing library cue, clear a
  cell, inspect/launch it, edit its definition or append it to the composition.
  Clearing a cell preserves the definition. Copy/paste creates a new stable cue
  ID referencing the same effect, with independent cue parameter defaults.
* Shift+F10 or the context menu key opens cell actions. Arrow keys navigate the
  grid. Enter/Space activate a focused pad, including keyboard-held release.
  Outside editors, **B** toggles blackout, **Space** transport, and **1–7** switch
  views (Assistant, Connections and Develop are 5, 6 and 7). All inputs have labels; a skip link reaches the main controls.
* Inspector controls follow captured effect parameter schemas: bounded numbers
  use sliders, integers use integral steps, booleans checkboxes, enums selects,
  RGB(A) colors a color input that retains alpha and vectors component inputs.
  Parameter writes are coalesced at the I/O boundary. Optimistic values remain
  visible until the corresponding acknowledged revision arrives, and incomplete
  numeric edits (such as a leading minus sign) survive frame updates.

Auto mode is a disclosure beneath the inspector. It configures cue interval,
count, page/all scope, launch mode and duration through `/api/auto`; the server's
policy supplies cue selection and emission dependencies. Persistent mode leaves
instances active until explicitly released. **Vary marked parameters within
their ranges** randomizes launch values inside each schema's domain, and **Keep
the section plan** retains a plan saved from the REPL; a status line names the
current section and last decision. This is a policy-driven local mode, not an
LLM that autonomously invents new definitions. [Auto show](auto-show.md)

Response envelopes have a separate disclosure. An attack/release gate multiplies
named numeric parameters globally, across the selected effect type, or on the
selected instance. Both stages share a musical unit (or explicit milliseconds),
with linear, smooth, ease-in and ease-out curves. Starting/retriggering and releasing
invoke the response API. Release reaches zero and stays there until the response
is removed; removal restores the original, unmodified parameter values.

## Compositions and definitions

Compose reuses one ordered slot model for macros and sequences. Slots contain a
cue ID, parameter overrides and a duration. Duration controls default to musical
units: fractional beats, bars and phrases, with milliseconds as an advanced
compatibility option. New sequence slots default to one beat. The UI exposes cue
selection, duration, reorder and removal. Each slot expands into the same typed
parameter controls used by live effects. Overrides compose with cue/effect
defaults, survive save/reopen, and can reset to defaults without changing a
running effect. Macros launch together; sequences use once,
loop, ping-pong or random traversal. Save, save-and-play, play, stop and
reopening saved compositions all invoke the corresponding local API.

Compose is a sheet of rows under a filter (`/`). **Macros & sequences** has
one row per saved composition, by name: its name, how it plays (macro,
sequence, loop, back and forth, random order), how many steps it holds, and
**Play** or **Stop** on the line. Two compositions of one name also show
their identifiers. Resting the pointer on a row peeks at its steps,
read only; clicking pins it open. **Edit** loads the composition into the
editor, which then sits inside that row. There is one draft at a time, so
one row holds the editor, and that row opens whenever the editor arrives in
it; editing another replaces the draft, unsaved changes included. **New**
starts a draft in a row of its own until its first save, and puts the
cursor in its name. **Capture running** saves
the cues that are playing as a macro.

A composition's identifier is not a field. A new one is saved under its name
as a slug of its letters and digits (`Evening drift` becomes
`evening-drift`), numbered when this Studio knows that one is taken, so a
new composition does not replace a saved one. The host itself saves under
whatever identifier it is given: two Studios that save new compositions of
one name at the same moment can still land on one identifier, and the later
save wins. Once a save has been sent the composition keeps its identifier,
renamed or not. The editor shows it beside Save ("Will save as …", then
"Saved as …") because the API and agents name compositions by it.

**Variable chains** has one row per show variable that passes through
stages before effects read it: the row names the variable and its stage
count, its peek reads the chain as a sentence and plots the live value.
**Edit** opens the stage editor in that row. **Add chain** opens a row that
finds a variable (search the live sources, or type a path); its first save
gives the chain its own row and closes the finder. If another Studio removes
the chain being edited, its editor moves to the New chain row and says so. The outcome of a save or
removal is written under the group, since a removal takes its row with it.

**Definitions** is one list beside an editor. The list has a one-line row for
every effect, cue and material, by name, under the view's filter (`/`), which
also reads what a row is and holds (`cue`, an output, a tag, an identifier). A
group the filter empties keeps its heading, so **New** stays in reach. A row shows
the definition's colour, name and length; a cue named apart from its effect
also shows which effect it launches, and a version shows from the second on.
Resting the pointer on a row peeks at what it holds: identifier, outputs,
parameters, which cues launch an effect. A click or tap loads the row into the
editor and marks it as the current one. **New** on the Effects group opens an
unpublished effect, **New** on the Cues group a cue for the show's first
effect. A definition the show does not have yet is the first row of its group,
marked **not published**, until it is published. There is no type picker:
publishing reads the kind from the text (a cue names its `:effect-id`), so a
cue pasted over a new effect publishes as a cue. A loaded definition keeps its
kind while its text keeps its identifier; text of the other kind under another
identifier is published as a new definition. The editor's toolbar names what it holds, switches between EDN and the
visual builder, and validates and publishes. Publication feedback is the line
under the toolbar. How this browser edits (text editor or Neovim, **Publish
valid edits**) is one line under the editor. From a portrait tablet up the
editor sits beside the list and stays in view while a long list scrolls; on a
phone the list shows a few rows above the editor and scrolls there, so
the code and **Validate & publish** are on the first screen; choosing a row
brings the editor up under the top bar. A saved
material's row puts it in the material designer, which takes the editor's
place; **New** on the Materials group starts one from a template. The editor
and the designer each keep what they hold while the other shows, also across
other views: the row of the definition or material that was being edited (or
its **not published** / **not saved** row) brings it back as it was left,
while any other row replaces it. The text
editor and the Bruvbox Neovim editor share the
same publication action. EDN source is loaded from the server, validated,
compiled and published. The server prints a loaded definition as pretty-printed
EDN, and **Generate EDN** uses the same layout
([shared printer](repl-studio-parity.md#read-a-definition-as-studio-shows-it)).
The visual builder
creates RGB constant color effects with an adjustable intensity parameter,
duration and attack/release envelope, optionally with a matching cue. This is a
small working code-free subset; it is not yet a general visual expression graph.
Fixture types have their own editor in Rig & space. Empty grid cells can place
the resulting cue.
**Build page**, on the Cues group, reconciles an 8×8 page with registered effects, preserves
existing occupied cells, and reports new placements, conflicts and overflow.

In the visual builder, **Evaluate when inputs change** is the opt-in for a
reactive effect. Choose target fixtures, bind aliases to ratom IDs or
subscription queries, and pick the alias that drives the dimmer. Leave the beat
transition blank for an immediate update. For an existing reactive effect,
loading its definition opens the same inputs and targets in the visual builder.
Its output expressions stay in EDN. The owner validates the published
definition and rejects edits based on an older revision. Reload the definition
after a show replacement or after saving changes to its EDN before publishing
again from the visual builder.

Existing edits send `expected-version` for optimistic publication. The shell
owns actual version advancement. “Publish valid edits” debounces publication;
validation errors remain visible and do not replace the last valid definition.
This option is explicit and off when loading another definition. Arbitrary
Clojure source is not evaluated by the definition endpoint. Validation runs at
publish time; the textarea itself does not claim a live Clojure linter.

The definition status follows the text, not the edit history. Studio keeps the
published baseline: the source last loaded from or accepted by the running show.
Text equal to it shows that baseline's status (`ember · v2` or Published); any
other text shows Unpublished changes. A publication reply marks Published only
when the editor still holds the text that was sent, so an edit (or a late Neovim
delivery) that arrives while the request is in flight stays unpublished and, with
Publish valid edits on, is published next. A refused publication follows the same
rule: Publication failed describes the text Studio still holds, while newer text
stays Unpublished changes (the result names the refusal of the earlier text) and,
with Publish valid edits on, goes out after the usual 850 ms quiet time. If the
editor was taken back to the published text meanwhile, a refusal leaves that
text's baseline status, with nothing queued. Switching from Neovim to the text
editor is an edit too. **Generate EDN** takes its status from the baseline the
same way, but only produces text: it never queues Publish valid edits. Neovim
echoes of the text Studio already holds change nothing.

Every controlled checkbox in Studio uses one component
(`tolglow.studio.checkbox/input`). React restores a controlled checkbox to its
rendered state when the change event ends, before Reagent's next frame renders
the new state; the component renders pending updates first. That keeps the new
state only when the handler has already changed what the box renders from, so
every checkbox handler that changes app-db or a local atom does it
synchronously (`rf/dispatch-sync`, `swap!`), including optimistic pending
state such as a submitted lighting policy or an audience inclusion. The few
that only send a request and keep no pending state (spatial settings, follow
selection, fog control) show the committed state until the reply arrives.

The default editor is a labeled accessible textarea with Tab indentation and
Ctrl/Cmd+Enter publication. Selecting Neovim loads the actual pinned WASM runtime
reused from Tolgraven. Its Worker owns the editable buffer; the UI consumes
`ext_linegrid` redraws, sends native input/paste/mouse RPC and reads real buffer
lines before publication or return to the textarea. Escape, Insert, Tab and Undo
buttons support touch use. Worker and ResizeObserver teardown are explicit.

Neovim requires a secure cross-origin-isolated context with SharedArrayBuffer
(localhost or HTTPS with COOP/COEP). The accessible editor remains available when
that is unavailable. Assets are local, approximately 30 MB; initial startup is
therefore heavier than the rest of the studio. The studio does not include
Tolgraven's plugins, host filesystem access, external-process language servers,
or a durable filesystem. `:w` writes the browser's temporary buffer file, not the
host checkout or lighting registry. See
[`vendor/neovim/README.md`](../resources/studio/vendor/neovim/README.md) for provenance
and bundled licenses.

In the development workspace's Files pane, Neovim is the default editor wherever
it can run; "Plain text" is the fallback, and the choice persists per browser
(`tolglow.editor.engine`). A **Keys** profile (`tolglow.editor.keymap`) picks
**Easy**, the default: it starts in insert mode, maps Ctrl/Cmd-S to Studio's save,
Z/Shift-Z to undo/redo, A to select all, C/X to copy and cut through the system
clipboard (paste stays the browser's), uses select mode so typing replaces a
selection, and selects with a mouse drag. Esc still reaches normal mode.
**Neovim defaults** is stock behaviour. Touch buttons offer Tab and Undo under Easy, and Esc, Insert, Tab and Undo otherwise.
**My config** runs the operator's own `init.lua` or `init.vim` (Neovim's lookup:
`$XDG_CONFIG_HOME/nvim`, else `~/.config/nvim`; `GET /api/editor/nvim-config`,
`tolglow.development.nvim-config`, 256 KiB cap) inside the WASM Neovim. Plugins and
plugin managers can't load there, so the file runs up to its first error, the
status line names it, and Bruvbox is reapplied afterwards. Like Neovim, it runs
before the file loads, so its options and FileType autocmds apply; the engine's
own change autocmd lives in its own group, so `autocmd!` can't drop it, and the
edited file is made current again if the config opened another buffer. A config
that waits for input (`getchar()`) stops the editor after 10 seconds with a message.
Definitions and the REPL keep stock keys.

"Plain text", and the Definitions source editor when it isn't using Neovim, use
the light code editor (`tolglow.studio.ui.code-area`, `code-area.css`): the
native textarea stays the input, drawn transparent over a Highlight.js copy of
its text in Bruvbox token colours (tolgrAVen's theme). It serves short snippets
and browsers where WASM Neovim can't run (no cross-origin isolation, such as
plain HTTP from another machine). Text above 50,000 characters stays uncoloured (highlighting runs on every keystroke).
Style the textarea; the component copies its font, padding and borders onto the copy.

A code-cue editor can construct the engine with `pinBuffer: true` (#311; no Studio
view uses it yet). It pins the buffer current at start and keeps reading, writing
and diagnosing that buffer when the user opens another file in the window. Each
`onChange` carries a draft `{sessionId, bufferId, changedtick, sourceSha256,
source}`. `setDraftDiagnostics(draft, findings)` applies findings (zero-based line,
UTF-8 byte column) only while session, buffer, changedtick and digest still match,
and resolves `false` for an earlier draft, a closed buffer, a stopped editor or a
Neovim that has exited (`:qa!`). Any edit clears the findings. They show their message at the end of the line, also in
insert mode. `:edit!` and reopening after `:bdelete` keep the observer and report
the buffer's new text as a change; while the buffer is unloaded the engine reports
one close through `onError`. The caller still fences replies against its own show
epoch, cue and definition version, and converts host positions to byte columns.
The host's definition API reports data paths, not source positions.

### Assigning and inspecting effect blocks

In **Library**, open an effect in the EDN editor and select **Assign blocks**.
Choose a parameter or output under **Block binding**, pick a material or waveform,
then select **Add stage**. The catalog includes the effect’s own prefab definitions.
Choose **Inputs** to change a constant, reference another parameter, or use the
beat, bar, phrase or time clock. A parameter or private varying input lists only
what the input can read. A scalar input reads numbers. A colour input reads
colours and numbers, because a number spreads across all three components.
A private varying has the type of its base, so a varying whose base reads a
colour parameter is a colour. A gradient parameter is never a plain parameter
input, and **Block binding** does not list it. A colour input instead offers **Gradient sample** when the
definition has a gradient. Choose the gradient (its stops draw as the parameter
row's ramp), the extension (clamp, repeat or mirror) and the position. The
position is a scalar input with its own modes: a constant, **Fixture position**
on an axis, a number parameter, a clock, **Musical period** or a scalar private varying.
That varying can carry an oscillator block such as **Sine**. **Write stages to EDN** writes
`{:op :gradient :key k :args [position]}`, adding `:extend` unless it is clamp.
**Coordinates** selects world XYZ or surface UV.
The arrow buttons change stage order. Each control addresses its stage by a
stable ID (metadata on the stage map, never written to the EDN), not by the
index it was rendered at, so edits that land before the next render, such as two
quick taps on Remove, reach the stage they were made for. **Wet amount** controls how much of that
stage reaches the next one. **Add private or variable binding** accepts a private
varying name or a space-separated show variable path such as `weather density`.

**Write stages to EDN** updates the block map in the current draft and preserves
surrounding source and comments. In a pretty-printed definition the block map
gets the lines a fresh print would give it, after `:blocks` or on the next line
as its size needs; a block map written on one line among other entries stays on
one line. **Validate & publish** sends that definition to
the show. With **Publish valid edits** enabled the normal live-edit policy applies.
In the visual RGB builder, use **Assign blocks** before **Generate EDN**.

In **Perform**, expand the running effect and open **Block trace**. Choose its
binding and fixture. The stage and component selectors compare the dry value,
signed offset, stage result and final value on one scale. The plot retains up to
96 observed show timestamps. Closing the inspector, changing its target or
scrolling it outside the viewport releases the old WebSocket query. Push uses
the same plot when its display mode is `:block-trace`, fed by the selected live
instance’s passive display snapshots.

## Rig and preview

Rig & space edits room dimensions and fixture names, XYZ positions in metres,
universes and addresses. The existing channel maps and fixture metadata survive
position edits. Quick add creates a 12-channel RGBW moving-head template; saving
submits the complete rig for validation. The runtime is responsible for rejecting
overlapping or invalid channel mappings. A top-down SVG plan edits fixture and
truss X/Z positions by dragging, or by keyboard arrows in 0.1 m steps (Shift for
1 m). Height is retained. Truss forms edit name, height, length and Y rotation;
these are saved in the same rig as fixture positions. The plan shows up to 128
fixtures. These are draft edits until Save rig, after which the performance
preview uses the saved geometry. This is a plan editor, not yet a 3D transform
gizmo or fixture attachment/structural engineering system.

The fixture library searches the saved catalog or explicitly searches Open
Fixture Library, downloads mode information, and imports a chosen mode for
review. Local uploads accept OFL JSON, QLC+ QXF and GDTF. Import does not publish
a definition or patch a fixture automatically. Provenance, license information
and diagnostics stay visible. Unsupported channel semantics require review
rather than hidden guesses.

A code-free type form edits labels, footprint, channel coarse/fine offsets and
inversion, with an advanced EDN definition for full metadata. It can start from a
custom RGBW PAR template. Publication validates the type; a separate patch step
sets the instance address, XYZ position, orientation, RGBW mixing and explicit
moving-axis calibration. Unmapped channels or invalid physical mappings block
patching. Existing unsaved rig edits must be saved before adding an instance.
The UI supports these three import families, not every fixture format.

Room displays committed fixture output. Emitted colour, position and pan/tilt
drive the scene, so dimming or blacking out the show also changes its preview.
The renderer draws the venue and fixture meshes, updates shadows as needed,
and combines their colour and depth with beams and fog. Glass and display
effects such as bloom and tone mapping follow. The image is a visual aid for
operating the rig. [Render path and measurements](research/webgl-vs-unity-wasm.md)

Quality settings budget the scene raster, fog and shadows separately. The light
budget gives prominent fixtures full lighting and represents other emitting
fixtures with cheaper beams and footprints. When the show supplies no atmosphere, the manual controls
let you adjust haze and inject a plume. The Room follows its display clock and suspends normal
drawing when hidden or out of view. [Device measurements](performance/browser-room-device.md)

In the focused Room, WASD, HJKL and the arrow keys move the camera. Two-finger
swipes also move it. Drag to look around in Explore or rotate around the target in
Orbit. Escape returns to Orbit and Home restores the camera. Context loss and
recovery are reported in the view. [Room navigation](preview-navigation.md)

### Room in its own window

**Pop out** moves the Perform Room into a separate window so the cue grid
keeps the main window; **Move to display** sends that window to another display
(and pops it out first when the Room is docked). **Redock**, or closing the
window, brings the Room back; reloading or navigating that window closes it
and redocks too, and reloading or closing Studio closes it. `room_window.cljs` owns the state
(`[:ui :room-window]`: docked, popping, popped, redocking) and the window
handle.

The window is an empty same-origin `window.open` page. Studio portals its own
Room panel into it, so the panel reads the same app-db, the same state socket
and the same commands; a cue changed in Studio reaches the Room on the next
render. The window loads its own copy of the preview module
(`engine-loader.js`), so the single preview engine, its worker when supported, observers,
display clock and pixel ratio belong to the window that shows the canvas. The
docked engine is disposed in the React commit that mounts the popped-out one,
and the reverse happens on redock. The visible Room owns one preview and WebGL
context. Show output continues independently. Each document makes
a fresh canvas; no canvas moves between documents. The engine restarts on each
move, so the Room shows "Preparing preview" for its first frame again.

While popped out, the Room renders whenever the canvas intersects its visible
window, even while Studio has keyboard focus. PiP and AirPlay can keep rendering
with the source canvas hidden or offscreen. If the Studio window itself is
hidden, the Room window flushes pending Reagent renders from its own animation
frames.

Why not the alternatives: Document Picture-in-Picture is Chromium-only, stays
small and always on top, and cannot be placed on or fill another display. A
second Studio route subscribed as another viewer would open a second socket
and app instance and needs its own renderer lifecycle coordination; the portal
keeps one of each.

Move to display uses the Window Management API (`getScreenDetails`, with its
permission prompt) to pick a display other than Studio's, cycling through
three or more, and moves and resizes the window to that display's available
area. Press Fullscreen there to fill it. A single display (`screen.isExtended`
false) is reported without a prompt. A denied permission, a browser without
the API, or a browser that silently ignores the move each leave the window
usable with an explanation of manual placement. Removing the Room's display is
announced, and reconnecting one offers Move to display again. With display
access granted, the Room remembers the display it was placed on (label and
rectangle), so losing that display is announced even when two or more remain;
Move to display then uses another free one. In the packaged Mac app, moving a
fullscreen Room window first leaves fullscreen and places it once that
animation ends, and the Room window closes if Studio's web content process
ends. PiP and sharing
controls move with the Room; their capture belongs to the panel, so popping
out or redocking ends an active PiP or share instead of leaving an encoder on
a canvas that no longer exists. Start it again from the new location.

`dev/studio/room-pop-out-qa.mjs` exercises this in headless Chrome against a
production build with emulated displays (CDP `Emulation.addScreen`) and a
granted or denied permission. It also loses the Room's own display among three,
emulates a hidden Studio (document hidden, Studio animation frames held) and
checks that the Room keeps following the show, and shares video from the
popped-out Room with the real encoder while the script answers the receiver
endpoints: Stop sharing, moving the window while sharing (one session) and
redocking (session stopped, no further uploads). That is not evidence for
physical displays, hot-plugging, a really hidden or minimised window, Safari,
the packaged Mac app, a LAN receiver or real AirPlay receivers.

### Perform below the board

Under **In the mix** and **Multi-params**, the Live panel is a sheet of rows
in three groups, and the Tools panel a fourth:

| Group | Rows |
|---|---|
| Mix | Track feel, Group mixer, Knob looks |
| Autonomy | Section patterns, Let it wander, Plan the wandering, Energy autopilot, Agent goals |
| Output | Group lighting, Lighting controls, HDR emission |
| Tools | Parameter motion, Shape the response, Signal recording, Rehearse with the agent |

A row is one line: its state, name and live values (the active feel, the
autopilot's measured brightness and target, the budget in watts, how many
envelopes run). Energy autopilot and HDR emission carry their enable switch
on the line. Resting the pointer on a row peeks its controls without moving
the page; selecting it keeps them open there. On touch, a tap opens it. The
filter in the Perform heading (`/`) narrows the rows by any word in them,
controls included; on a phone it is the search icon beside the section tabs.
Rows a show does not have (Section patterns without a pattern policy, Knob
looks without knobs) are absent. See
[the style guide](style-guide.md) for the row pattern. Checked by
`bin/studio-qa rows`.

### Rig & space below the editor

**Rig & space** keeps the 3D editor on top. Everything else on the page is
rows in two columns, with a filter (`/`) and **Save rig** in the heading:

| Group | Rows |
|---|---|
| Fixtures | One row per fixture: universe and address span, position. Its body edits the name, position, universe and address, and removes it. **Add RGBW head** is in the group heading |
| Room | Size, Atmosphere, one row per truss, Floor plan (drag fixtures and trusses in a top view). **Add truss** is in the group heading |
| Add and manage fixtures | Fixture library, RDM fixture management |
| Video and space | Spatial controls (with its enable switch), Video strips, Shader cues, Video surfaces |
| Other rigs | Fixture fallback order, Fixture translation preview, Translation review |

Pixel layout fixtures are edited with the editor's Pixel layouts tool and
are counted in the Fixtures heading, not listed. Fixture and truss rows, the
Floor plan and the three Other rigs rows mount their fields only while the
row is open or under the pointer, so the filter matches them by their line. Checked by `bin/studio-qa rows`.

### Pickers

Every single-choice picker opens Studio's own list instead of the browser's
menu. Press the picker, or focus it and press an arrow key, Enter or Space.
Arrows, Home, End and Page keys move the highlight, typing jumps to an
option, Enter chooses, Escape closes without choosing, Tab chooses and moves
to the next control. The list hangs flush from the picker, opens upward near
the bottom of the window and scrolls when it is long.

With a mouse the list also opens when the pointer rests on a picker and
closes when it leaves both picker and list. Nothing is chosen until you
click an option, and a list that has just opened by hover ignores a click
for a moment, so a click aimed at the control it now covers changes
nothing. Inside a row that is only peeking, press the picker instead; that
pins the row. This is an experiment: "Open dropdowns on hover" in the
command palette (Leader `h` with Vim-style keys on) turns it off or on for
this browser.

On a touch screen a tap opens the same list with full-height options. This
is checked in emulated touch only; real iPad and iPhone Safari still need a
look, since a phone can insist on its own picker.

### Arranging the Perform panels

**Edit layout** in the Perform heading enters an explicit layout edit mode for
the Cues, Live, Room and Tools panels and any added panels (#668). Outside it
nothing changes: pads, sliders and touch gestures behave as always. In edit
mode every panel's content is inert and dimmed and a frame shows the grid.
Drag a panel's title onto another panel to move it there (onto a later panel
lands after it, onto an earlier one before it); the panel under the pointer is
marked as the drop target. Drag the corner to resize it in grid columns and
20 px rows, with the size shown while dragging. Holding a drag near the top or
bottom of the visible area scrolls the page, so a panel can be dropped onto
one that started off screen; it stops at the end of the page as it was when the
drag began. Every move and resize also works without
dragging: the title and corner are buttons that take arrow keys (Home and End
move to the ends; Shift steps the corner by four), and each frame has Earlier,
Later, Narrower, Wider, Shorter and Taller buttons whose accessible names start
with those words. A screen reader hears the new position and size from a live
region that stays mounted. Escape cancels a drag in progress, and otherwise
cancels editing. Panels flow in their list order without dense packing, so the
visual order is the keyboard and screen reader order; a gap can remain where a
wide panel does not fit beside the one before it. A save is confirmed only
after local storage accepted it; if the browser refuses (private mode, full
storage), Studio says so and the layout stays in use until reload.

**Named layouts.** Each screen size class keeps any number of named layouts
and remembers the active one; the menu beside Edit layout switches between
them and the built-in layout. While editing, **Name** renames the layout,
**Done** saves it (a new layout gets a free name such as "Layout 2"; a name
another layout already has gets a number), **Save as new** keeps the original
and saves the edits under a new name, **Delete layout** (confirmed in a second
step) removes it, **Cancel** discards the edits, and **Reset to default** switches
this screen to the built-in responsive layout without deleting saved layouts.

**Added panels.** **+ Parameter tile** adds a tile showing one cue parameter,
picked from a menu (running cues first) on the tile or in its edit frame.
**+ Visualization** adds one panel that plots the running effects' numeric,
vector and colour parameters. **+ Push** adds one panel that mirrors each
connected Push 3: its display, scene and function buttons in the colours
their LEDs show now (`[:status :push-buttons]`, #1439), with the Push's mode
in the display strip. Clicking a button opens the palette to pick the action
it runs, as the Push's Learn button does. The panel's **Light** switch makes a
click open the button's light editor instead (#1441):
- presets (Off, Blink, Pulse, Breathe, Custom);
- a strip showing one cycle of the colour, with stops you click to add, drag or
  arrow to move, and delete;
- each stop's colour and the CSS timing to the next stop;
- length in beats, bars or ms, repeat count and direction;
- a CSS view of the same animation, editable both ways.

**Save to show** stores it in the `:controllers` settings (below), where
connected Push 3s pick it up. Animated keys run the same CSS in the panel,
at the show's tempo. Added panels have **Remove** in their frame. A
tile binds to a cue ID and a parameter name, not to an instance, so it follows
the cue's latest launch, says when the cue is not running and survives
reloads. Tiles write through the same `:studio/param-set` command and shared
widgets as the Live cards.

**Content follows the tile size.** A tile's tier comes from its share of the
grid: *full* (the shared control and a history, colour or 3D visualization),
*compact* (a numeric readout and the compact control; the Live cards drop
their plots) and *single*, the 1×1 tile (one reading; the Room keeps only its
3D view). A tile is single at up to a sixth of the columns (two on desktop,
one on tablet or phone) or at most 8 rows, and compact at up to a third of the
columns or at most 14 rows. Growing a tile back restores its full controls and
keeps its chosen parameter. A tile's **Source** opens the source editor inside
the tile, with its own element IDs and keyboard focus in that window, not in the Live card (which may be in another
window).

**Any panel in its own window.** Every frame has **Detach**/**Redock**. The Room
uses its pop-out window above. Other panels use `tolglow.studio.panel-window`,
which generalises the same mechanism and reuses its window state machine: the
panel's own Reagent content is portalled into one same-origin `window.open`
window that receives Studio's stylesheets. It reads the same app-db and sends
the same events over Studio's single socket; nothing is duplicated and no
cue is relaunched. While a panel is detached its tile shows a placeholder with
Show window and Redock, and its content exists in that window only. Closing
the window, pressing Redock, closing Studio, or switching to a layout without
that panel (including the layout of another screen size class) brings it back.
Plots in a panel window follow that window's visibility, not Studio's, so they
keep drawing while Studio is hidden, and the cue pad previews in a Cues window
follow that window's focus. Content in a window takes its tier from the window,
not from the tile it left: the full width of the window's size class and its
height in rows (single up to 179 px, compact up to 299 px, else full), for the
Room as for other panels. Removing a detached tile in edit mode closes its
window at once; Cancel brings the tile back docked.

Layouts are kept per screen size class, matching the built-in breakpoints:
phone (up to 600 px, 2 columns), tablet (601–1199 px, 6 columns) and desktop
(1200 px and wider, 12 columns). They are device preferences, so they live in
this browser's local storage (`tolglow.studio.panel-layouts`, version 2; the
single-layout version 1 becomes "Layout 1"), not in the show document, a
backup or the portable settings API; another device or browser keeps its own.
In the packaged Mac app the loopback port, and with it the page's storage,
changes on every launch. When the app's window binding (#669,
`window.tolglowStudioWindow`) carries a `layouts` copy, Studio uses whichever
of that copy and local storage was saved last (each records `savedAt`), and
every save also posts `{type: "layouts", layouts, request}` to the app's
`tolglowStudioWindow` message handler so the app can keep it per show folder.
The app answers with a `tolglow-studio-window` event whose detail is
`{type: "layouts", request, kept}`; it refuses a copy over 64 KB. Inside the app
a save is confirmed only once the app says it kept its copy, because only that
copy survives a relaunch; a refusal, or no answer within 3 s, warns that the
layout will be gone after the app relaunches. An answer to a newer save settles
older pending ones, so an older save's timeout cannot warn after a newer save was
kept. In a browser local storage
decides, as above.
Editing a new layout starts from a measurement of the built-in layout on
screen. A saved layout is repaired on load: unknown panels are dropped, missing
Perform panels come back at a default size, invalid tile bindings are cleared
and sizes are clamped to the grid. If the window changes size class while
editing, editing ends without saving. On a phone a saved layout replaces the
Cues/Live/Room section tabs with the arranged stack. The Room's 3D view fills
its tile and the controls under it scroll when the tile is small.

Panels are keyed children of one CSS grid. Moving one moves its DOM node and
resizing changes its grid span, and switching between layouts keeps every
panel both layouts share, so no panel is remounted: a running cue's controls,
the Room's preview engine and worker, and the single state socket are the same
objects before and after. Detaching a panel does remount its content, in the
new window. Detached windows are not reopened on reload, because a browser
only opens windows from a user gesture.

`dev/studio/panel-layout-qa.mjs` drags, resizes, cancels, saves, reloads,
detaches, repairs and resets at 1440×900, 1024×768 and 390×844 in headless
Chrome, with CDP touch events at the two touch sizes. It also names, switches
and deletes layouts, adds a tile, picks its parameter, shrinks it to 1×1 and
grows it back, adds the visualization panel, and (desktop and tablet) detaches
the Live panel and a tile, acts in the Live window, then redocks by closing
the window and by Redock. It shrinks the Room and Live windows and checks
that their content turns compact, opens the tile's own source editor in the
tile window, removes a detached tile in edit mode, holds a second finger on
another handle during a tablet auto-scroll and lifts it, and (desktop) checks
that a Cues window samples its pads while Studio lacks focus (Studio's focus is
faked; headless Chrome reports focus for every page). Throughout it checks that
the running cue keeps its instance ID, that the card and Room canvas stay the
same DOM nodes where no panel was detached, and that there is one socket and
one preview worker. It simulates the Mac app's bindings with stand-in message
handlers: the layouts answer (kept, refused, none) and the window host's
identify and close messages. It is not evidence for iPad Safari, a physical
touch screen or the packaged Mac app.

In the packaged Mac app `native/macOS/RoomWindows.swift` hosts every blank
same-origin `window.open` from Studio's main frame in its own native window,
cascaded and titled from the page's `document.title`. The app reads each
window's role and panel from the name Studio gives it in `window.open`
(`tolglow-room-<token>-<n>`, `tolglow-panel-<id>-<token>-<n>`). Studio also
identifies each window right after opening it (`{action: "identify", role:
"room" | "panel", id}` on the `tolglowRoomWindow` handler, posted from the new
window's own document when it has the handler, else from Studio's, which names
the window opened last); that only fills in a window whose name gave nothing. Only the Room's window is placed on another display. Closing a
window sends `{status: "closed", role, id}` on the `tolglow-room-window` event,
so the Room and each panel redock only for their own window.
`native/Tests/RoomWindows` checks the window names, roles, close replies, display
choice and the layouts reply;
the window lifetime itself has not been exercised in the running app.

`dev/studio/definition-controls-qa.mjs` uses Playwright `check()` and `uncheck()`
on Publish valid edits, Create matching cue, Evaluate when inputs change, the
auto-launch visual activity box, a parameter motion target and a video strip's
direction; holds a refused publication while a newer edit
is typed and checks the follow-up; checks the status after Generate EDN; and
taps one stage's Remove twice in one task. Headless Chrome only.

## Actions, shortcuts and the command palette

Studio's actions and view changes live in one registry,
`src/shared/tolglow/studio/actions.cljc` (#1326). Each action names the
re-frame event that performs it, the view it belongs to, what it needs
(a connected show) and the surfaces it may be offered from. Keyboard bindings
are a separate table in the same namespace; the global keydown listener
(`command_palette.cljs`) resolves keys through it and runs the action through
`:actions/invoke`, so a shortcut and a palette row do exactly the same thing.

- **Cmd/Ctrl-K** or **Shift Shift** (two Shift taps within 400 ms, no other
  key between) opens the palette. Type to filter views and actions; arrows
  and Enter run one, Esc closes. The current view's actions rank first, then
  recently used ones. An action belonging to another view switches there first.
  Actions that can't run yet (no show connected) stay listed, dimmed.
- **?** opens the palette listing only actions that have a shortcut.
- **@ @** repeats the last action run from any surface.
- **B**, **Space**, the view numbers and **Cmd/Ctrl-`** (REPL) are unchanged.
  Text fields and open dialogs keep their keys except Cmd/Ctrl-K and
  Cmd/Ctrl-`; the Neovim host keeps every key.
- Key hints (palette rows and the footer) appear only when a physical keyboard
  is present: a fine hovering pointer, or a keydown outside a text field this
  session (an iPad with a keyboard attached). A soft keyboard types into fields,
  so it never turns hints on.

Some actions are owner commands (`command-actions`: set blackout, set master,
play, pause, clear holds). Studio runs them through `:studio/command`; the HTTP
API lists the actions offered to it at `GET /api/actions` (id, title, params)
and runs one with `POST /api/actions/invoke {"id": "show/master-set",
"args": {"value": 0.5}, "epoch": …}`. Invoke goes through the `/api/command`
handler, so the listener source, operator authority and owner validation are
the same; a Studio-only action answers 403, bad arguments 422. Only the
envelope (epoch, show, runtime, command and receipt IDs, source) travels beside
the checked args; other request fields are dropped. The op-specific input
fixes `/api/command` applies by URI do not run for invoke, so a new command
action whose op needs one must add `/api/actions/invoke` there.

Agents reach the same table through the `run_action` tool (`{"id":
"show/pause"}`, surface `:agent`), and the scheduler through an event
`{:op :action/run :action :show/blackout-set :args {:value true} :in {:bars 4}}`
(surface `:scheduler`), both via `actions/surface-command`. The scheduler
lowers `:action/run` to the action it runs when the event is posted, so the
stored event is a plain `:blackout/set` and passes the usual authority, hold
and budget checks; only actions whose op is a scheduled-event action are
offered to it (blackout, master). Agents may run play and pause: master,
blackout and holds (`actions/human-only-ops`) stay with people whatever an
action's `:surfaces` say, matching the scheduler's refusal of agent master and
blackout plans. `lighting-budget-bound-test` fails if a new agent-reachable op
appears without a bound-limit regression.

**Action macros** (Vim `q`/`@`): `q` then a register letter starts recording,
`q` alone stops; the chip at the bottom shows the register and step count.
A recording collects registry invocations (action, args), not keys, so palette
rows, shortcuts and repeats all record; the palette, shortcut list, repeat and
recording controls themselves don't. `@` then the letter replays the steps in
order, each after the previous one finished. A count before it runs the steps
that many times (`3@a`, up to 100; digits typed within 1.5 s add up, and a
digit you bind to an action stays that action); `3@@` repeats the last action
or macro three times. Views moved to Cmd/Ctrl+1–8 for this (Joen, Dec 7).
Each step waits for the one before (an owner command, including the
B/Space toggles, after its acknowledgement); a refusal stops the run. A macro
may run another macro (inlined; a macro already being expanded is skipped, so
a cycle runs each macro's steps once) but never records itself. Record is
refused while recording or when all 26 registers are full. `@ @` after `@a` repeats `@a`.
Code evaluated in the REPL console while recording is a step too ("Evaluate
(+ 1 2)") once it completes; a failed evaluation is not recorded. Replay opens
that REPL session and evaluates it in the background, without opening the
console, and stops the macro on an error or after 120 s (the evaluation keeps
running in its session until interrupted there). Opening and closing the
console is not recorded, and the popped-out REPL window records nothing. REPL
steps always count as per-user: their source isn't read for show IDs.
Macros appear in the palette titled from their steps ("Toggle blackout, then Go
to Rig & space"). When an AI provider is configured (Assistant), stopping a
recording also asks it for a short title (`POST /api/actions/title {"steps":
[step titles]}`, one non-streamed request without tools on an agent worker,
cancelled after 20 s and stopped by Assistant's cancel-all) and uses it unless
you have typed or cleared one. REPL steps go to the provider as "Evaluate REPL
code", never their source. Without a provider the step title stays; F2 or the pencil renames one inline, × deletes it.

Every cue is an action too (`:cue-launch/<cue id>`, "Launch Strobe"), listed in
the palette once you type and recordable in macros (no keys or Push pads yet).
Run once, it launches with the Perform launch mode. With a count (a palette
query like `3 strobe`, up to 64, or `3@@` after it) it runs as a one-shot that many times on the owner's
beat clock: the first on the next bar line, each next one whole bars after the
last started (its length rounded up to a bar, one bar when it has none), so a
2-bar chase times 3 fills 6 bars (#1423). Macros with a cue step are saved with
the show (the show's `ui` settings, `action-macros` as EDN) instead of this
browser (in the browser when the owner has no settings), and a show's set
replaces the previous show's when it loads; a register this browser already
fills keeps its own macro. Cue launches count as playing the show, so vim Normal
mode blocks them. A counted run of a ms-timed cue lasts its length in beats.

Change any keyboard action's shortcut from the palette: Option/Alt+Enter on a
row (or its ⌨ button) waits for one key or chord, which replaces the action's
keys and is taken from whatever action had it (the toast names it). Escape
cancels, Backspace removes the shortcut, ↺ restores the defaults. `q`, `@`,
Shift and Escape are reserved, recording (`q`) and macros (`@a`) keep their
Vim keys, and sequences stay built in. Overrides are per user, saved as EDN in
this browser's local storage beside the macros (`tolglow.key-bindings`). A
Cmd/Ctrl chord for the palette or the REPL console keeps working while you type,
whichever chord it is.

With a Push or a generic MIDI session connected (`[:status
:controller-sessions]`, `{session-id kind}`), capture also waits for a
controller press: Studio turns on learn (`POST /api/devices/learn`), and the
next free button or control pressed binds that row's action for this show
(`/api/settings` scope `controllers`, `:action-bindings`; generic MIDI under
`:midi`). Only owner-command actions offered on that surface (blackout,
master, play/pause...) can take a control; Studio-only actions say so. Rows
show their controller binding beside the keys while one is connected,
Backspace and ↺ clear controller bindings too,
and a chip in the corner names the mode of any Push not in live mode
(`[:status :push-modes]`, titles from `actions/modes`). Per Joen's
decision, a macro whose steps name a show ID would be saved with the show;
no registry action takes a show ID yet, so today every macro is a per-user
macro saved as EDN in this browser's local storage. Toggles (B, Space) flip from their
own value for 1.5 s, so two toggles in a row (or in a macro) flip twice even
before the committed state streams back; a refused toggle keeps that intent
for the same 1.5 s.

Owner commands keep their own validation and authority rules; an action's
surfaces only narrow where it is offered. Counts (`3@a`), agent tools and the scheduler follow in the
later phases of #1326.

### Vim-style keys

"Use vim-style keys" in the palette (`:vim/style`, saved in this browser as
`tolglow.vim-style`) turns on two modes (#1424). **Control** plays the show and
keeps every key; Escape goes to **Normal**, where keys edit and never touch
the lights: the bindings of `actions/control-actions` (blackout, transport,
end all) and every owner command on the show (blackout, master, transport,
holds) are dropped, a macro or `@ @` that
would run one is refused, and `i` goes back to Control, as Insert in Vim.
Escape, `i`, `\` and `,` can't be rebound while vim-style keys are on. Escape into
Normal still reaches other Escape handlers, so it also cancels a panel drag. Views, the palette, counts and `q`/`@`
macros work in both. Turning it on starts in Control, so nothing changes until
you press Escape. Each mode has its own colour (Normal `--status-info`,
Control `--status-success`), set as `--accent` from the root's
`data-vim-mode`, so focus rings, accent borders, the header underline and the
mode line in the bottom-right corner all follow the mode; pressing the mode
line switches modes. `actions/vim-bindings` derives each mode's table from
the user's bindings.

Both modes add mnemonic **Leader** maps (`actions/leader-maps`, Leader is
`\`) and the current view's **LocalLeader** maps (`actions/local-leader-maps`,
LocalLeader is `,`); Normal still drops the ones that play the show. `\ g`
plus a letter goes to a view (p Perform, c Compose, r Rig, d Definitions, a
Assistant, n Connections, e Develop, b Debug); `\ s` is the show (b blackout,
t transport, p play, s pause, e end all, h clear holds, x export, c
checkpoints, o operator history); `\ a` the agent (l like, d dislike, k keep);
`\ m` macros (r record, s stop); `\ t` tabs (n next, p previous, u reopen);
`\ p` the Push (c cue grid, s step editor, m macro draft, o Studio, x close);
`\ d r` the REPL; `\ /` the view's filter; `\ \` the palette, `\ ?` the shortcut list (which lists
every map), `\ .` repeat and `\ v` vim-style keys. `, e` toggles cue grid
editing on Perform. Agent and Push maps work in Normal too; show maps only in
Control. Unbinding an action's keys removes its maps as well, `\` and `,`
can't be bound alone while vim-style keys are on, and hints list a direct
key before a map. A unit test fails when an action a key can run has no
map. Visual mode on the timeline, `.` and `:` follow in later slices.

### Controller bindings

A Push 2 or Push 3 button can run a registry action. Pass `:action-bindings`
to `show/connect-device!`: a map from a captured button ID (Push 3) or a
channel 0 CC (Push 2) to an action ID or `[id args]`.

```clojure
(show/connect-device! runtime :push-3
  {:session-id "push" :layout my-capture
   :action-bindings {:note [:show/blackout-set {:value true}] :new :show/play}})
```

A press sends the action's owner command (`actions/device-command`), the same
command the palette and `/api/actions/invoke` send. A release sends nothing.
Only owner-command actions whose `:surfaces` include `:push` can be bound,
because Studio's own actions run in the browser. Each argument must be given
and valid. A bound button belongs to its action, so no other Push part takes
it, and a button another part already owns is refused before the port opens.
Default Period, Undo and pad-overlay buttons stay where they are unless you
disable them; on Push 2 so do Mute and Solo (`:effect-selection? false`
frees them), and encoder CCs cannot be bound. `device-control-label` names a binding for hints ("Push 3:
Note").

A binding can also apply in only some Push modes. Give rows instead of a
target: `{:mode m :target t}` or a vector of them. A row without `:mode` is
the fallback for every other mode. In a mode the button has no row for, it
reaches the Push as if it were unbound, and a release always goes where its
press went. The modes are in `actions/modes`, with `:source :push`:

| Mode | When |
|---|---|
| `:push/live` | No overlay is open |
| `:push/cue-grid` | The Select or Reorder cue grid is open |
| `:push/step-editor` | The Push 3 step editor is open |
| `:push/macro-draft` | The Push 3 macro draft is open |

```clojure
:action-bindings {:new [{:mode :push/step-editor :target [:show/blackout-set {:value false}]}
                        {:target :show/play}]}
```

Palette hints name the mode: "Push 3: New (Push: step editor)". The
snapshot publishes each connected Push session's mode at
`[:status :push-modes]`, as `{session-id mode}`.

A show can also store bindings, so they come back with the show and apply to
every Push of that kind without REPL options. Write them through the
`:controllers` settings scope (`/api/settings` or `show/submit! runtime
:settings`) under `:action-bindings`, keyed by `:push-2` (CCs) or `:push-3`
(captured button IDs):

```clojure
(show/submit! runtime :settings
  {:scope :controllers
   :values {:action-bindings {:push-2 {87 [:show/blackout-set {:value true}]}
                              :push-3 {:note :show/play}}}})
```

The owner checks each one when it is written: a known kind, a button rather
than an encoder CC, and a device action, with mode rows as above. JSON may
send kinds, buttons, action IDs and modes as text. Connected sessions read
stored bindings live, on the buttons their own `:action-bindings` could take.
A session's own `:action-bindings` win per button, and a stored binding on a
button another part of that session uses is ignored there. One exception: a
Push 3 session connected with none of Tolglow's own Push 3 parts runs the
plain Afterglow profile, so it picks up stored bindings only at its next
connect or Reconnect.

To bind from a press, Studio turns learn on with `POST /api/devices/learn
{"on?": true}` (`show/controller-learn!` at the REPL). For the next 10 s, the
next press of a free button on any connected Push, or of a free control on
a generic MIDI session, runs nothing. It appears at
`[:status :controller-learn :learned]` as `{:device-kind :control :session-id
:at}`, and learn ends; `{"on?": false}` ends it early. `actions/device-rebind`,
`device-unbind` and `device-reset` turn the stored map into the next one, with
keyboard rebinding's rules: the action's other control on that device is
cleared, and a control taken from another action moves over. Studio's
palette binds and clears Push controls this way (#1399).

Generic MIDI sessions (`show/connect-device! runtime :midi ...`) read stored
bindings under `:midi`, one table shared by every generic MIDI session. A
control is a keyword naming its channel (from 1), type and number:
`:ch1-note-36` or `:ch10-cc-20`. Notes press on note-on and release on
note-off; a CC presses above 0 and releases at 0, so a CC button or a fader
runs its action once per press. A CC that never returns to 0 (a relative
encoder, a toggle-mode button) runs once and then stays held, so bind
momentary controls. Only actions offered on `:midi` can be
bound, and generic MIDI has no modes, so mode rows are refused. A control
that the session's own `:bindings` match keeps working as before, and learn
names any other control the same way it names a Push button.

```clojure
(show/submit! runtime :settings
  {:scope :controllers
   :values {:action-bindings {:midi {:ch1-note-36 :show/play
                                     :ch1-cc-20 [:show/blackout-set {:value true}]}}}})
```

Push overlays are registry actions too: "Open the Push cue grid", "Open
the Push step editor", "Open the Push macro draft" and "Close the Push
overlay" (`:push/open-cue-grid`, `:push/open-step-editor`,
`:push/open-macro-draft`, `:push/close-overlay`). Each sends `{:op
:push/mode-set :mode m}`, optionally with `:session-id`. The show doesn't hand
it to the owner: `show/push-mode-set!` presses the overlay's own button on
every connected Push that has one (the open overlay's button first, to close
it), so the Push ends up as if a player had pressed it. A Push without that
overlay, such as a Push 2 for the step editor, is skipped, and the command is
refused when no Push can get there. The palette, keys, macros, the API and
bound MIDI or Push controls can run them; agents and the scheduler can't.

```clojure
(show/push-mode-set! runtime {:mode :push/step-editor})
;; => {:status :accepted :sessions {"push" :push/step-editor}}
```

#### Push 3 factory buttons

A Push 3 needs no capture or mapping for its buttons ([#1447](https://github.com/tolgraven/tolglow/issues/1447)).
Every channel-0 button in Ableton's Push MIDI map, plus the Push 3 extras, is
named in the session's `:layout` (`push-3-roles/factory-buttons`, for example
`:lock`, `:play`, `:session`, `:scene-1` for the top scene button, `:upper-1`
to `:upper-8`). A name or address the capture already holds stays as captured.
Studio's learn and action bindings see every button.

Some buttons have a fixed role out of the box:

| Button | Role | Light |
|---|---|---|
| Lock (CC 83) | Blackout on and off | red, blinking while blacked out |
| Play (CC 85) | Play and pause the transport | green while playing, grey when stopped |
| Tap Tempo (CC 3) | Three or more taps, each within 2 s of the last, set the tempo from the last four | amber pulse on each beat |
| Record (CC 86) | First press starts recording; the second saves the launches that started since and still run as a composition macro, "Push recording N" (nothing new saves nothing) | red, blinking while recording; green for 1 s when saved, red when refused |
| Learn (CC 81) | Arm learn; the next free button pressed opens the palette in the Studio tab touched last (or the focused one), listing the actions that button can take, and picking one binds it. A second Learn press ends learn | white, blinking while learning |
| Save (CC 82) | Save the show again where it was last saved by hand (refused before the first such save) | green for 1 s when saved, red when refused |
| Stop Clip (CC 29) | End every running launch; each releases as authored | orange while anything runs |
| Session (CC 51) | Open the cue grid in Select (Duplicate, CC 88: Reorder; Page Left/Right: page) | the grid's button LEDs |
| Pads (Live mode) | Launch the cue on the show's page at the Push's origin; each pad shows its cue's colour exactly (its own palette slot), dim while idle and full while it runs, dark where the page is empty. Every overlay (cue grid, step editor, Studio, User page, period picker) paints the pads itself; closing it brings the cue colours back | the cue's colour |
| Sets (CC 80) | Open the auto page: every cue that matches a filter, laid out from the top left by type and name. Upper display buttons 1-6 pick All, One-shots, Toggles, Held, Active or Recent; 7 and 8 step one type at a time (colour, intensity, movement, beam shape, strobe, atmosphere, modulation); Page Left/Right page by 64. A pad launches exactly as on the cue's home page (it goes to the same pad handling on a virtual page). Another mode's button switches to that mode; Sets again closes it. `:auto-page false` turns it off | lit while open |
| Clip (CC 113) | Open the step editor over the cue grid, on the most recently started composition: hold Mute (CC 60) and tap to mute steps, hold Delete (CC 118) to delete, hold Duplicate to copy, Page Left/Right to page. Session or Clip closes it; closed, those buttons keep their grid and Solo/Mute jobs. `:step-editor false` on the session turns it off | lit while open |
| Browse (CC 111) | Open the Push Studio mode; the upper display row switches views | lit while open |
| User (CC 59) | Open the User page: each pad runs the action stored for it (`:pad-1`, top left, to `:pad-64`), lit in its category colour. With Learn armed, a pad pressed there opens the palette to bind it. Each track knob runs one action per direction (`:knob-N-right`, `:knob-N-left`), one per short turn, and an unbound knob keeps its parameter; with Learn armed, a turned knob is learned by direction and the palette then asks for the other direction. Browse switches to the Studio page; User again closes | lit while the User page is open |

The show reports the colour each Push 3 button shows at `[:status :push-buttons]`
as `{session-id {button-id "#rrggbb"}}` (#1439), for a Studio mirror. Dark buttons
are left out, and a blinking role button reads as its lit colour.

The cue grid default applies only when the session has no other pad user
(`:macro-editor`, `:step-editor`, `:staged-cue-launch`, `:cue-variation-pads?`).
The Studio mode default applies only in an aftertouch expression mode. When
another part holds the upper display row, the mode opens without view buttons.
A session's own `:cue-grid` or `:studio-mode` replaces the default.

Undo (CC 119) steps edit history, as it already did when captured, and Shift
plus Undo redoes. Mute and Solo keep the effect selection. The Period button
default still follows the capture alone. Other buttons that no part uses get a
dim blue backlight. The session writes that colour into Push palette slot 121
at connect (#1439: `F0 00 21 1D 01 01 03 79 …` and then `…05 F7`). A binding (stored or
`:action-bindings`) replaces a role on its button. `:button-roles {id role}`
moves a role to another button, or turns one off with `false`, and
`:factory-buttons? false` turns the whole layer off. A session still needs a
capture with at least one pad or encoder. More roles follow the
plan in #1447.

`:button-animations {id "css animation"}` runs a CSS animation on a button
([#1441](https://github.com/tolgraven/tolglow/issues/1441)), for example
`{:lock "tolglow-blink 1bar steps(2) infinite"}`. `:animation-css` adds
`@keyframes` to the built-in `tolglow-blink`, `tolglow-pulse` and
`tolglow-breathe`. Durations and delays may be in beats or bars (`2beats`,
`1bar`) and then follow the transport. Each animated button gets a palette
slot (100-120) whose exact colour is rewritten at most every 40 ms. The
mirror's status reports the brightest keyframe colour; the Studio Push panel
runs the stored animations natively. A show can store
animations for every Push 3 in the `:controllers` settings scope,
`{:button-animations {:push-3 {:lock "..."}} :animation-css "@keyframes ..."}`;
connected sessions with any Tolglow part (factory buttons count) pick them
up live, and a session's own
`:button-animations` win per button. The parser and
sampler (`tolglow.surface.css-animation`) match Chromium's computed colours;
`dev/studio/css-animation-fixture.mjs` regenerates the comparison.

```clojure
(show/connect-device! runtime :push-3
  {:button-animations {:note "glow 2beats ease-in-out infinite alternate"}
   :animation-css "@keyframes glow { from { color: #000 } to { color: #ff8800 } }"})
```

#### Push Studio mode

On Push 3 (and Push 2, below), `:studio-mode {:button id}` adds a mode, `:push/studio`, in which
the pads run registry actions ([#1415](https://github.com/tolgraven/tolglow/issues/1415)).
The button must be a captured User Mode button that no other part uses.
"Open Studio on the Push" (`:push/open-studio`) opens the mode too.

```clojure
(show/connect-device! runtime :push-3
  {:session-id "push" :layout my-capture :expression-mode :poly-aftertouch
   :studio-mode {:button :user}})
```

While the mode is open, each pad is one owner-command action offered on
`:push` that takes no arguments. They run in the palette's order, starting at
the top-left pad and going left to right, row by row. A press runs the action
through the device's command path, the same way action bindings do. Pads light
in their category's colour (Show is orange, Push is blue), and pads with no
action stay dark. A Push overlay pad switches only the Push it is pressed on.
Every other control works as usual. Pressing the button again gives the pads
back to whatever was open below. "Close the Push overlay" closes every overlay
and returns the Push to live. The button can't be one the cue grid or another
part already uses, and the mode needs an aftertouch expression mode.

Add `:view-buttons`, up to 8 captured buttons (usually the upper display
row), to switch Studio views in navigation order: Perform, Compose, Rig,
Defs, Assistant, Connect, Develop, Debug. The button for the view Studio is
showing is lit.

Studio-only actions, such as views, tabs and macros, run in a browser tab.
The tab the operator used last claims Push intents, and the Push sends it the
action. Without a claiming tab, the view buttons and Studio-action pads are
refused with `:no-studio`.

| Call | Body | What it does |
|---|---|---|
| `POST /api/studio/claim` | `{tab-id, renew?}` | The tab claims Push intents on pointerdown or keydown. With `renew? true`, it only refreshes a claim it already holds; the claimant renews every 10 s. A claim lasts 30 s (`show/studio-claim-ms`). |
| `POST /api/studio/report` | `{tab-id, view, actions: [{id, title, category, available?, running?}]}` | The claimant reports its view and that view's actions in palette order, up to 64. The pads follow the report. |
| `POST /api/studio/ack` | `{tab-id, seq, status, message}` | The claimant ran, or refused, intent `seq`. |

The snapshot publishes `[:status :studio-intent]` as `{:tab-id :runtime-id
:seq :action :args}` while a claim is live. `:seq` is nil until the first
intent. The tab runs an intent once, when `:seq` is above the last one it ran
for that `:runtime-id`, which changes when the show restarts. A pad or view
button sends `{:op :studio/intent :action id}`, which `show/studio-intent!`
publishes. The command never reaches the owner. It is refused when no claim is
live, when the show has changed, and from any source other than people's
controllers and UIs. With no claiming tab, the pads show
owner-command actions only, as described above.

While the mode is open, the display shows the views over the view buttons,
with the current one marked, and the top pad row's actions in their category
colours. When the tab refuses an action (its ack's status isn't
`"accepted"`), the pads showing that action turn red for 0.8 s
(`push-studio/flash-ms`) and the display shows the tab's message.
`show/studio-refusal` returns that refusal while it is still the latest intent.
Per-view pad arranging comes later.

On Push 2, `:studio-mode {:button cc :view-buttons [cc ...]}` takes button
CCs that no other Push 2 control uses. Setup (CC 30) suits the button, and the
upper display row (CC 102-109) suits the view buttons when `:vector-encoders`
is off. The mode is the Afterglow profile's pad overlay, so the pad LEDs use
its acknowledged palette writes, and a press runs the action the Push
acknowledged showing. Opening it closes an open cue grid. It doesn't open
while cue variations or the Period picker hold the pads. The current view's
button is lit white, and the other view buttons are dark grey.

```clojure
(show/connect-device! runtime :push-2
  {:session-id "push2" :vector-encoders false
   :studio-mode {:button 30 :view-buttons [102 103 104 105 106 107 108 109]}})
```

Studio's end of the relay is `tolglow.studio.studio-intent`. A pointer or key
press in a Studio tab posts `POST /api/studio/claim {:tab-id}` (at most once a
second; the tab ID is the page load's session). The claimant renews every
10 s with `:renew? true`, which never takes the claim from another tab, so a
session driven only from the Push keeps its tab. The owner publishes
`[:status :studio-intent] {:tab-id :runtime-id :seq :action :args}` (`:seq` restarts with the runtime); the claimant runs
each new `:seq` through `:actions/invoke` from surface `:push`, so a macro
being recorded records it, and answers `POST /api/studio/ack {:tab-id :seq
:status "accepted"|"refused" :message}`. Actions not offered on `:push`, or not
available now (Stop with nothing recording), are refused without running.
Whenever its view or available actions change, the claimant posts `POST
/api/studio/report {:tab-id :view :actions}`, debounced 100 ms;
`actions/studio-report` lists up to 64 actions offered on `:push` in palette
order, each with `:available?`, `:running?` (a macro replaying, or recording
for Record/Stop) and `:command?` (the owner runs it, not the tab). Until the
owner serves these endpoints the calls fail quietly.

## Windows and tabs

A window is one show; tabs are views of that show (#669).

**Tabs.** The strip under the top bar holds one tab per open view (Perform, Rig
& space, Compose, …). **+** opens a tab on the current view, the sidebar and
the number shortcuts change the active tab's view, **×** closes a tab and
**Reopen** brings back the last closed view. In the tab list, arrow keys,
Home and End move between tabs and Delete closes the focused one. The tablist
holds only its tabs: a tab's × is a pointer shortcut hidden from assistive
technology, and the **Close tab** button after the list closes the active tab.
`<main>` is the active tab's `tabpanel`, labelled by that tab. Choosing a
tab navigates to its view, so the address and browser history follow the active
tab. A deep link to a view that a restored tab already shows selects that tab.

Tabs live in one page. They share its single state connection, its preview
engine and its Room window, and opening, closing or switching a tab starts
nothing: no socket, worker, device, command or output. A view keeps its own
resources as before (the Rig editor runs its preview only while Rig is shown).
`view_tabs.cljs` owns the model (`:view-tabs` in app-db). Tabs belong to the
device: a browser keeps them in local storage (`tolglow.studio.view-tabs`) and
repairs damaged entries on load; restored tabs choose the opening view before
the show's saved view preference. The document title is the active view and
the show, which is what a browser tab and the Mac window show.

**A view in its own window.** The **↗** button after the tabs opens the active
view in its own window. It is offered for Perform, Rig & space and Compose, the
views the layout QA detaches; Develop keeps its single Neovim engine in
Studio's window and the other views are not checked there yet
(`view-tabs/detachable`). Focus moves to the placeholder's heading after ↗ and
to the returned view after Redock. The window is opened
by the same owner that detaches Perform panels (`panel_window.cljs`, see
[Arranging the Perform panels](#arranging-the-perform-panels)): the view's
content is portalled from this page's Reagent tree, so it reads the same app-db
and every command goes over this page's one socket. A view exists in exactly
one document: while it is detached the main page renders a placeholder where it
was (**Show window** and **Redock**) and its tab is marked ↗. The window first
loads the engine loader, so a Room or Rig preview inside the view binds its
engine to that window, as the Room's own window does. Scrolling the canvas
out of the detached viewport pauses rendering and releases the canvas's scene
query. Slot grids and the macro board re-pack when the window resizes, because
they observe the window that holds them, and the Perform layout follows that
window's own media queries. Redock,
closing the window or leaving the page closes it and docks the view; a late
event from a closed window changes nothing. Views are detached per page, not
per tab, and are not reopened on reload. Keyboard shortcuts (Space, the view
numbers) and the sidebar stay in the main page and do not reach a view window,
as for detached panels. `dev/studio/card-grid-checks.mjs` (`checkDetachedView`, in the
layout QA's cards-only run) detaches Perform, checks the placeholder, resizes
the window from 2400 to 700 px and requires the macro board and a strip bank to
re-pack, sends Arrange moves from the window, redocks, then detaches Rig and
closes its window.

**Windows.** The Mac app opens one window per show (**File › New Window**,
⌘N), and each window runs its show in its own process on its own loopback port,
as before. One Clojure runtime cannot hold two shows: user namespaces such as
`show` are global and the compiled host's isolate owns one show. So the app
keeps the processes apart (`native/macOS/ShowRegistry.swift`):

- A folder runs in one window. Opening it again selects that window, because
  two processes would autosave and restore the same show.
- The first running show owns devices and physical output. A show opened while
  another owns them is preview-only (`TOLGLOW_DESKTOP_DEVICES=none`, see
  `tolglow.desktop.launch/device-free`). It starts without `:ola`/`:artnet`
  output and with the Push 3 display, RDM, OSC, sensor OSC, clock sync and
  audio modules off. While it runs, its show owner (`show/require-devices!`)
  refuses with code `preview-only` (HTTP 409 from Studio's routes) every action
  that would open RDM (`/api/rdm/connect`, the `:rdm` module), audio input or
  audio returns, MIDI clock or Link (`/api/sync/start`), the sensor OSC listener
  or audience stage, AirPlay sharing, a REPL `connect-device!`, the Push 3
  display module, or arm output for rig calibration, photometry or fog
  calibration. Because the refusal is in the owner, a configured custom module
  or a startup action that goes through these functions is refused too, and a
  show configured to start one of these modules fails to start with that code.
  Studio greys those controls and shows the reason. Code that opens a device
  some other way (a custom module calling a transport, MIDI or Java API
  directly) is not covered. Devices go to the next show started after the owner
  stops; a running preview-only show stays preview-only.
- Each folder autosaves to its own recovery directory. Every new show model has
  the show ID `:main` and recovery files are keyed by show ID, so two folders
  would otherwise restore each other's working checkpoint. The directory is
  named by a UUID kept in the folder's `.tolglow-folder-id`, written on first
  open, so renaming or moving the folder keeps its recovery. A process holds a
  lock on its folder's directory while it runs, and the directory records the
  folder that last claimed it. A copied folder (a Finder duplicate, a backup, a
  clone of a repository that tracks the identity file) therefore gets a fresh
  identity, whether it is opened beside its original or after it; a moved or
  renamed folder keeps its identity. A folder that cannot be written
  keeps the shared directory. This applies only to Mac windows
  (`TOLGLOW_DESKTOP_WINDOW`), JVM and compiled; the iOS on-device host keeps
  the shared directory.
- On a folder's first open, and when a copy was given a new identity, Studio
  shows a note above the view: what `.tolglow-folder-id` is, that copies are
  detected and keep separate recovery, and, for a copy, which folder it was
  copied from. **OK** closes it. The same text stays in **Restore show** under
  **Show folder**, which the Mac app also opens from **File › Show Folder and
  Checkpoints…**. The REPL reads the same map from `(:folder
  (show/recovery-status runtime))`; Studio reads it from `:show-folder` in the
  show state.
- **The checkpoint from before the update.** Before per-folder recovery, every
  desktop window autosaved to the shared directory, which `lein run` and other
  hosts still use. The first time any Mac folder claims its own recovery, the
  shared directory's working and prior checkpoints are copied once, with their
  saved times, into `before-folders/` beside them, which nothing autosaves to
  (`recovery/freeze-shared!`; a lock makes the copy happen once even when two
  windows start together). A later `lein run` session therefore never appears
  under this label. Every Mac show folder offers the frozen files in **Restore
  show** as **Checkpoint from before the update** and **Previous session from
  before the update**, beside its own checkpoints, and a note above the view
  says one is waiting and when each was saved (**Review checkpoint** opens the
  dialog, **Later** hides the note).

  Nothing applies them on their own, including a folder whose `:show-state`
  restores at startup: startup restore reads only the folder's own
  `:recovery`, `:named` or `:prior` checkpoint. **Restore** loads one into this
  folder through the ordinary show restore, after a confirmation; **Dismiss**
  drops both without loading either. While one window restores or dismisses
  them it holds a lock in the frozen directory, so another window's attempt is
  refused ("Another show window is restoring or dismissing …"). When the restore
  is accepted, or on dismissal, `legacy-resolution.edn` records which folder
  took which file and the SHA-256 of the restored bytes (or of each dismissed
  file), and no folder offers them again; a refused restore releases them,
  still offered. If that record cannot be written, Studio says so after the
  restore. No file is moved or deleted. From the REPL, see
  [show files](show-files.md#the-checkpoint-from-before-per-folder-recovery).

  The frozen checkpoints are found for the show's current show ID, normally
  `:main`; after an import changes the show ID, the note follows by the next
  autosave. If an earlier build already copied the shared checkpoint into one
  folder (the one-time copy of #739, which left `offered-to-folder` beside it),
  the freeze records it as applied to that folder, so no folder offers it again.

**`.tolglow-folder-id` in git.** The file holds a random UUID and nothing else.
Copies are safe whether or not it is committed. We suggest adding it to the
show repository's `.gitignore`: the recovery it names lives only on this Mac,
and a second checkout of a repository that commits it, opened on the same Mac
while the first exists, is given a new identity and rewrites the file, which
then shows as a change. Ignoring it has one cost: removing ignored files
(`git clean -x`) or cloning afresh gives the folder a new identity, so its
earlier recovery is no longer offered there. Those files stay in
`~/Library/Application Support/Tolglow/Recovery/folders/<old id>/`, and
`show/load-show!` can load one by path.
- Before loading Studio, the window reads its show's runtime ID from
  `GET /api/identity` and binds the page to it
  (`window.tolglowStudioWindow`, `show_window.cljs`). A bound page sends that
  runtime ID with every command, which any other runtime refuses, and refuses to
  install another runtime's state. An ordinary browser tab is unbound and
  follows its server as before.

The views of one show are Studio tabs, not native window tabs: a native tab
would be another web view with its own state connection and preview engine.
The app turns off automatic window tabbing, and its menus drive Studio's tabs:
**New Tab** ⌘T, **Reopen Closed Tab** ⇧⌘T, **Close Tab** ⌥⌘W (⌘W still closes
the window and stops its show), **Show Next/Previous Tab** ⌃Tab/⌃⇧Tab. Because
the loopback port, and with it the page's storage, changes on every launch, the
app keeps each folder's tabs itself and passes them back to the page
(`FolderStore.swift`, at most 4 KB per folder). It keeps the Perform panel
layouts of #668 the same way: it passes the folder's saved `layouts` string in
`window.tolglowStudioWindow` and stores each `{type: "layouts", layouts}`
message the page posts on save (at most 64 KB per folder). The Room's quality
tier and full-light budget follow the Mac's GPU rather than the show, so the app
keeps one copy for the machine (`MachineStore` in `FolderStore.swift`, at most
1 KB), passes it as `roomView` and stores each `{type: "room-view", room-view}`
message. A show folder copied to another Mac does not carry them. The binding
script is fixed when the window opens, so tabs, layouts and the Room view each
carry a `savedAt` stamp in both copies and the page restores the newer one: a
reload keeps a save made since the window opened, and a new launch, whose page
storage is empty, restores the app's copy.

`dev/studio/view-tabs-qa.mjs` exercises tabs and two bound windows in headless
Chrome against two runtimes from a production build; the Mac menus and binding
are simulated with the same event and global the app uses.
`test/tolglow/desktop_test.clj` runs two desktop shows through
`tolglow.desktop/run-show!` and checks that each refuses the other's runtime
ID, that a failed second launch leaves the others running and that closing one
releases only its listener; it also checks every preview-only refusal, the
folder identity and lock, and that the checkpoint from before the update is
frozen once, offered, never restored at startup, and applied or dismissed
only on request by exactly one folder
(also through Studio's routes and the show's own REPL session).
`lein run -m tolglow.qa.show-folder target/show-folder` checks the folder note,
the dialog, a Studio restore read back in the REPL and a REPL dismissal seen in
an open Studio, in headless Chrome against three folder shows started the way a
Mac window starts them (`npm run studio:build` first). `native/Tests/ShowWindows` checks the registry. The
packaged app with two windows has been built but not run.

## API and lifecycle

The local Studio listens on loopback. Connected operators can use the show's
REPL and any enabled workspace, terminal or agent facilities. A LAN bind needs
either authenticated access or the explicit `:trusted-lan? true` setting.

### Connecting an iPad

Keep Studio on loopback and forward a dedicated HTTPS hostname to that listener
using a TLS reverse proxy. Preserve the public Host header. Set the following
module options in your local Tolglow configuration. Use the actual HTTPS origin
where the iPad will connect.

```clojure
:web-server {:enabled true :host "127.0.0.1" :port 8500
             :public-origin "https://lighting.example.net"
             :auth {:token-env "TOLGLOW_STUDIO_TOKEN"}}
```

Set the named environment variable to a random password of at least 24
characters before starting Tolglow. Open the public URL in Safari, sign in as
`studio` and enter that password. The browser receives an HTTP-only, same-site
session cookie for all Studio routes and WebSocket upgrades. Sessions expire
after twelve hours and restarting the listener invalidates them. For a native
client, send `Authorization: Bearer <operator token>` to the same HTTPS origin.
Keep the token out of show files and URLs.

A venue host can also terminate TLS in Jetty. Point `:tls` at a PKCS12 keystore
with a certificate the iPad trusts for the chosen hostname. Jetty uses the
configured port exclusively for HTTPS in this mode.

```clojure
:web-server {:enabled true :host "0.0.0.0" :port 8500
             :allowed-hosts ["lighting.local"]
             :auth {:token-env "TOLGLOW_STUDIO_TOKEN"}
             :tls {:keystore "/etc/tolglow/studio.p12"
                   :password-env "TOLGLOW_KEYSTORE_PASSWORD"}}
```

### Binding an external agent

An external agent such as Claude Code or an MCP bridge should not hold the
operator token. Give it a second credential instead:

```clojure
:auth {:token-env "TOLGLOW_STUDIO_TOKEN" :agent-token-env "TOLGLOW_AGENT_TOKEN"}
```

The agent token has the same 24 to 1024 character rule and must differ from
the operator token. Send it as `Authorization: Bearer <agent token>`. It
reaches only `/api/agent/tool`; every other route, both WebSocket streams
included, refuses it with 403, and it opens no browser session. The operator
token and Studio's session cookie are refused on the agent route. A listener
without `:auth` has no agent credential, so its agent route always refuses.

`GET /api/agent/tool` lists the tool declarations Chat uses. `POST` one call:

```json
{"tool": "launch_cue", "arguments": {"cue-id": "ember"},
 "session-id": "claude", "run-id": "turn-1", "command-id": "1", "expected-epoch": 0}
```

Only `tool` is required, and `arguments` must match the tool's declared
schema. The call runs through `show/dispatch-tool!` as
`{:adapter :agent :session-id "http-agent/<session-id>" :run-id <run-id>}`,
so the agent limits apply: no scheduled master or blackout, cancels only of
what that session posted, and a tighten-only lighting budget. Calls with one
`session-id` share ownership across requests. The response is the tool's
acknowledgement. A refusal, including one the show raises such as a stale
`expected-epoch` (`:code :stale-show-session`), is 422 with a `:code`.

The listener bounds agent calls. Each agent session may have one call in
flight, all sessions together four, and the agent credential may start 120
calls a minute, invalid ones included. A call over a bound gets 429 with
`:code` `agent-session-busy`, `agent-in-flight-limit` or `agent-call-budget`
(the last with `Retry-After`). Change the bounds with listener options:

```clojure
:web-server {... :agent-limits {:per-session 1 :in-flight 4 :calls 120 :window-ms 60000}}
```

#### Seeing and revoking HTTP agents

**Connections → HTTP agent credential** lists each agent session that called
`/api/agent/tool` with the credential, with its call count and last call, and
revokes the credential without a restart. Revoke asks for a second press.
From the next request on, the agent token gets 403 with `:code`
`agent-credential-revoked` on every route; a call already admitted finishes.
Operator sign-ins and sessions are unaffected. A revoked credential stays
revoked until the listener restarts, so bind agents again by restarting with a
new token in the environment variable. The REPL reads and revokes the same
credential through the listener `listen!` returned (in a configured
application, the `:web` module's value):

```clojure
(studio/agent-credential web)
;; => {:configured? true :revoked? false :revoked-at-ms nil
;;     :sessions [{:session-id "http-agent/claude" :calls 3 :first-ms … :last-ms …}]}
(studio/revoke-agent-credential! web)
```

Studio uses `GET /api/agent/credential` and `POST /api/agent/credential/revoke`,
which need the operator; the agent credential is refused there, so one agent
cannot lock out another. The status never contains the token. Studio's
**Scheduled** list names who posted each event and ramp, so an HTTP agent's
work reads as `by agent http-agent/<session>` beside the operator's own.

A cooperating client on the operator credential can also opt into agent
limits by sending `"source": {"adapter": "agent", "session-id": "<label>"}`.
The claim covers only `/api/command`, `/api/auto`, `/api/settings` and
`/api/lighting-scene`, where the client becomes
`{:adapter :agent :session-id "http/<label>"}`, and edit history, which
refuses that request. Every other route keeps the operator's rights for that
client, including REPL evaluation, definitions, import and workspaces. The
claim only gives rights up; it does not bind a client that leaves it out.
Use the agent credential to bind an agent.

For an explicitly trusted, isolated network, `:trusted-lan? true` allows an
anonymous listener, granting every connected client full operator privileges.
Browser mutations and both WebSocket upgrades check scheme, hostname and port.

Studio opens one state WebSocket for each connected tab. The first frame is a
full Transit projection. The server coalesces subsequent changes to the
configured output cadence, with a 40 Hz ceiling, and sends typed path patches
against the last acknowledged state. A reconnect or missing base requests a
fresh snapshot. The HTTP state route also serves explicit inspection requests.

Commands carry unique command IDs, `{adapter:"web",session-id}` source, runtime
identity and the current show epoch. Delayed held releases retain their original
identity, so they cannot address a replacement server process. The commands use
the shared reducer operations, not
private widget mutation functions. JSON page cells use `{x,y,cue-id}` records
because vector map keys do not round trip through JSON objects.

Definitions, rig, compositions and import/export use their documented studio
endpoints. Error responses appear in a toast or the editor validation area.
Export produces EDN; import accepts show files up to 16 MiB and returns to the new epoch. No physical output is
enabled by opening the studio. Output mode is reported by the shell.

The selected view, cue page and launch mode are portable UI preferences saved
through `/api/settings` and restored on startup. The browser restores only this
explicit whitelist, never provider credentials or editor/chat drafts. These are
server-owned show settings rather than browser local-storage state.

Application state is the re-frame app-db. `events.cljs` owns explicit event
transitions and effect descriptions; `subs.cljs` defines projections;
`views.cljs` renders Reagent components; `chat.cljs` supplies provider/chat events
and views. `interop.cljs` owns lifecycle acquisition/cleanup for two specialized
JavaScript engines: WebGL rendering and Neovim's WASM/MessagePack canvas. These
engines neither mutate application controls nor own show commands. The HTML is
only a mount point. There is no parallel vanilla JavaScript application.

Controlled form updates dispatch synchronously from input handlers, keeping
React's value/selection restoration consistent. Network operations stay in
effects. Authoring views receive bounded projections so renderer clock updates
do not redraw unrelated editors. Standard command/gesture events remain queued.

Studio navigation takes its order, titles and named Lucide icons from the shared
Reitit page routes. The sidebar and phone navigation use the same links. The
view keys Cmd/Ctrl+1–8 follow their displayed order (bare digits are Vim
counts for macros, see the action palette section). A browser can keep
Cmd/Ctrl+1–8 for switching its own tabs before Studio sees them (not yet
checked per browser); the palette and sidebar reach the same views. Short labels fit the phone bar,
while each link keeps its full accessible name. Icons ship with the application
and work offline. On phones all eight cue columns fit across the page, and the
transport includes the file controls.

## Assistant and provider connection

On the first visit, **Connect a model** puts the provider, model ID and API key
together. Open **Custom endpoint** to override a hosted provider’s URL. Choosing
**Self-hosted / compatible** shows the server endpoint immediately and makes the
API key optional. You can draft a message before saving the connection.

Run `lein run -m tolglow.qa.studio-browser assistant-layout` after building the Studio bundle to exercise first use, connection editing, a loopback model response and restored history in an isolated preview show.

Once the provider is ready, the conversation is the primary workspace. Open
**Model connection** to edit settings. **Clear saved key** appears when the
selected provider has a key. Credentials are cleared from the form on submit.
The server uses its separately configured local credential store when available,
or session memory otherwise. Only opaque references enter portable show data;
the actual keys are excluded from public configuration and exports. Saving
configuration does not call a model.

Chat uses the actual `/api/chat` SSE response. Text deltas accumulate into the
assistant message; tool starts/results appear as expandable activities. The
server owns conversation history: `/api/chat/history` restores saved conversations,
the picker selects one through `/api/chat/select`, and continued requests supply
its conversation ID rather than a client copy of previous messages. Late stream
or history responses cannot replace a newer conversation. Streaming follows the
latest message until the user scrolls up. The server supplies rig/show
context and validates every semantic tool operation. Stop aborts the stream,
which cancels future generation; it does not undo already accepted show commands.
No synthetic assistant replies or simulated model sessions are used. Provider
availability and a configured model determine whether a real conversation can run.
Restoring a show/history does not resume a generation automatically. Interrupted
conversations show their status and can be continued by sending another message.

## Connections and musical modulation

The sixth view is a status board: each adapter, device and venue service is one
row with its live state and readings, grouped under Timing, Ableton Live, Audio,
Controllers and sensors, Venue, Output and Agents. Resting the pointer on a row
peeks at its settings, clicking (or tapping) pins them open, and the pin is
remembered in that browser. The filter above the rows (`/`) narrows them by any
word in a row or its settings. Enabled switches and Connect sit on the row
itself. Row conventions: [style guide, section 11](style-guide.md#11-shared-components).

The view keeps sync pairing and audio capture explicit. Read-only opening
loads port/input lists and status. Saving a sync configuration never connects it;
Connect starts only enabled adapters, and audio capture has its own Start button.
Configured MIDI ports retain exact name guards, and missing or renamed ports need
explicit reselection. Live pairing includes bridge identity, track/clip/rack
indices, optional expected names, note-to-cue launches with musical durations,
and controller-to-parameter bounds. The selected clock reports waiting, stale,
paused or locked state without selecting a nearby player automatically. Audio
shows measured energy, timing and the host's consumed-event count. Under
**Audio input**, match **PCM channels** to the device's interleaved stream width.
Choose **Mix** to average a two-channel input, or select a number under
**Input channel**. Widths above two require a channel selection, up to 64 PCM
channels. The waveform identifies the selected channel. [Capture configuration and REPL](../src/tolglow/integrations/README.md#explicit-studio-audio-capture)

Connections subscribes to sync and capture status on the acknowledged show
socket while the page is visible. Leaving the page or hiding the document
releases that interest. Port and mixer inventories support explicit refresh.
Runtime and epoch changes invalidate callbacks and load the new configuration.
Draft pairing/mapping edits survive ordinary status refreshes. Browser checks
verified inert opening, clock source selection, actual saved pairing/mappings and
reload restoration, explicit audio input preparation and a 390 px layout. No
physical resource was started by these checks.

The live inspector provides per-parameter random motion. The global panel can
select instances, effect definitions, cues or categories, choose parameter/range
policies, and save the controller as a launchable cue. Intervals accept fractions
in beats, bars and phrases. Manual knob edits hold the parameter until resumed;
the overlay does not overwrite canonical values. Actual browser checks verified
bounded fractional-beat glides, pause/resume, manual holds, controller stop and
cue-owned controller cleanup against the real server. Active controllers and
instances were removed after the checks.

## Passive Push display route

`/push-display` mounts a separate Reagent/re-frame view at exactly 960×160. It
never initializes studio polling, keyboard/gesture listeners, WebGL or Neovim.
The display transport calls `globalThis.tolglowPushDisplay.update(view)` with a
complete snapshot; that function dispatches synchronously and flushes Reagent.
`ready` becomes true after mounting. The worker waits two animation frames before
capture. Snapshot replacement clears absent prior fields and bounds the visible
parameters, row labels and cells to eight.

The display shares pure typed presentation with the web inspector: numeric and
choice labels, booleans, enum values, colors, vectors/ranges, category tags and
musical envelope stage labels. Category colors are independent of cue swatches.
Sparkline rendering requires supplied finite samples and caps them at 256; no
fabricated animation substitutes for signal data. The display currently shows
the selected effect's eight parameters and the first cue row, not a full grid
overlay or a native Push 3 graphics implementation.

The optimized route was browser-tested at 960×160 with every supported parameter
type, real supplied samples and complete snapshot replacement. Its requests
contained only static assets: no API calls, graphics/editor imports or canvases.
The actual Node capture worker and JVM process bridge also produced PNG captures.
In this software-rendered Chromium environment, 60 capture frames measured a
median 66.8 ms and p95 73.8 ms (14.79 fps); this is local transport evidence, not
physical Push USB throughput or a performance guarantee.

## JVM console and editor lifecycle

The console button and Ctrl+backtick open a Quake-style drawer. Its Pop out action
opens `/repl?session-id=...`, sharing the named JVM session while keeping each
window's draft, stream token and editor instance separate. The standalone route
loads session snapshots without starting ordinary show polling or graphics.
Opening or restoring a session never evaluates source.

Evaluation uses the direct SSE endpoint and preserves session/runtime/epoch/run
identity on every callback. The transcript bounds history to 100 requests and
300 events per request; the JVM separately bounds source, printed values and
stdout. A data result (map, vector, set or sequence) and error data print over
several lines with the [shared printer](repl-studio-parity.md#read-a-definition-as-studio-shows-it)
inside those bounds; strings and other values print on one line as before. Persisted history restores source and final result/error. The current
window also retains streamed output when later history polls arrive. Closing the
drawer detaches its stream and polling; interruption is a separate explicit
cooperative request, not a hard-kill guarantee.

Accessible text and actual Neovim WASM share explicit buffer, selection and
current-form evaluation. Selection reads the live Neovim buffer and visual marks;
character and line selections account for UTF-8 byte columns. Block selections
are not treated as contiguous source. The current-form helper finds balanced
collections/strings around the caret while skipping line comments and character
literals; the JVM reader remains authoritative. Ctrl/Command+Enter evaluates a
selection or buffer, Shift adds current-form selection, and Ctrl/Command+Space
requests completion. Completion and documentation query already loaded JVM vars
without evaluating draft source. Named scratch buffers are saved explicitly.

Neovim workers and observers belong to the mounted console editor and stop on
unmount. Switching back to accessible text first reads its actual buffer. The
shared editor engine accepts a filename and optional cursor position; the
existing definition editor retains its original behavior. The generated WASM
artifacts are unchanged.

## Phone motion input

Connections includes an explicitly paired browser motion panel using the pinned
`@capacitor/motion` 8.0.1 adapter. Pairing creates a server source, then saves an
unarmed preview mapping. “Enable motion” requests browser motion/orientation
permission directly from the click; neither opening the view nor restoring a
show requests access. The stable browser device ID is local storage metadata.
The pairing credential lives only in an owned in-memory resource, never app-db,
portable preferences, snapshots or exported shows. A refreshed browser must pair
again before acquiring sensors.

Actual acceleration, rotation-rate and intrinsic orientation channels are
normalized to m/s², rad/s and radians. Null, nonfinite and unavailable axes remain
absent. Samples coalesce to at most 20 HTTP requests per second with only one in
flight; axes older than 250 ms are omitted. A silent desktop shows “no sensor
readings received”, with arming unavailable. This wrapper supplies neither
sensor fusion nor an absolute world pose.

Calibration records a disarmed resting position. The code-free mapping captures
a current numeric parameter's actual schema and maps ±0.7 radians of tilt into
its declared bounds. An optional accent cue uses a musical one-shot and cooldown.
Advanced EDN exposes the shared conditioning/gesture schema. Arming is a separate
operation tied to the observed acquisition session. Late arm acknowledgements
are disarmed if that session has stopped. Leaving Connections, hiding the page,
page exit and runtime replacement remove only this owner's listeners, abort its
request and request disarm; the server also expires dropped input ownership.
The explicit native OSC receiver controls do not start a socket automatically.
See [the sensor contract](sensors.md) for transport and native Watch limits.

The optimized bundle passed nine actual-browser workflows against the local
Ring/owner service: inert opening, unarmed pairing, silent-device handling,
typed mapping publication, normalized sample admission, calibrated control,
explicit stop, view-exit cleanup, and 820/390 px layouts with 44 px actions. The
motion-input workflows used explicitly labeled software `DeviceMotionEvent` and
`DeviceOrientationEvent` fixtures delivered through the real Capacitor adapter;
they do not establish physical phone availability, Safari permission behavior,
or conducting latency. No OSC receiver was opened. Console/page errors were
empty. The recorded production build compiled 145 files with zero warnings.


## Development workspace evidence

The Develop view opens paired Git worktrees and edits their files separately
from live effect definitions. Executed browser checks verified creation, exact
hash saves, actual Neovim editing, preservation of an externally changed file and
an unsaved draft, explicit conflict resolution, and paired diffs. The integrated
xterm controls an actual owned Docker PTY; opening, input and explicit shutdown
were exercised. The fixed-check fingerprint originally rejected the repository's
large documentation assets; the backend now streams hashes with a larger bounded
budget, and the integrated rerun remains a separate gate.

The development workspace manager catalog is currently **ephemeral** across
process restart. Existing worktree files remain on disk, but a fresh process does
not recover the catalog; saving/restoring a show does not currently repair this.
This is a known lifecycle gap, not a completed persistent development environment.

## Running cue controls

Each card in **Perform → In the mix** places the cue title above its state and category labels. **Detail** opens exact parameter editing, envelope controls and effect inspection. **Compact** returns to the instrument bank. Both modes edit the running cue instance.

Use **Source** beside a control to attach or edit a driver. A parameter that has a working driver can share the card’s result display. Select its name above the graph to switch between driven parameters. **Use base value** hands the parameter back to the manual control. **Resume LFO** restores the driver. The waveform picker has its own shape preview.

Compact banks fill the card width. Wider screens can place eight controls in a row. A narrower card wraps the same controls into rows. Pause, zero, release and opacity stay below the bank.

## Responsive Studio qualification

The `studio-cards` CI job checks live control and card geometry, and the `studio` job checks route navigation, each after building the production application. Their **studio-layouts-cards** and **studio-layouts** artifacts contain screenshots and CSS-pixel measurements for each tested viewport. Download the artifact from the architecture regression run to inspect a changed layout.

The page-by-page results below come from touch-enabled Chromium and desktop Chromium against a release build served by Ring. The layouts used 390 × 844, 1024 × 768 and 1440 × 900 CSS pixels.

| Workspace | Operator interaction exercised | Measured change or result |
| --- | --- | --- |
| Perform | Four simultaneous cues, horizontal compact parameters, monitor focus, schema layouts and fallbacks | The iPad focus graph grew from 155 × 68 to 213 × 83 px with all four cue cards visible. [#129](https://github.com/tolgraven/tolglow/pull/129) |
| Compose | Save and reopen sequence and macro slots with parameter overrides and musical timing | An iPad step row went from 171 to 52 px high. All four steps fit. [#140](https://github.com/tolgraven/tolglow/pull/140) |
| Rig & space | Explore, switch tools and resume path authoring with its draft intact | On the same eight-fixture show, the iPad Explore canvas grew from 486 to 818 px wide. [#140](https://github.com/tolgraven/tolglow/pull/140) |
| Connections | Observe live readings, change enrolled zones and explicitly arm the observed session | Three browser sizes received the same gateway updates, expired sessions and opt-in pulse coverage. [#142](https://github.com/tolgraven/tolglow/pull/142) |
| Assistant | Configure a provider, save and send a message through a loopback provider | The first connection’s Save action moved from y=1,147 to y=407 on phone. [#156](https://github.com/tolgraven/tolglow/pull/156) |
| Definitions | Find and load a definition, edit its WASM Neovim source and use validation and publishing | Phone Publish moved from y=1,040 to y=333. The editor grew from 332 × 350 to 348 × 456 px. [#161](https://github.com/tolgraven/tolglow/pull/161) |
| Develop | Edit a real paired workspace, inspect its Git diff and switch between tasks and source without losing a draft | The selected source first appears at y=480 on phone, down from y=2,584. [#168](https://github.com/tolgraven/tolglow/pull/168) |
| Debug | Filter and inspect events, return keyboard focus and inspect DMX output | Phone shows 10 complete event rows, up from four. The iPad shows nine, up from seven. [#163](https://github.com/tolgraven/tolglow/pull/163) |

Each linked PR includes release screenshots, an interaction recording and a reproducible browser check.

Perform also passed in Playwright’s Linux WebKit with iPhone, iPad and desktop profiles. Its iPad view displayed all four cues, a 213 × 83 px spatial monitor and eight controls on Orbital wash. The tests edited a live value, switched between its time graph and spatial view, paused and resumed the cue, opened the XYZ controls and pressed a cue long enough to open its radial menu. Touchscreen taps and keyboard input used Playwright’s input drivers. The hold used a captured mouse pointer. All three profiles had zero document overflow and zero page errors. Physical iPad Safari remains a separate check.

To check cue gestures in Chromium, run `lein run -m tolglow.qa.performance-layout target/cue-gestures gestures` after building Studio. The check holds a touch contact on a cue, opens its actions, then plays two other cues with separate contacts and cancels them both. It also holds back a real Ring launch reply while the same pointer releases and plays the pad again. The late reply ends the original instance and the next press remains live until release. A further check drops an accepted launch reply and the first release request. Studio recovers the instance by its gesture ID in the state socket and retries its exact release. The saved screenshots and instance IDs come from the preview-only show.

After `npm ci` and `npm run studio:build`, install WebKit with `npx --no-install playwright-core install --with-deps webkit`. Run `STUDIO_TEST_BROWSER=webkit lein run -m tolglow.qa.performance-layout target/webkit-perform` for the screenshots and measurements.

## Build, verification and remaining evidence

Install pinned npm dependencies with `npm ci`, then run `npm run studio:build`
for the production Shadow CLJS bundle or `npm run studio:dev` for live compilation
(`bin/studio --dev` starts it with the server). `studio:dev` runs
`dev/studio/dev-watch.mjs`: shadow-cljs watch for the studio and compute-worker
builds, which hot reloads open pages (the client connects to the page's own
host on port 9630, so LAN devices work when that port is reachable), plus
esbuild watches for the Three.js preview and the compute dispatcher, which
rebuild for the next refresh. A production build (`studio:build`) overwrites
the watch output until the next save. Server Clojure is not watched.
The `:cljs` Clojure CLI alias supplies Reagent/re-frame/Shadow dependencies. The
compiled bundle is served at `/studio/js/main.js`; generated files are not source.

The recorded sensor integration checkpoint of `npm run studio:test` runs 120 tests and 644 assertions against the actual
registered re-frame handlers and interceptors, with effects left unapplied.
Coverage includes held acknowledgement races, independent pointers, page-exit
cleanup, optimistic parameter writes, musical durations, expected versions,
runtime identity, partial projections, incomplete numeric edits, saved settings,
stale chat/history responses, typed fixture mapping and obsolete fixture-service
responses after show replacement, composition overrides, and graphical rig
pointer ownership and save acknowledgements that arrive after newer rig edits.
Additional cases cover inert Connections lifecycle and port guards, typed mapping
payloads, audio selection, modulation ranges/tokens, passive display snapshots,
patch routing drafts, waveform sampling controls, and REPL history/session guards
and form selection. Nine optimized-bundle console workflows passed against the real
JVM service, including streamed output, shared popup/session history, cooperative
interruption and actual Neovim WASM editing. These tests do not establish native
iPad keyboard or Safari behavior.
The last test build had zero warnings.

Optimized-bundle browser checks observed real cue launches and parameter changes
(including an End→ArrowLeft slider change from 1.0 to 0.999), held releases,
definition publication v1→v2→v3 with actual Neovim WASM editing, composition
playback, rig save/reload, WebGL rendering, fog plume/reset controls, grid
arrow/context keyboard access, long-press actions and no horizontal overflow at
820 px iPad and 390 px phone viewport sizes. Musical one-shots remained paused
with the transport and completed after resume. Chromium CDP touch events verified
two independent simultaneous holds and touch cancellation. A focused numeric
edit test verified typing a negative fixture position. These are Chromium checks,
not physical Safari or iPad hardware evidence.

A subsequent production-bundle pass against the restarted server verified nine
session workflows: conditional snapshots retaining all 64 cells; preference
restore after reload; the real history endpoint; generated registry pages;
code-free fixture publication, patching and removal; an uploaded OFL file with
explicit mode selection; musical response release/removal; and the 390 px fixture
layout. Six additional authoring checks verified slot overrides in actual macro
playback, fixture drag/truss keyboard placement, saved truss geometry reaching
WebGL uniforms without GL errors, UI restoration of the original rig, and the
phone plan layout. Both passes captured no console or page errors. On the eight
fixture demo, one observed full response was 14,567 bytes and idle partial
responses were 1,511 bytes; these are payload observations, not a large-rig
throughput benchmark.

The JavaScript engines, transport and worker wrapper pass `node --check` under
Node 24.22.3. A live captured-output API smoke test launched and ended a real
held Ember instance and verified the returned instance definition/parameter
schema. Assistant provider loading, input and responsive layout were checked
against the real application API; no external provider conversation was run
without configured credentials. Physical iPad Safari, MIDI devices, multi-touch
hardware and production Art-Net have not been validated by these checks.

Manual regression coverage should include: toggle and one-shot behavior;
two-pointer holds with reversed acknowledgement order; pointer cancel and tab
hide; keyboard holds; master/blackout output; copy/paste and empty-cell placement;
sequence save/run/stop; invalid definitions and conflicting versions; rig address
rejection; import epoch changes; editor switch preserving the WASM buffer;
worker failure; resize/rotation; preview context loss and zero-density fog.

## Group lighting

In **Perform → Output → Group lighting**, select a patch group or **All lights**,
adjust **Light target**, and tap **Apply target**. For a subset, choose **Custom
fixture group**, name it, and select the fixtures by name or ID. The fixture
picker lists emitters from the live rig, and existing scene groups reappear
when a saved show is opened.

The output readout comes from the committed show frame. It displays the
requested level alongside the group's actual fraction of available light and
reports when another light source or the rig's output limits prevent the
requested level. **Something different** varies the scene at the chosen
target. If a show variable sets the level, its path appears beside the reading.
Varying the look preserves that binding. **Set manual target** switches to the
chosen percentage. **Release group** gives up the scene's fixtures. Active groups have
disjoint membership.

## Composing on a touch screen

In **Compose**, select a cue and use **Add cue** to append a slot. Each row keeps its move and remove buttons beside its cue name. Open **Parameters** to override inputs or **Layer transforms** to change how this slot affects earlier heads. A sequence exposes each step's duration and musical unit. A macro launches its slots together. Each saved composition is a row: tap it to see its steps, **Edit** to change them, **Play** on the line to run it. Step lines stay on one line each from 50rem of editor width and stack into two below.

In **Rig & space**, **Explore**, **Move** and **Rotate** use the full editor width for the room. **Draw path** opens duration, playback, curve, target and publication controls beside the canvas on wide screens or below it on phones. Changing tools keeps the path draft. **Aim at surface**, **Pixel layouts** and the volume tools open their own controls. On a narrow screen, swipe the tool row or focus its buttons with Tab to reach the later tools.

After an optimized build, run `lein run -m tolglow.qa.performance-layout target/authoring-layout authoring` to start a disposable, preview-only show with the QA cues. It saves and reopens a macro, switches between sequence and macro controls, changes the rig tool and records geometry at phone, iPad and desktop sizes.

### Live parameter sources

In **Perform → Live**, each running parameter has a **Source** action. Choose a registered waveform, enter its period in beats, bars or phrases (fractions such as `3/2` work), and set its phase and output range. Color, vector, integer and choice parameters keep their own value types. Grouped XYZ controls share one source editor with an axis selector. Changes apply to the selected running instance.

Open **Beats × Cycles** in the source editor to choose how many cycles fit
across a span of beats. Select the cell at **4** beats and **3** cycles for a
period of **4/3 beats per cycle**. On a narrow screen, swipe across the grid
for more beat columns. With a keyboard, tab into the grid, move with the arrow
keys and press Enter or Space to select. **Attach LFO** or **Update LFO**
commits the draft. **Cancel** discards it. You can still type a period and
select beats, bars or phrases. Fractions such as `1/3` remain exact when you
reopen the editor. For a Pulse, **Duty** sets the fraction of each cycle spent high.

The knob still edits the base value. Editing the base or choosing **Use base value** temporarily gives it control, **Resume LFO** resumes the generator, and **Detach LFO** removes that binding. Source details also identify random controllers, live patches, Live automation, spatial inputs, response envelopes and fixture blocks when the server reports them.

Manual controls use the available strip width. A running source adds an observed result to the strip. When several parameters are driven, the monitor selector switches between them. A steady signal still drives its chart. Using the manual base or encountering a source error removes the trace when that was the only driver. Its source controls remain available. A fixture block shows the native result for the fixture named above its chart. Its source editor can select a different fixture. When the rig has no matching fixtures, the monitor reports that state. Waveform selectors always preview the registered shape. These shape previews describe the selected waveform; time histories show samples from the show.
