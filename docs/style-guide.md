# Tolglow style guide

How Studio UI, CSS and ClojureScript should be written. It is mandatory for new
and changed UI and code; existing code that breaks it is debt to fix when you
touch it, not precedent to copy.

The guide merges conventions from two of Joen's own codebases, his tolgrAVen
website and the polytope website, with what Studio already does. Each rule says
where it comes from:

- **Joen**: a rule he stated for tolglow.
- **tolgrAVen** / **polytope**: carried over from that codebase.
- **Chosen here**: the two sources disagree, or neither covers a Studio need.
  The choice and its reason are given; Joen can overrule any of these, and the
  guide changes with him.

Contents: [units](#1-units) · [tokens](#2-tokens) · [layout and breakpoints](#3-layout-and-breakpoints) ·
[controls and touch](#4-controls-and-touch) · [colour and status](#5-colour-and-status) ·
[lines and shadows](#6-lines-and-shadows) · [typography](#7-typography) · [motion](#8-motion) ·
[layers](#9-layers) · [CSS files and naming](#10-css-files-and-naming) ·
[shared components](#11-shared-components) · [keyboard and focus](#12-keyboard-and-focus) ·
[re-frame](#13-re-frame-and-reagent) · [Clojure naming and formatting](#14-clojure-naming-and-formatting) ·
[scripts](#15-scripts) · [checking UI work](#16-checking-ui-work) · [conflicts resolved](#17-conflicts-resolved)

## 1. Units

**Never `px` for sizing. Use `rem` and `em`** (Joen). As in tolgrAVen's own
rule, that covers spacing, widths, heights, font sizes, radii, gaps, media and
container query breakpoints, and inline Hiccup `:style` values; shadow offsets
and blur too (chosen here).

- `rem` for layout and anything that follows the page scale: spacing tokens,
  panel sizes, breakpoints.
- `em` for things that must follow the local font size: icons beside text
  (`1.2em`), padding inside text-sized controls (`.2em .6em`), hints
  (`.65em`), textarea limits (`40em`) (polytope, tolgrAVen).
- Viewport units where that is the point (Joen): `vw`, `vh`, `dvh`, `svh`.
  Also `%`, `fr`, `ch` and container units (`cqi`) where the size is relative
  to a parent by nature (tolgrAVen allows percentages; the rest chosen here).
  Write a `vh` line before a `dvh` line
  as the fallback (`block-size: 100vh; block-size: 100dvh;`) (tolgrAVen).
- Fluid sizes use `clamp()`/`min()` with rem bounds and a viewport middle:
  `font-size: clamp(1.5rem, 2.5vw, 2.25rem)`,
  `inline-size: min(32rem, calc(100vw - 2 * var(--space-m)))` (tolgrAVen).
- Prefer logical properties for new rules: `inline-size`, `block-size`,
  `inset`, `margin-inline`, `padding-block` (tolgrAVen).

The reason: the whole UI scales from the root font size. One `px` value stops
scaling with everything around it.

### What may stay in px

- The hairline token `--line-width-hair: 1px`, defined once in the tokens
  file. Components use the token, never a literal (polytope tolerates ≤1px
  hairlines; chosen here to confine it to one token).
- Device pixels that are not CSS layout: canvas and WebGL backing-store sizes,
  `devicePixelRatio` maths, pointer coordinates from `getBoundingClientRect`
  during a drag, and fixed hardware framebuffers such as the 960 × 160 Push
  display. Convert to `%` or a unitless custom property before the value
  reaches CSS layout where you can (chosen here).

Data-driven geometry goes in as a unitless custom property and CSS does the
unit maths: `{:style {"--t" 0.42}}` with `left: calc(var(--t) * 100%)`, rather
than `{:left (px x)}` (chosen here; tolgrAVen's runtime `css-value` helper
converts JS numbers to rem for the same reason).

### Root size

Studio's `:root` sets the font size to `87.5%`, which is 14px at the
browser default (`px-to-rem.mjs` writes a root size as a percentage). The
user's browser text size still applies, and `1rem` keeps meaning "Studio body
text", so the existing rem values keep their size (chosen here: `100%` would grow every existing rem value by
14%). All rem values in this guide are relative to that root, except the
media-query breakpoints.

The root is not rescaled per breakpoint, as tolgrAVen does; density changes
go through tokens (section 2), because Studio's panels resize independently of
the window (chosen here).

### Converting px

Studio still has thousands of px literals. Convert with the right divisor:

| Where | Divisor | Example |
| --- | --- | --- |
| Properties (`padding`, `font-size`, `width`, …) | ÷ 14 (the root) | `21px` → `1.5rem` |
| `@media` conditions | ÷ 16 (the browser's initial size) | `600px` → `37.5rem` |
| `@container` conditions in rem | ÷ 14 (the root) | `600px` → `42.86rem` |

`node dev/studio/px-to-rem.mjs <sheet.css>…` does this mechanically. It
uses these divisors and rounds away from zero to four decimals, because Chrome
truncates lengths to 1/64px, so `.2857rem` (3.9998px) lays out smaller than
4px and a long list drifts. It swaps in a token only on an exact match, uses
the `--line-width*` tokens for 1–3px borders, and leaves custom properties that
scripts read back as px numbers alone. `--check` counts the px that remain.
Check the result against the running release build with
`node dev/studio/layout-snapshot.mjs ab <origin> HEAD <sheet.css>…`. It swaps
each sheet between HEAD and the working tree inside the open page, at phone,
tablet and desktop sizes, and reports any element whose box or resolved sizes
moved. A pure unit conversion reports `identical`. Snapping to a nearby token
is a visible change, so it is done by hand and shown in screenshots.

**Gotcha**: `rem` and `em` in a `@media` condition use the browser's initial
font size (normally 16px), not `:root`, because there is no element to take
it from. In a `@container` condition, `rem` uses the root font size and `em`
the container's own. Both sources assumed a 16px root; dividing properties by
16 shrinks Studio by 12.5%.

Keep every breakpoint in the same unit, including `matchMedia` strings in
ClojureScript. A rem breakpoint moves with the browser's text-size setting
and a px one doesn't, so between them both halves of a paired rule (the
sidebar and the bottom nav, for example) apply at once. `px-to-rem.mjs
--preludes` converts breakpoints alone, and `--check` names any px one.
Write the upper side of a pair with range syntax, `(width > 37.5rem)` next to
`(max-width: 37.5rem)`: `min-width: 37.5625rem` only meets it at a 16px text
size and leaves a gap at every other.

## 2. Tokens

All design values are CSS custom properties in one file,
`resources/studio/tokens.css`, linked first in `resources/studio/index.html`.
Components use `var(--…)` and never restate a value a token covers. Sass is
not used; there is no build-time token layer (tolgrAVen keeps tokens in one
`_vars.scss` of custom properties; polytope in one `css.cljs` namespace).

One size vocabulary, `3xs xxs xs s m l xl xxl 3xl`, names every scale:
spacing, type and breakpoints (polytope).

| Step | `--space-*` | `--font-*` | Breakpoint (px) | `@media` | `@container` |
| --- | --- | --- | --- | --- | --- |
| `3xs` | `.125rem` | `.625rem` | | | |
| `xxs` | `.25rem` | `.7rem` | 400 | `25rem` | `28.57rem` |
| `xs` | `.5rem` | `.8rem` | 600 | `37.5rem` | `42.86rem` |
| `s` | `.75rem` | `.9rem` | 750 | `46.875rem` | `53.57rem` |
| `m` | `1rem` | `1rem` (body) | 900 | `56.25rem` | `64.29rem` |
| `l` | `1.5rem` | `1.15rem` | 1200 | `75rem` | `85.71rem` |
| `xl` | `2rem` | `1.5rem` | 1400 | `87.5rem` | `100rem` |
| `xxl` | `2.5rem` | `2rem` | 1600 | `100rem` | `114.29rem` |
| `3xl` | `3rem` | `2.5rem` | | | |

The two breakpoint columns name the same width at the default text size; use
the column for the kind of query you write.

Corners are straight rectangles (Joen): one near-zero `--radius` (`.0715rem`,
about a pixel at the 14px root) for every component, `--radius-round` (50%)
only for true circles such as status dots, knobs and LEDs, or `0`
(`inherit` and `var(--glass-radius)` also pass). The old
`--radius-xxs…xxl` steps alias `--radius`. `node dev/studio/radius-snap.mjs`
snaps a sheet and `--check` lists offenders; `tolglow.studio.ui.radius-test`
fails the build on any other radius. The Push 3 framebuffer
(`push-display.css`) draws the hardware display and is exempt.

- Spacing values are polytope's. Gaps default to `--space-xs`; panel padding
  to `--space-m`. An in-between value is `calc(n * var(--space-…))`, not a new
  literal (tolgrAVen).
- Type steps are chosen here, after polytope's ladder: `m` is Studio body
  text at the 1rem root, `l` and `xl` keep polytope's values. `3xs` (8.75px) is the floor: Studio's current
  6–8px labels are below it and move up when touched.
- Breakpoints are polytope's px table converted to rem. They can't be custom
  properties (CSS forbids `var()` in media conditions), so the table lives
  here and in a comment at the top of `tokens.css`.
- Spacing and size changes go through tokens: a breakpoint or pointer query
  redefines `--space-*` or `--control-h`, and components follow (tolgrAVen
  changes `--space` per breakpoint). Layout and structure changes (columns,
  tabs becoming a select) may use queries in the component.

Other token families, all in `tokens.css`: `--line-width*` (section 6),
`--bg-*`/`--fg-*`/`--status-*` (section 5), `--control-h*` (section 4),
`--duration-*`/`--ease-*` (section 8) and `--z-*` (section 9).

Component-local custom properties sit on the block and are overridden by
modifiers or `:has()` states: `.popover { --popover-width: min(32rem, 90vw) }`
(tolgrAVen).

## 3. Layout and breakpoints

- The page shell (sidebar, topbar, view frame) uses `@media` with the
  breakpoint table.
- Anything that can sit in a resizable or docked panel uses container
  queries: the panel declares `container-type: inline-size` and its contents
  use `@container (width < 53.57rem)` (the `@container` column). A component
  then switches at the same width in a narrow panel as on a narrow page
  (polytope emits a media and a container
  query for every breakpoint; with plain CSS, chosen here to pick the one that
  matches what the component lives in rather than duplicating both).
- Existing Studio breakpoints (360 to 1500px, about twenty values) convert in
  place at ÷ 16 when touched (`1180px` → `73.75rem`), and snap to the table
  when that layout is reworked (chosen here, so a unit change never shifts a
  layout by accident). Turn `max-width: 600px` / `min-width: 601px` pairs into
  range syntax, `(width <= 37.5rem)` and `(width > 37.5rem)`, rather than
  `37.5625rem`.
- Use `pointer`/`any-pointer` queries for touch sizing, never width alone: an
  iPad in landscape is wide and touch-driven.
- Grid and flex with `gap` for spacing between siblings; no margins on
  children to fake gaps.

## 4. Controls and touch

Studio runs on stage laptops, iPads and phones, so control height is a token
that follows the input device (chosen here: polytope's 1.6rem controls are
desktop-only density).

| Token | Value | Use |
| --- | --- | --- |
| `--control-h` | `2.75rem` | default buttons, inputs, selects |
| `--control-h` under `(any-pointer: coarse)` | `3.15rem` | 44px, the touch minimum (3.125rem is 43.75px at the 14px root) |
| `--control-h-dense` | `1.8rem` | dev surfaces (REPL, workspace, debug) under `(pointer: fine) and (not (any-pointer: coarse))` only |
| `--topbar-h` | `4rem` | the shell's top bar above 37.5rem; where something sticky starts below it (a phone's bar wraps, so nothing sticks under it there) |

- On coarse pointers every interactive element has at least a `--control-h`
  hit area, even when it draws smaller: pad it, or extend it with a `::before`
  pseudo-element. tolgrAVen uses a 2.5rem minimum hit area for the same
  reason. Exception: dense editing targets that can't fit (timeline
  keyframes, patchbay ports, waveform markers, canvas-drawn handles) use
  pointer slop around the target and must have a keyboard or list
  alternative.
- Live show controls (cue pads, master, blackout, faders) never use the dense
  height.
- Inputs on coarse pointers use at least `1.15rem` text (16px at the default
  root) so iOS Safari doesn't zoom on focus.
- The shared form-element base, from polytope: `display: inline-flex;
  align-items: center; min-block-size: var(--control-h); padding: 0 .55em;
  border-radius: var(--radius); appearance: none; text-overflow: ellipsis`.
  One shared select chevron with a fixed inset.

## 5. Colour and status

### Surfaces and text

Semantic ladders map onto the palette; components only use the semantic
names (tolgrAVen's `--bg-0..6`/`--fg-0..6`; polytope's `:bg :bg-2 :bg-3` and
`:fg :fg-dim :fg-faint` are the same idea).

- `--bg-0` page, `--bg-1` sidebar, `--bg-2` panel, `--bg-3` raised
  (popups, cards), `--bg-4` hover, `--bg-5` selected, `--bg-6` strongest.
- `--fg-0` full emphasis text, `--fg-2` secondary, `--fg-4` muted,
  `--fg-6` faint. Half steps are allowed if needed.
- `--line-color` for rules and outlines.
- The existing names alias the ladder until they are migrated: `--bg` is
  `--bg-0`, `--sidebar` `--bg-1`, `--panel` `--bg-2`, `--raised` `--bg-3`,
  `--text` `--fg-0`, `--muted` `--fg-4`, `--line` `--line-color`.
- No raw hex in component rules. Two exceptions: content colours that come
  from data (a cue's `--cue-color`, a fixture colour) and the palette files
  themselves.
- Two palettes feed the same semantic names: live show surfaces use Studio's
  green palette; development surfaces (REPL, workspace, terminal) are scoped
  to Bruvbox in `bruvbox.css`. Studio half does this today: `bruvbox.css`
  overrides only `--line --text --muted --accent --danger` and sets panel
  backgrounds directly.
- A custom property that uses `var()` is resolved where it is declared, so a
  scoped override of `--fg-0` does not reach `--text: var(--fg-0)` declared on
  `:root`. Therefore each palette scope declares the whole ladder, and every
  derived token (aliases, `--status-*-bg`, shadows that mix colours) is
  declared on one selector list covering all scopes,
  `:root, #repl-console, .workspace-view, .studio-terminal { … }`, so it
  recomputes inside each scope.
- Dark only for now. Tokens are defined so a light theme can later be a
  `[data-theme]` override of the same names (tolgrAVen) without touching
  components.
- Transparency with `color-mix(in srgb, var(--bg-2) 92%, transparent)` and
  space-separated `rgb(0 0 0 / 35%)` (tolgrAVen).

### Status

Every shared component takes a status, and status tints bg, text and outline
consistently (polytope). Statuses and their source colour:

| Status | Colour | Meaning in Studio |
| --- | --- | --- |
| `active` | `--accent` | selected, armed for editing, focus of attention |
| `running` | aqua | a cue, agent or process is live |
| `success` | green | committed, connected |
| `info` | blue | neutral notice |
| `warning` | yellow | degraded, stale, needs a look |
| `error` | red (`--danger`) | refused, failed, disconnected |
| `closed` | purple | retired, ended, archived |
| `faint` | `--fg-6` | disabled-looking but present |

Each status defines `--status-<s>` (the colour), `--status-<s>-bg`
(`color-mix` of the colour into `--bg-2`: 5% at rest, 20% hover, 40% pressed,
polytope's steps) and `--status-<s>-line`. In ClojureScript a status is a
`:status` keyword on the component; `tolglow.studio.ui.status` turns it into
the class `status--<s>` (`with-status`, `<status-badge>`), and `status.css`
maps that class to local `--s`, `--s-bg`, `--s-bg-hover`, `--s-bg-pressed`
and `--s-line`, so the component's rules read those and need no per-status
rule. Domain states keep their own attribute (`data-status="silent"`) and the
view maps them to a status.

Each palette must keep the eight statuses distinguishable side by side. In
the live palette `--accent` is itself a pale green, so `success` there needs
a clearly different hue or lightness; check them next to each other when
defining them.

Safety-relevant states (blackout engaged, output armed, a disconnected
output) use a solid fill, never a 5% tint: the operator must see them from
across a dark room (chosen here; the current blackout button already does it).

## 6. Lines and shadows

- Lines are tokens: `--line-width-hair` (1px), `--line-width` and
  `--line-width-lg` derived from it with `calc()`
  (tolgrAVen's `--line-width-*` family). `border: var(--line-width-hair) solid
  var(--line-color)`.
- A state change must not change layout. Hover, focus, selected and status
  outlines are inset `box-shadow`s, or a border whose width never changes
  (polytope draws nearly all outlines as shadows for this reason). Chosen
  here: plain borders are fine for static structure, shadows for anything
  that changes state.
- Shadow levels, from polytope: `thin` (hairline inset, default control
  outline), `thin-hl` (thin plus soft glow, hover), `box` (ring), `thick`
  (ring, glow and drop: cards, tooltips), `fat` (hairline and large soft drop:
  popups, palette, dialogs), `inset` (pressed). Define them as
  `--shadow-<level>` tokens, offsets and blur in rem.

## 7. Typography

- Keep Studio's family: `Inter, ui-sans-serif, -apple-system,
  BlinkMacSystemFont, "Segoe UI", sans-serif`. Monospace:
  `ui-monospace, SFMono-Regular, Menlo, Consolas, monospace`, with the bundled
  Symbols Nerd Font as the terminal fallback (chosen here: tolgrAVen self-hosts
  Open Sans and polytope uses the system stack; Studio already ships with
  neither and needs no new font).
- Headings `font-weight: 500` (polytope and current Studio; tolgrAVen uses
  600) and `line-height: 1.2` (current Studio; polytope uses 1).
- Live numbers (BPM, levels, DMX values, timecode) use
  `font-variant-numeric: tabular-nums` so they don't jitter.
- Small and meta text is an `em` fraction of its container where it rides
  inside a component, a `--font-*` step otherwise.

## 8. Motion

| Token | Value | Use |
| --- | --- | --- |
| `--ease-out` | `cubic-bezier(0.22, 1, 0.36, 1)` | default easing (tolgrAVen) |
| `--duration-fast` | `100ms` | popups, tooltips, palette open (polytope) |
| `--duration` | `180ms` | colour, opacity, shadow, scale (tolgrAVen 160–220ms) |
| `--duration-slow` | `420ms` | size and position (tolgrAVen) |
| `--duration-data` | per use | smoothing of live data (meters, beat pulse); not reduced |

- List every transitioned property; never `transition: all` (tolgrAVen).
- `tokens.css` sets `--duration-fast`, `--duration` and `--duration-slow` to
  `0.01ms` under `prefers-reduced-motion: reduce`, so anything built on them
  complies automatically and `transitionend` still fires. A literal duration
  needs its own reduced-motion override (tolgrAVen overrides every motion;
  chosen here to do it once in tokens).
- Feedback for live control (a cue pad lighting up when its cue starts,
  blackout, a held gesture) is immediate or at most `--duration-fast`. An
  operator must never wait on decoration to see show state (chosen here).
- Data visualisation driven by show state (beat pulse, meters, the Room
  preview) is not decorative motion; it keeps running under reduced motion but
  avoids large movement.
- Enter animations use `@starting-style` and `transition-behavior:
  allow-discrete`; content that is already visible never replays its entry
  animation on restore or reconnect (tolgrAVen).

## 9. Layers

z-index values come from tokens, never literals (polytope left this as a
TODO; chosen here):

`--z-base: 0` · `--z-raised: 1` · `--z-sticky: 10` · `--z-sidebar: 20` ·
`--z-overlay: 50` · `--z-toast: 100`

Popovers, menus, tooltips, the command palette and dialogs use the browser
top layer (the Popover API, `<dialog>`) and need no z-index. Prefer the top
layer to a z-index fight. Two rules for a live console (chosen here):

- `showModal()` makes the rest of the page inert, so blackout, master and cue
  pads stop responding. On live surfaces use non-modal `dialog.show()` or a
  popover; reserve `showModal()` for destructive confirmations that are
  quick to dismiss. Studio already calls `showModal()` in `checkpoints.cljs`,
  `operator_history.cljs` and `views.cljs`; review those when touched.
- Anything in the top layer covers every z-index, `--z-toast` included. A
  safety notice (output lost, disconnected) is a `popover="manual"` shown
  after the dialog, so it stacks above it.

## 10. CSS files and naming

- Plain CSS, one file per feature in `resources/studio/<feature>.css`, plus
  `tokens.css` and the palette files (Studio's current structure; polytope's
  Stylefy CSS-in-ClojureScript is not adopted: Studio already has ~50 sheets,
  and generating styles at runtime costs time on a live control surface).
- New components use BEM-ish classes: block `.cue-pad`, element
  `.cue-pad__label`, modifier `.cue-pad--running` (tolgrAVen).
- One declaration per line in new rules (chosen here), properties in
  alphabetical order (tolgrAVen). Don't add to the minified one-line rules in
  `styles.css` and the older sheets; when you change one of those rules, move
  it into its feature file in the readable format. Moving a rule changes its
  place in the cascade (`styles.css` loads first), so check the selectors that
  override it, or keep it in a sheet at the same load position.
- Comments explain why a value exists, frankly (tolgrAVen).
- Modern CSS with progressive enhancement is welcome: `:has()`,
  `@container`, `@starting-style`, `@property`, individual `translate`/`scale`,
  anchor positioning behind `@supports` (tolgrAVen). Check it on iPad Safari.
- Inline `:style` only for data-driven values, preferably as custom
  properties (section 1). Static styling goes in the sheet.

## 11. Shared components

Shared primitives live under `src/studio/tolglow/studio/ui/` (new; create it
with the first primitive), grouped by type
(`controls`, `inputs`, `overlays`, `layout`), and are required from their
owning namespace directly, with no re-export shims (tolgrAVen's
`components/ui/`). A feature never restyles a primitive locally; it adds a
variant to the primitive.

- **Signature**: an optional leading options map, then children:
  `[<button> "Save"]` and `[<button> {:status :active} "Save"]` both work.
  Options include `:status`, `:class` (added classes) and `:props` (DOM
  attributes merged last). Boolean options end in `?` (`:disabled?`
  `:pressed?` `:portal?`); enumerations are keywords (`:dir`, `:group-pos`)
  (polytope's spec-map protocol, with `:class` in place of its `:css`).
- **Buttons**: one button with status variants and a joined group that zeroes
  inner radii by `:group-pos` (polytope). Toggles carry `aria-pressed`. A
  disabled button that needs its tooltip uses `aria-disabled="true"` and
  ignores clicks, rather than polytope's removal of the handler, so it stays
  focusable and announced (chosen here).
- **Bars**: a control in a bar (the top bar above the phone breakpoint, the
  view tab strip, the Develop bars) is a square segment that fills the bar from its top line to its
  bottom line, with no top or bottom border (Joen). Neighbours share one
  hairline, and a selected tab is the filled segment with an accent line along
  its foot (chosen here). See `shell-bars.css` and `view-tabs.css`.
- **Fields**: one field component owns label placement for every input.
  Inputs declare when they commit with `:change-type`: `:change` on every
  edit (sliders, live parameters), `:blur`, or `:blur-or-timeout` (blur or a
  300ms pause, the default for text) (polytope).
- **Popup**: one popup primitive under tooltips, dropdowns and menus, with
  placement (`:dir`), flip or shrink on overflow and an optional arrow
  (polytope's `<popup>`), on the native Popover API or `<dialog>`. Escape and
  an outside click close it; focus returns to the opener (tolgrAVen).
- **Pickers** (Joen, 2026-12-08: our own dropdowns, not the browser's;
  #1538): a single-choice picker is a plain `[:select …]`. Views write
  nothing else. `tolglow.studio.ui.dropdown/install!` (called once per page
  in `core/init!`) replaces only the browser's menu: the `<select>` stays
  the control, the value, the label target and what browser checks drive
  with `selectOption`; a press, a key or a hover opens our list under it,
  and choosing fires the same `input` and `change` the browser would.
  `dropdown.css` holds both halves (chosen here unless noted):
  - *The control*: one inset for every select (`--control-pad-x`, chevron
    room on the right; `!important`, because feature sheets used seven).
    Height and text size are still the feature sheet's: give a picker the
    height and text size of the controls beside it (`dropdown.css` does
    that for the two bar pickers that were short, Widgets and Overlay), and
    a picker in a form grid never stretches with its row. Do not set
    `padding` on a select in a feature sheet.
  - *The list*: flush under the control (above when there is more room),
    at least as wide, never past the viewport and never taller than 60% of
    it, scrolls inside when long, chosen option in view. Glass surface
    (without the refraction map: lists open too often to pay for it);
    option text starts where the control's value does. The chosen option
    has an accent edge; the highlight, a filled row, follows keys and
    pointer alike. Option rows are `--control-h` on touch.
  - *Keys* (the ARIA select-only combobox pattern): arrows, Home, End and
    Page keys move the highlight, typing jumps to a label, Enter or Space
    choose, Escape cancels, Tab chooses and moves on. Focus stays on the
    select. Pressing the control and releasing on an option chooses too.
  - *Assistive tech*: the list is a named `listbox`, groups are named
    `group`s, and the select points at the list and the highlighted option
    (`aria-controls`, `aria-activedescendant`). Chromium does not let an
    author set the expanded state of a native select, so that one stays
    the browser's. Not yet tried with a screen reader.
  - *Hover* (an experiment Joen asked for): on a mouse the list opens once
    the pointer has rested still on the control for 200 ms and closes
    260 ms after it has left control and list; a press pins it. Choosing
    always takes a click, and a hover-opened list takes no click for its
    first 350 ms: a click already on its way to the control the list now
    covers closes the list and changes nothing. Hover opens nothing inside
    a row that is only peeking. Stored per browser
    (`tolglow.dropdown-hover`), toggled by the "Open dropdowns on hover"
    action.
  - Left to the browser: `multiple` and `size` selects, and anything under
    `data-native`. Inside a modal `<dialog>` or an open popover the list is
    appended there, since a press outside either would be lost or close
    it. Disabled selects, by themselves or by a `<fieldset disabled>`,
    open nothing.
  - It is a DOM enhancer, not a component, on purpose: 220 selects in the
    views keep working unchanged, and no application state lives in it.
    A pop-out window calls `dropdown/install!` on its own document
    (`panel_window.cljs`, `room_window.cljs`).
  - Check with `bin/studio-qa dropdown` (`dev/studio/dropdown-qa.mjs`).
- **Glass**: translucent overlay surfaces use `.glass` (`glass.css`, tokens
  `--glass-*` in `tokens.css`) or `tolglow.studio.ui.glass`: `[<glass> {:variant
  :clear|:solid} …]`, or `glass/attach!` on an element a component already
  owns (call its return value on unmount). Everywhere it is a tint over a
  blurred, saturated backdrop with a hairline, a top rim highlight and a light
  shadow; on Chromium it also refracts through the bezel (an SVG displacement
  map as `backdrop-filter: url(#…)`, after kube.io's liquid glass), which no
  other engine supports. Tiny radius (`--radius`). Reduced transparency
  makes it opaque. Tune tokens on `/lab/glass`, which also times map draws
  and frames against the blur fallback (chosen here; Joen asked for the
  liquid glass look on popups).
- **Tooltips**: `--font-xs`, `--shadow-thick`, mounted only while hovered or
  focused, listeners released on exit (tolgrAVen, polytope).
- **Tabs**: underline tabs with the active indicator sliding between tabs; a
  segmented control or select below a breakpoint (polytope's
  `<responsive-button-tabs>`). Tabs that belong to a panel fuse to it.
- **Panes**: resizable panes have an invisible hit area with a hairline that
  fades in on hover or drag, and persist their size as a device preference
  (polytope).
- **Collapsible side panels** (Joen): a side panel collapses and expands by
  itself with the available width, the user can override it by hand, and
  the override persists. State per panel id is `{:auto <from width>,
  :override nil|:open|:collapsed}` and the panel shows `(or override auto)`.
  A manual toggle sets `:override`; when the override equals `:auto` it is
  cleared, so automatic behaviour resumes. Only `:override` is persisted,
  through one device-preference effect: browser local storage under a
  `tolglow.studio.*` key today, like panel layouts, and whatever store the
  native app host provides there (SQLite or a JSON file). `:auto` comes from
  the container's width, measured with a ResizeObserver against the
  breakpoint table, not from the window. Collapsed is a slim icon rail, never
  hidden: labels hide, icons grow to about `1.33em`, the logo switches to its
  icon-only form and section titles may abbreviate. Width animates at
  `--duration-fast` and closing gets a `:closing?` step so it can animate.
  The panel's collapsed state is passed down as a `:collapsed?` prop, not
  subscribed to by each child, and the width observer writes only when the
  state changes.
  Provenance: Joen built the automatic collapse in polytope (2024, later
  removed in a navbar rewrite): a ResizeObserver set `narrow?` at 800px or
  less and the rail went from 11rem to 2.8rem over 0.15s. Its effective value
  was `(or manual-collapsed? narrow?)`, so a narrow window could not be forced
  open, and nothing was persisted. The tri-state override fixes both (chosen
  here).
- **Rows** (Joen asked for compact items that open on hover as well as
  click, and a filter box at the top; the details are chosen here): a view
  below Perform's fold is a sheet of rows, not a stack of panels.
  `tolglow.studio.ui.row`, styled by `rows.css`:
  `[row/row {:id "connections/midi" :title "MIDI" :status :success
  :values [["port" "Push 3"]] :control [...]} body…]`.
  - A closed row is one line: a status square, the title, one to three live
    values and at most one inline control (the thing done most often:
    Enabled, Connect). Values are readings, never inputs. The square is
    filled for a `--status-*` state (`:status`) and hollow in the item's own
    colour (`:swatch`); no square means the row has no state to report.
  - **Hover peeks, click pins.** With a mouse, resting on a row for a
    quarter of a second shows its body as an overlay under the row; nothing moves.
    Until then the body is not hit-testable, so a pointer passing over rows
    never clicks a control it cannot see. Clicking the head, or using
    anything inside a peek, pins the body open in place, where it pushes
    down only its own column. Touch has no peek: a tap
    pins. Pins are a device preference (`tolglow.rows-open` in local storage).
  - A body holds the settings without chrome of their own: no nested panel,
    border or repeated heading. Existing forms get `:body-class` rather than a
    wrapper.
  - Rows sit in `[row/group {:id … :title …} rows…]` and groups in
    `[row/columns [groups…] [groups…]]`. Columns are explicit; balanced CSS
    columns reshuffle groups whenever a row opens.
  - `[row/view-filter {:placeholder "Filter …"}]` goes in the view heading.
    `/` focuses it (the registered `:studio/filter` action), Escape clears
    it. It matches every word against a row's whole text, closed body
    included, and hides rows and empty groups; it never changes what is
    pinned. A picker counts by what it is set to, not by its other
    choices.
  - On a view with its own sticky heading and phone tabs (Perform), the
    filter folds to its icon beside the tabs on a phone and takes a line
    only while it has focus or a query (`perform-rows.css`).
  - A body that reads something only while it is looked at takes
    `:on-peek` (pointer enters the row) and asks `row/pinned?` in its
    events (Rehearse polls its status that way). Other bodies stay
    mounted while closed, so a peek has something to show and the filter
    can match their text.
  - A body that is costly to keep rendered takes `:lazy? true`: it mounts
    only while the row is pinned or the pointer is on it, and the filter
    matches that row by its line alone (Parameter motion).
  - A row's line is one clipped line. A sentence the operator must be able
    to read in full (a failure, a status with a name in it) goes in the
    body; the line names the state in a word or two.
  - Converted so far: Connections, Perform below the board (Mix,
    Autonomy, Output, Tools), Rig & space below the 3D editor and
    Compose. A converted panel keeps its feature sheet; its old card
    class goes on `:body-class`, and the view's sheet (`perform-rows.css`,
    `rig-rows.css`, `compose-rows.css`) removes the card's margin, padding
    and heading.
    When the feature sheet lays the card out itself (`display: grid`, a
    gap, rules hanging off its id), keep that class or id on a wrapper
    inside the body instead: a row body is a block that the row shows,
    hides and scrolls, so its `display` and `overflow` are the row's.
  - A group with no rows says so in one `p.row-group__empty` line that
    names how to add the first one.
  - A row can be one item of a list (a fixture, a truss): its id carries
    the item's id (`rig/fixture/<id>`), its line the facts you scan the
    list for (address span, position), its body the item's fields. What
    adds an item is the group's `:action`, at the end of the group heading.
  - When items share one editor (Compose has one draft composition, one
    chain being edited), the editor sits inside the row of the item it
    edits and the other rows show what they hold, read only, with one
    **Edit** button. Such a row's body starts with
    `[row/hold id editing?]`: each time the editor arrives it pins the row
    and brings it into view, whoever caused that (Edit, a first save that
    gives a new item its row, another session's save). Don't pin from the
    events instead; an editor must never sit in a closed row. A draft that
    has no item yet gets a row of its own (`compose/draft`), open by
    default; the event that starts one reveals it
    (`:row/reveal [id "selector to focus"]`). What a change did goes in a
    `p.row-group__note` after the group's rows when the change can remove
    the row it was made in.
  - A row id built from data spells that part with `row/id-part`
    (`compose/composition/<id-part>`), so identifiers that differ only in
    punctuation stay different elements.
  - When the detail needs more room than a row body (a code editor), the
    list is rows that select: `:on-select` makes a click or tap load the
    item into a detail pane instead of pinning, `:current? true` marks the
    row whose detail is showing (accent on its leading edge,
    `aria-current`), and the body is a read-only peek that lets the
    pointer through to the rows it covers. Such rows are `:lazy?` (the
    peek is built on hover, from data the show does not fully validate,
    so build it defensively) and give the filter their words with
    `:keywords`; the last rows of a list that ends the page take
    `:peek-up?` (`row/peek-up?`). What the detail holds without being an
    item yet (a new definition) is a row of its own, so there is always a
    current row and a way back to unsaved work. Definitions is
    built this way: `.definitions` puts the pane beside the list from
    45rem, sticky under the top bar (`--topbar-h`), and below the list on
    a phone, where the list scrolls inside a few rows' height (so the
    detail starts on the first screen) and the event that loads an
    item ends with `:row/reveal-detail [detail-id list-id]` so the pane
    comes into view.
    One detail pane, one current row.
  - A peek stays flat (no height) until its delay has run. An unseen peek
    under the page's last row otherwise makes the page longer, and
    scrolling into that stretch moves the row from under the pointer.
  - Browser checks that drive controls inside rows pin every row first:
    `localStorage.setItem('tolglow.rows-open', '{"*":true}')` in an init
    script (`dev/studio/rows-qa.mjs` covers the closed behaviour itself).
- **Terminals**: the xterm theme derives from the palette's code colours
  with a transparent background, so the surface shows through (polytope).
- **States from data**: render loading, empty, failed and stale states from
  data, and tell them apart: pending, loaded but empty, failed, cached
  (tolgrAVen). A backend refusal is a visible outcome (Studio rule).

## 12. Keyboard and focus

- Focus rings only on `:focus-visible`, in rem:
  `outline: .125rem solid var(--accent); outline-offset: .125rem` (chosen
  here, between tolgrAVen's `.1rem` in `--fg-2` and polytope's 1px accent
  ring).
- Every control has an accessible label and a keyboard path (Studio rule,
  [resources/studio/AGENTS.md](../resources/studio/AGENTS.md)).
- Shortcuts are registered actions, not ad hoc listeners; see the action
  registry (#1326). Cmd-K / Ctrl-K (and Shift-Shift, per #1326) opens the
  command palette with grouped, context-filtered, fuzzy-matched actions and
  hotkey hints on each row (polytope, which never finished the hints). While
  a terminal or Neovim surface has focus, it keeps its keys (Ctrl-K is
  kill-line there); only Cmd-K and Shift-Shift reach the palette.
- In inputs: Enter submits, Cmd/Ctrl-Enter submits multi-line, Escape cancels
  (polytope).
- Terminals detach with Ctrl-P then Ctrl-Q, with a faint hint line; any other
  key after Ctrl-P passes both keys through (polytope's CLI, Docker's
  convention).
- Menus: arrows move, Enter/Space open, Escape closes, Tab leaves and closes
  (polytope).
- Global listeners are added once and paired with their removal in the same
  owner (polytope, and the Studio teardown rule).

## 13. re-frame and Reagent

These add to [src/studio/AGENTS.md](../src/studio/AGENTS.md), which wins where
it is more specific.

- Flow is traceable: Hiccup event → registered event → app-db or effect →
  subscription → Hiccup (tolgrAVen).
- Views read state only through subscriptions. Event-db handlers and
  subscription computations are pure; IO, timers, storage, clipboard and focus
  live in registered effects and coeffects. Delays use `:dispatch-later`, not
  timers in views (tolgrAVen).
- Layer-2/3 subscriptions compose inputs with `:<-` instead of filtering a
  broad subscription in render (tolgrAVen).
- No mirrored stores: local ratoms only for transient view state such as a
  hover flag. The one sanctioned exception is Studio's high-rate frame lanes,
  which install outside app-db by design (`frame_stream.cljs`).
- React owns the DOM: no `innerHTML`, `appendChild` or imperative class or
  style changes outside an owned interop adapter (tolgrAVen).
- Convert JS payloads to Clojure data once at the boundary (tolgrAVen).
- **Event and subscription names**: new ones are simple keywords named by
  module, `:fixtures/select`, `:workspace/refresh`, not `::`-qualified
  (tolgrAVen). Studio currently mixes both (~420 `::` event and subscription
  registrations); leave
  existing names alone unless you are already changing their callers.
  Reason: a `::` keyword's identity follows the file name, so moving code
  silently renames events, and `:module/x` greps across the app.

## 14. Clojure naming and formatting

Applies to Clojure, ClojureScript and CLJC.

- kebab-case, 2-space indent, namespaces match paths, a blank line between
  top-level definitions (`lein check-definition-spacing`).
- Components are `<kebab-name>` and are used as `[<name> …]`, never called as
  functions (both sources). New components use it; existing `foo-view`/
  `foo-panel` names are renamed only when a file is substantially rewritten.
- `*foo` for derefables: atoms, ratoms, subscriptions (`*open?`, `*cursor`)
  (both sources).
- `foo!` for functions with side effects (`close!`, `start-demo!`).
  `!foo` only for frontend functions whose effect lands on the backend or a
  device (`!fetch-show`) (tolgrAVen's meaning; polytope uses the `!` prefix for
  all side effects, chosen here to keep Clojure's suffix convention for the
  general case).
- `foo?` for predicates and booleans, map keys included (`:sent? true`).
- Constants and keys carry their unit: `fade-ms`, `length-beats`,
  `rate-hz`, `width-rem` (polytope; matches the musical-units rule in
  [AGENTS.md](../AGENTS.md)).
- Schemas keep the repository's kebab-case `-schema` names
  (`unit-schema`), not polytope's PascalCase `PopupSpec` (chosen here, for
  consistency with existing code).
- In `let`, never shadow a binding with its transformed value; use `x'`,
  `x''` (tolgrAVen).
- Maps go on one line only if they fit, with commas between entries
  (`{:show? true, :sent? false}`); otherwise one entry per line. Never
  several entries on one line of a multi-line map (both sources). Align the
  values (polytope; tolgrAVen aligns keys, chosen here to follow polytope).
  Nothing checks this yet: the repository has no cljfmt configuration.
- Public definitions get a docstring. `;; NOTE:` explains, `;; TODO:` names
  the issue (polytope).
- Check that a symbol exists before referencing it; don't assume from
  context (tolgrAVen).

## 15. Scripts

From polytope's toolchain scripts, consistent with [bin/AGENTS.md](../bin/AGENTS.md):

- Bash strict mode, a one-line header comment saying what the script does,
  paths resolved from the script's location.
- Every setup step is idempotent, so rerunning a setup script (and `make
  init`, once the GraalVM bootstrap brings it) is safe; downloads are pinned by version and checksum and cached.
- Shared helpers (logging, `trace`, failing loudly) live in one sourced
  library rather than being copied between scripts.

## 16. Checking UI work

- Check every UI change at phone, iPad and desktop widths, narrow and wide:
  outer margins, inner padding on every edge, spacing between controls,
  alignment and balance. Passing geometry tests is not enough (tolgrAVen; the
  widths are Studio's existing rule).
- Run the design skills (chosen here at Joen's request): `frontend-design` before building,
  `design-system` for shared components and tokens, and `design-critique`
  on full-page screenshots of every view the change touches, desktop and
  phone, scrolled to the bottom (Playwright `fullPage: true`; the page
  scrolls the document). Below the first screen is where spacing breaks
  unseen (#1449).
- Screenshots go in the PR, embedded, never in a new folder in the repo
  (Joen). The REST API can't upload attachments, so commit the PNGs under
  `pr-assets/<PR>/` on the PR branch, delete them in the next commit, push
  both together, and embed
  `https://github.com/tolgraven/tolglow/blob/<add-sha>/pr-assets/<PR>/x.png?raw=true`
  in the PR body. The squash merge leaves nothing behind.
- Check the console, cold load, reconnect, and the failure, empty and retry
  states.
- Search the diff for new `px`, raw hex colours, literal z-index and literal
  durations before opening the PR.
- Keep this guide current in the same PR that changes a convention.

## 17. Conflicts resolved

| Topic | tolgrAVen | polytope | Chosen | Why |
| --- | --- | --- | --- | --- |
| Spacing names | `--space`, `--space-lg`, `calc()` multiples | `:3xs…:3xl` keywords | `--space-3xs…3xl`, `calc()` for in-betweens | one vocabulary across spacing, type and breakpoints |
| Responsive scaling | change root size and tokens per breakpoint | fixed tokens, media + container queries | tokens change per breakpoint and pointer; container queries inside panels | Studio panels resize independently of the page |
| Root size | rem from a scaled root | 16px root, body `.85rem` | root `87.5%`, body `1rem` | keeps Studio's existing rem values the same size |
| Control height | 2.5rem minimum hit area | 1.6rem dense controls | `--control-h` by pointer; dense only on dev surfaces with a fine pointer | Studio is played on touch screens |
| Outlines | bordered lines as a motif | box-shadow hairlines | borders for static structure, shadows for state | no layout shift on state change, lines still available |
| Colour roles | `--bg-0..6`, `--fg-0..6`, Bruvbox accents | semantic theme map with `:status` | the tolgrAVen ladder plus polytope's status set | ladder fits plain CSS; status tints keep components consistent |
| Styling technology | SCSS files | Stylefy CSS-in-ClojureScript | plain CSS files with custom properties | Studio's existing sheets; no runtime style generation |
| Motion | 160–220ms, 420ms, expo ease-out | 100–300ms, `ease-out` | tolgrAVen's ease and durations, polytope's 100ms for popups | shared tokens, reduced motion handled once |
| Side-effect naming | `foo!`; `!foo` for backend effects | `!foo` for all side effects | `foo!`; `!foo` for backend or device effects | Clojure's suffix convention plus a marker for remote effects |
| Headings | weight 600 | weight 500 | 500 | matches current Studio |
| Fonts | self-hosted Open Sans | system stack | keep Studio's Inter/system stack | no new font to ship |
| z-index | ad hoc | ad hoc (TODO) | `--z-*` tokens and the top layer | polytope flagged it as debt |
| Commit messages | `scope: summary` | — | keep tolglow's sentence-style subjects with issue numbers | consistent with the repository history |

### Not adopted

Conventions from the sources this guide leaves out on purpose:

- polytope's `path$` database paths and `db/sub$`: re-frame events and
  subscriptions already own app-db paths in Studio.
- polytope's fixed section banners (`;;;; Schemas ;;;;`), 80-column limit
  and cljfmt-as-truth: tolglow has no formatter configuration; match the
  file you are in.
- tolgrAVen's `foo-` suffix for vars holding keywords: unused in tolglow.
- tolgrAVen's sectioned app-db with per-module Malli schemas validated on
  change: Studio's projection and frame-lane model
  ([src/studio/AGENTS.md](../src/studio/AGENTS.md)) governs app-db shape.
- tolgrAVen's root font scaling per breakpoint (section 1).
- A light theme, for now (section 5).

Adopted from tolgrAVen without a section of their own: hooks, Suspense, memo
and portals only with a stated concrete need noted beside the code; missing
configuration for one feature fails in that feature with its own error and
retry, never gating the shell; `--opacity-regular` (.4) and
`--opacity-faint` (.2) tokens; `color-scheme: dark` on `:root` (Studio
already sets it) so native controls match.
