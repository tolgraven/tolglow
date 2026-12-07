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

**Never `px` for sizing. Use `rem` and `em`** (Joen). That covers spacing,
widths, heights, font sizes, radii, gaps, shadow offsets and blur, media and
container query breakpoints, and inline Hiccup `:style` values.

- `rem` for layout and anything that follows the page scale: spacing tokens,
  panel sizes, breakpoints.
- `em` for things that must follow the local font size: icons beside text
  (`1.2em`), padding inside text-sized controls (`.2em .6em`), hints
  (`.65em`), textarea limits (`40em`) (polytope, tolgrAVen).
- Viewport and container units where that is the point (Joen): `vw`, `vh`,
  `dvh`, `svh`, `cqi`, `%`, `fr`, `ch`. Write a `vh` line before a `dvh` line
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

Studio's `:root` sets the font size; today it is `14px`. Migrate it to
`87.5%` (14px at the browser default) so the user's browser text size still
applies, and keep `1rem` meaning "Studio body text" so the existing rem values
keep their size (chosen here: `100%` would grow every existing rem value by
14%). All rem values in this guide are relative to that root.

**Gotcha**: `rem` and `em` inside a `@media` condition use the browser's
initial font size (normally 16px), not `:root`. So a 600px breakpoint is
`37.5rem`, whatever the root is. Container query conditions resolve against
the container's computed font size instead.

## 2. Tokens

All design values are CSS custom properties in one file,
`resources/studio/tokens.css`, linked first in `resources/studio/index.html`.
(The file arrives with the Studio spacing pass; until it lands, the first
spacing tokens sit at the top of `styles.css` and move over unchanged.)
Components use `var(--…)` and never restate a value a token covers. Sass is
not used; there is no build-time token layer (tolgrAVen keeps tokens in one
`_vars.scss` of custom properties; polytope in one `css.cljs` namespace).

One size vocabulary, `3xs xxs xs s m l xl xxl 3xl`, names every scale:
spacing, type, radius and breakpoints (polytope).

| Step | `--space-*` | `--font-*` | `--radius-*` | Breakpoint |
| --- | --- | --- | --- | --- |
| `3xs` | `.125rem` | `.625rem` | | |
| `xxs` | `.25rem` | `.7rem` | `.1rem` | `25rem` |
| `xs` | `.5rem` | `.8rem` | `.2rem` | `37.5rem` |
| `s` | `.75rem` | `.9rem` | `.4rem` | `46.875rem` |
| `m` | `1rem` | `1rem` (body) | `.6rem` | `56.25rem` |
| `l` | `1.5rem` | `1.15rem` | `1rem` | `75rem` |
| `xl` | `2rem` | `1.5rem` | `1.5rem` | `87.5rem` |
| `xxl` | `2.5rem` | `2rem` | `2rem` | `100rem` |
| `3xl` | `3rem` | `2.5rem` | | |

- Spacing values are polytope's. Gaps default to `--space-xs`; panel padding
  to `--space-m`. An in-between value is `calc(n * var(--space-…))`, not a new
  literal (tolgrAVen).
- Type steps are polytope's ladder rebased so `m` is Studio body text at the
  1rem root (chosen here). `3xs` (8.75px) is the floor: Studio's current
  6–8px labels are below it and move up when touched.
- Radius values are polytope's. Controls use `xs`, cards and cue pads `s`,
  panels `l`, popups and the palette `m`.
- Breakpoints are polytope's table converted to rem. They can't be custom
  properties (CSS forbids `var()` in media conditions), so the table lives
  here and in a comment at the top of `tokens.css`.
- Responsive change happens in the tokens, not in components: a breakpoint
  or pointer query redefines `--space-*` or `--control-h`, and components
  follow (tolgrAVen changes `--space` per breakpoint).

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
  use `@container (width < 46.875rem)`. A component then behaves the same in a
  narrow panel as on a narrow phone (polytope emits a media and a container
  query for every breakpoint; with plain CSS, chosen here to pick the one that
  matches what the component lives in rather than duplicating both).
- Existing Studio breakpoints (600, 850, 1000, 1180, 1500px) convert in place
  to rem (37.5, 53.125, 62.5, 73.75, 93.75rem) when touched, and snap to the
  table when that layout is reworked (chosen here, so a unit change never
  shifts a layout by accident).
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
| `--control-h` under `(any-pointer: coarse)` | `3.125rem` | ~44px, the touch minimum |
| `--control-h-dense` | `1.8rem` | dev surfaces (REPL, workspace, debug) under `(any-pointer: fine)` only |

- Every interactive element has at least a `--control-h` hit area on coarse
  pointers, even when it draws smaller (an icon button can pad its hit area).
  tolgrAVen uses a 2.5rem minimum hit area for the same reason.
- Live show controls (cue pads, master, blackout, faders) never use the dense
  height.
- Inputs on coarse pointers use at least `1.15rem` text (16px at the default
  root) so iOS Safari doesn't zoom on focus.
- The shared form-element base, from polytope: `display: inline-flex;
  align-items: center; min-block-size: var(--control-h); padding: 0 .55em;
  border-radius: var(--radius-xs); appearance: none; text-overflow: ellipsis`.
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
- Two palettes feed the same semantic names (Studio already does this): live
  show surfaces use Studio's green palette; development surfaces (REPL,
  workspace, terminal) are scoped to Bruvbox in `bruvbox.css`. A component
  written against the semantic names works in both.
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
polytope's steps) and `--status-<s>-line`. In CSS a status is a modifier
(`.button--status-error`) or `[data-status="error"]`; in ClojureScript it is
a `:status` keyword on the component.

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
- Headings `font-weight: 500` and `line-height: 1.2` (polytope and current
  Studio; tolgrAVen uses 600).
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

- List every transitioned property; never `transition: all` (tolgrAVen).
- `tokens.css` sets every `--duration-*` to `0ms` under
  `prefers-reduced-motion: reduce`, so anything built on the tokens complies
  automatically. A literal duration needs its own reduced-motion override
  (tolgrAVen overrides every motion; chosen here to do it once in tokens).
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

Dialogs, the command palette, popovers and menus use the browser top layer
(`<dialog>` with `showModal()`, the Popover API) and need no z-index at all.
Prefer the top layer to a z-index fight.

## 10. CSS files and naming

- Plain CSS, one file per feature in `resources/studio/<feature>.css`, plus
  `tokens.css` and the palette files (Studio's current structure; polytope's
  Stylefy CSS-in-ClojureScript is not adopted: Studio already has ~50 sheets,
  and generating styles at runtime costs time on a live control surface).
- New components use BEM-ish classes: block `.cue-pad`, element
  `.cue-pad__label`, modifier `.cue-pad--running` (tolgrAVen).
- One declaration per line in new rules, properties in alphabetical order
  (tolgrAVen). Don't add to the minified one-line rules in `styles.css` and
  the older sheets; when you change one of those rules, move it into its
  feature file in the readable format.
- Comments explain why a value exists, frankly (tolgrAVen).
- Modern CSS with progressive enhancement is welcome: `:has()`,
  `@container`, `@starting-style`, `@property`, individual `translate`/`scale`,
  anchor positioning behind `@supports` (tolgrAVen). Check it on iPad Safari.
- Inline `:style` only for data-driven values, preferably as custom
  properties (section 1). Static styling goes in the sheet.

## 11. Shared components

Shared primitives live under `src/studio/tolglow/studio/ui/`, grouped by type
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
  inner radii by `:group-pos` (polytope). Toggles carry `aria-pressed`.
- **Fields**: one field component owns label placement for every input.
- **Popup**: one popup primitive under tooltips, dropdowns and menus, with
  placement (`:dir`), flip or shrink on overflow and an optional arrow
  (polytope's `<popup>`), on the native Popover API or `<dialog>`. Escape and
  an outside click close it; focus returns to the opener (tolgrAVen).
- **Tooltips**: `--font-xs`, `--shadow-thick`, mounted only while hovered or
  focused, listeners released on exit (tolgrAVen, polytope).
- **Tabs**: underline tabs with the active indicator sliding between tabs; a
  segmented control or select below a breakpoint (polytope's
  `<responsive-button-tabs>`). Tabs that belong to a panel fuse to it.
- **Panes**: resizable panes have an invisible hit area with a hairline that
  fades in on hover or drag, and persist their size as a device preference
  (polytope).
- **States from data**: render loading, empty, failed and stale states from
  data, and tell them apart: pending, loaded but empty, failed, cached
  (tolgrAVen). A backend refusal is a visible outcome (Studio rule).

## 12. Keyboard and focus

- Focus rings only on `:focus-visible`, in rem:
  `outline: .125rem solid var(--accent); outline-offset: .125rem` (tolgrAVen,
  polytope).
- Every control has an accessible label and a keyboard path (Studio rule,
  [resources/studio/AGENTS.md](../resources/studio/AGENTS.md)).
- Shortcuts are registered actions, not ad hoc listeners; see the action
  registry (#1326). Cmd-K / Ctrl-K opens the command palette with grouped,
  context-filtered, fuzzy-matched actions and hotkey hints on each row
  (polytope, which never finished the hints).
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
  (tolgrAVen). Studio currently mixes both (~280 `::` registrations); leave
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
- Schemas and specs are PascalCase ending in `Spec` or the domain noun
  (`PopupSpec`) (polytope).
- In `let`, never shadow a binding with its transformed value; use `x'`,
  `x''` (tolgrAVen).
- Maps go on one line only if they fit, with commas between entries
  (`{:show? true, :sent? false}`); otherwise one entry per line, values
  aligned. Never several entries on one line of a multi-line map (both
  sources).
- Public definitions get a docstring. `;; NOTE:` explains, `;; TODO:` names
  the issue (polytope).
- Check that a symbol exists before referencing it; don't assume from
  context (tolgrAVen).

## 15. Scripts

From polytope's toolchain scripts, consistent with [bin/AGENTS.md](../bin/AGENTS.md):

- Bash strict mode, a one-line header comment saying what the script does,
  paths resolved from the script's location.
- Every setup step is idempotent, so rerunning `make init` or a setup
  script is safe; downloads are pinned by version and checksum and cached.
- Shared helpers (logging, `trace`, failing loudly) live in one sourced
  library rather than being copied between scripts.

## 16. Checking UI work

- Check every UI change at phone, iPad and desktop widths, narrow and wide:
  outer margins, inner padding on every edge, spacing between controls,
  alignment and balance. Passing geometry tests is not enough (tolgrAVen; the
  widths are Studio's existing rule).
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
| Spacing names | `--space`, `--space-lg`, `calc()` multiples | `:3xs…:3xl` keywords | `--space-3xs…3xl`, `calc()` for in-betweens | one vocabulary across spacing, type, radius and breakpoints |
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
| z-index | ad hoc | ad hoc (TODO) | `--z-*` tokens and the top layer | both sources flagged it as debt |
| Commit messages | `scope: summary` | — | keep tolglow's sentence-style subjects with issue numbers | consistent with the repository history |
