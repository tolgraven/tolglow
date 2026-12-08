# Preview atmosphere

`fog.js` is the local, display-only atmosphere pass used by the single Three.js
preview owner. It never advances a show effect, sends a control command or writes
DMX. The scene owner renders opaque linear HDR colour and perspective depth first,
then calls the fog composite before bloom and display tone mapping.

## Contract

`new VolumetricFog(renderer, {quality})` accepts `phone`, `mobile`, `desktop` or
`high`. The owner calls `setRoom([width, height, depth])`, `setSize(width, height)`,
`setAmount(0..1)`, `update(seconds, lights)` and
`render(sceneTarget, camera, outputTarget)`. All positions and distances are metres
in the rig's Y-up coordinate system. `burst(options)` starts a bounded local fog
machine pulse; `dispose()` releases owned targets, texture and materials.

Each light supplies world `position`, normalized `direction`, linear emitted
`color`, half-angle `angle`, `penumbra`, visual `intensity`, maximum `distance` and
optional Three `SpotLight.shadow`. Colour already includes the authoritative
dimmer and master. The owner renders opaque shadows before calling `render`;
the module reads its comparison depth texture and matrix using a GLSL
`sampler2DShadow`. Three r187 moved PCF storage out of the former packed RGBA
attachment. The forward-depth comparison contract is validated explicitly;
the clear-path regression requires shadowed and unshadowed radiance to match
exactly before adding an occluder. The penumbra uses
Three's inner angle `angle * (1 - penumbra)`.

Finite apertures add `virtualPosition` and `apexDistance` while preserving
`position` as the optical lens origin. The virtual apex is behind the lens by
`apertureRadius / tan(angle)`; ray/cone intersections are clipped to the optical
lens plane. Attenuation and shadow maps share the scene owner's virtual source.
This truncated-cone approximation gives a finite lens footprint without moving
the authoritative fixture. It is not an area-light integral or measured optics.

`setAmbient({color, groundColor, intensity})` supplies a deliberately small
hemisphere estimate of work-light and reflected-light illumination. It defaults
to zero and must be zero for a completely unlit, dark-show scene. This is an
explicit approximation, not global illumination or calibrated photometry. It
scatters only where density exists; it cannot create a beam in empty air.

`stats()` reports the target size, light/shadow/ray budgets, field mass/density,
simulation steps and dropped elapsed time, plus the CPU update duration. GPU
timing belongs to the scene owner. CPU duration does not include GPU rendering.

## Density and integration

`fog-field.js` keeps a bounded 3D density and temperature grid. A source injects
a warm, shaped jet. Semi-Lagrangian transport carries it through a simple curl
velocity field, buoyancy lifts warm material, stable diffusion broadens it, and
cooling/ventilation dissipate it. Fixed 50 ms steps and at most two steps per
update prevent a hidden tab or long frame gap from causing unbounded catch-up.
This is a visual fluid approximation, not a pressure-projected CFD solver.

The half-float density texture is sampled in a depth-limited ray march. Opaque
surfaces terminate the ray. Exponential extinction attenuates the background;
single scattering uses the isotropic bulk phase (1 / 4π) times a side-on gain
(below), cone profile, distance falloff and four-tap light visibility. Coherent detail modulates
existing density rather than manufacturing fog. Heat-local curl and lower
explicit diffusivity retain fresh jet folds. A bounded three-sample canopy
estimate shades dense plume interiors under ambient illumination; its bright
multiple-scatter floor is an approximation, not a full radiative-transfer solver.
Both the hemisphere and directional preview worklamp contribute to the ambient
estimate, so water fog does not become artificially blue/dark beneath warm light.

Each view ray also intersects each light's positive cone analytically. Lighting
integrates the cone's actual overlap with each march segment. This prevents a
narrow shaft near its lens from disappearing whenever it falls between jittered
samples. Camera-path extinction still uses the bounded global march. Local
constant-density quadrature, limited shadow resolution and single scattering are
approximations; multiple scattering and resolved incoming-light optical depth
remain future work. The low-resolution result is upsampled with opaque-depth
weights to avoid dragging background fog across foreground edges. Where no neighbor represents a thin surface at its opaque depth, the compositor integrates the medium in front of that pixel using the same density, incident light and shadows.

The side-on gain (`scatterPhaseGLSL` in `fog.js`, shared by the march and
the analytic beams) multiplies the bulk phase by 1 + `SCATTER_SIDE` · sin² of
the angle between the light's travel and the view ray: 1 along a beam, 7
across it. A sight line along a beam crosses 1 / sin(angle) more lit fog than
one across it, so with the isotropic phase alone a beam aimed past the camera
outshone a side-on one by more than a display can show, and the side-on beam
vanished (#1531). The gain evens the two out from about ten degrees off the
axis and leaves an end-on beam as it was. It is a display choice: no real
haze scatters like this, and averaged over the sphere it scatters five times
the isotropic light. It is for beams. Cones up to `SCATTER_NARROW_DEG` (12°)
of half-angle get all of it and wider ones less, by the square of the ratio
of the tangents: a 46° wash gets a quarter (2.5 across). A wash is wide
across already, and with the full gain eight washes over the audience
clipped 13% of the picture. Ambient light and extinction do not use it.

Amount zero copies the source HDR surface exactly. A zero-density field has
zero in-scattering even with lights or ambient illumination. With no light or
ambient, fog attenuates visible surfaces without generating coloured radiance.

## Budgets and evidence

| Tier | Density grid | Output scale | Raster cap | Mode | Ray steps | Shadowed lights |
| --- | --- | --- | --- | --- | --- | --- |
| phone (Low) | 20 × 12 × 20 | .33 | 0.12 MP | haze | 8 taps | 1 |
| mobile | 24 × 14 × 24 | .34 | 0.30 MP | raymarch | 32 | 2 |
| desktop | 32 × 18 × 32 | .50 | 0.52 MP | raymarch | 48 | 4 |
| high | 48 × 24 × 48 | .67 | 1.4 MP | raymarch | 72 | 4 |

The raster cap stops the raymarch from growing with a large or fullscreen
canvas: desktop at 1920×1080 keeps scale .5, and above that the scale shrinks so
the fog raster stays at about 0.52 million pixels. At most 16 supplied lights
and four active machine sources are retained. The scene owner passes only its
prominence-ranked full lights (see the README).

### Haze mode and faked beams

`mode: 'haze'` (the Low tier) replaces the raymarch with eight taps of the same
density texture per pixel, at full resolution inside the composite. It computes
camera-path extinction and ambient in-scattering only: there is no per-light
loop or shadow lookup. Interleaved gradient noise spreads the tap offsets.
Zero amount still copies the scene exactly.

`render(sceneTarget, camera, output, overlay)` calls `overlay(target)` with the
reduced-raster fog target before compositing. The scene owner draws faked beams
(`beams.js`) there with additive blending, so they share the depth-aware upsample
and their cost does not grow with the display. In haze mode the target is
cleared and holds only the beams.

Each beam is one instance of a closed 28-gon frustum that bounds the light's
cone and halo inside the room. Only its back faces are drawn, so every covered
pixel gets exactly one fragment, also with the eye inside the cone. The
fragment clips its view ray to the room box and the opaque depth, solves it
against the optical cone and the halo cone (the raymarch's `coneHit`), and
integrates the raymarch's single-scattering model over those intervals:
`colour × intensity × (1/4π) × .92 × ∫ σ · T_view · spot profile · range
falloff · T_incident · visibility / distance² dt`, with the lens-disk blend near
the lens and the forward-scatter halo. The samples are spaced by equal angle
about the light's virtual apex, which makes `dt / distance²` constant, so six
dithered samples cover the optical cone where the march needs dozens of steps
through mostly empty air. The halo takes three fixed nodes for each of its two
parts, crowded toward the core's edge where it is brightest (no dither: so few
dithered samples would leave grain in a faint glow). Against a brute-force
integral of the same model the core is exact on average over the dither (one
pixel can be off by up to 10% where the eye is inside the cone or a wall cuts
the ray), and the halo stays within 1% of the beam's peak for half-angles of 5°
and wider (4% at 2°). Where only the halo is in view, its error relative to its
own faint level reaches 10%. The first
`budget.shadows` beams whose light has a shadow map take one comparison tap per
sample; the shadow's strength follows the light's slot weight, so it fades in
with a handover. In a plume the density grid is read at every sample and three
times along the view path. In an even room (`EVEN`) the density is one uniform
and there are no taps. Zero fog draws nothing.

### The even path

`even` is true when the room holds one density: a settled preview field, or a
host venue with no visible plume. The host's unmixed fog decays exponentially
and never reaches zero, so `ShowAtmosphere` counts what is left as part of the
even room once its densest point adds less than `FAINT_DENSITY` (0.001, well
under a hundredth of a hazed room's level) to the room level, and a new plume
starts at twice that. With an eight-second mixing time that is about half a
minute after a small burst ends, 47 s after the built-in show's hold bursts
and about a minute after its Fog cue. An owner that draws beams through `overlay` sets
`evenPath`. Then `choosePath()` takes the haze composite for an even room on
the raymarch tiers too (`path === 'haze'`, `lights` empty), and the owner draws
every beam analytically. `warm()` links the programs of both paths, so a plume
that appears mid-show compiles nothing. Call it again after a context restore
or a tier change.

### The local march

A plume does not fill the frame. `upload()` already scans every cell for the
detail box; the same pass keeps a second box around the cells that stand more
than `PLUME_DENSITY` (0.05) above the room's even level, padded by a cell.
Below that level the fog has no detail noise (it starts at 0.10) and is smooth
enough for the analytic beams' few samples. With `evenPath` and `localMarch`
(default on) `marchBox()` hands that box to the march and to the owner's beam
pass, and both evaluate `plumeShare` for a view ray: 1 through the box, 0 clear
of it, a smoothstep over the chord through the box grown by `PLUME_FEATHER_M`
(0.5 m).

- The march culls every light and takes `min(steps, 12)` steps where the share
  is zero: the same loop, so the smooth fog's extinction and ambient light are
  the march's own. Elsewhere it runs as before and scales the light it gathers
  by the share.
- The beam pass receives every lit beam at full colour with its light's
  full-light weight `W`. At a point it draws `1 - W` unshadowed (the slotless
  share), plus `W × (1 - share)` under the light's shadow map. The march draws
  `W × share`. A fragment with `W × share = 1` is discarded before any work.
- The composite's own integration, for a pixel that no reduced-raster sample
  stands for (a thin foreground object), lights its whole ray whatever the
  box: the beam pass's light is only in those samples. That keeps a full
  light's beam in front of a thin object during a plume.

On the haze path there is no march to fall back on. There the beam pass also
sums into the fog target's alpha each beam's level times the view depth of the
middle of its lit interval (`render({depth: true})`, blended only on that
path: the march's target keeps its transmission in alpha). A sample's alpha
over its level is the mean depth of its beam light, and a pixel that no
sample shares a depth with takes its neighbours' light where that mean lies
in front of it, cross-faded over 0.12 m either side of it (2% of the depth
when that is more: the half-float's precision). A thin object behind a beam
keeps the beam across it; in front of the beam it hides it. The mean is one
depth per sample: several beams at different depths on one ray share it, and
so does one beam seen along its length, so a thin object between them, or
inside that beam, gets all or none of the light instead of its share. Glass
(`glass.js`) reads the march's transmission from this target's alpha and
therefore ignores the target on the haze path.

So a full light's beam cross-fades from analytic to marched at the box, and a
slot handover is continuous on both sides of it. A plume that has thinned below
`PLUME_DENSITY` everywhere has no box: the frame is twelve steps and analytic
beams until the room is even and takes the haze path. Without `evenPath`, or
with `localMarch` off, the box is the whole room. `stats().march` reports
`'room'`, `'none'` or the box.

A light span that covers a whole march interval reuses that interval's density
sample. The jittered sample point is identical, so this saves detail-noise
evaluations without changing the result. The
scene owner may expose fewer tiers and must display its selected limits. These
are bounded work settings, not measured phone/iPad frame-rate guarantees.

Run `node --test test/js/preview/fog.test.mjs` for deterministic field,
cone-membership, diffusion, cooling, extinction and long-gap tests. The test logs
informational Node CPU field timings without unstable timing assertions.

Run `node --test test/js/preview/fog-gpu.test.mjs` for a real isolated WebGL2
context. `CHROMIUM_PATH` defaults to `/usr/bin/chromium`; a missing browser skips
this explicit integration gate rather than claiming GPU validation. The fixture
bundles the production module, renders real half-float/depth/shadow targets and
reads their pixels. It checks exact empty/disabled preservation, opaque-wall
occlusion, extinction, shadow attenuation, blackout and narrow-shaft coverage.
The WebGL2 checks use Chromium's SwiftShader renderer. The operator guide shows
the complete Studio scene with the same lighting during and after a fog cue.
Physical iPad performance and thermal stability require separate measurement.
[Compare the clear room, nozzle plume and mixed haze](../../docs/studio-atmosphere.md#reading-the-room-preview).

## Fog from the show

When a snapshot supplies `:output :atmosphere`, Studio follows the fog output
that Afterglow accepted for the physical rig. Each source supplies its nozzle
position and direction, present flow in m³/s, cumulative emitted equivalent
m³ and the equivalent m³ still concentrated near that nozzle. The host also
supplies the volume that has mixed throughout the room and its concentration.
The slider adjusts preview visibility. The flow readout displays m³/min.

A rise in cumulative output deposits fresh material. The renderer carries up
to eight local parcels per active fogger. They travel along the nozzle axis,
rise, spread and mix. It normalizes each deposit over the receiving voxels so
that integrating density over cell volume reproduces the local equivalent m³.
The homogeneous background uses mixed equivalent m³ divided by room volume.
These are manufacturer-rated output equivalents. Real optical extinction also
depends on fluid, particle size, ventilation and surfaces.

A stationary show sample emits once, independent of display FPS. When the
window resumes or an epoch changes, the renderer reconstructs the local
plumes from the current quantities. A fully dispersed show can resume with
uniform haze and quiet nozzles. A configured, empty atmosphere renders clear
air. The manual preview plume remains available for rigs without show fog data.

The direct surface beam retains its calibrated angle and finite lens. In the
volume, material along the incident path attenuates the light. An additional
soft, density-dependent lobe represents scattering beyond the bright shaft.
It widens away from the physical aperture and uses the shadow on the edge of
the shaft, preserving opaque occlusion and the dry-room appearance. The direct
and scattered light scale with the fixture's calibrated brightness.

The show's `:extinction-per-m` is the optical extinction coefficient of the
rated output at unit density. The default is 1.25 m⁻¹. At unit preview strength
the transmission of a homogeneous layer with density `d` and length `L` is
`exp(-extinction-per-m × d × L)`. Viewer, lamp and reflected-light paths use
the same coefficient. A different fluid calibration changes apparent opacity
without changing emitted or mixed volume.

### Orbit qualification

Run `FOG_ORBIT_OUTPUT=target/fog-orbit node --test test/js/preview/fog-orbit.test.mjs` with Chromium available. The test renders the release WebGL fog shader at nine angles with a fixed source, density, exposure and eye distance. It measures both sides of the composite pass, then restricts diagnostic in-scattering to a stationary 25 cm chord. This separates a source viewed down the length of its cone from an equal mass of fog seen from the side: across the orbit that chord may change only by the side-on gain. A thin foreground surface also exercises depth reconstruction. At a 15 × 9 fog raster, a narrow beam between sample centers can lose contrast. The output includes this separate subpixel sweep and its full-raster reference.
