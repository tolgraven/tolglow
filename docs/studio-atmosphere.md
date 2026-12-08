# Fog machine and venue controls

In **Rig & space → Add and manage fixtures → Fixture library**, create or edit a type and give its output channel the
attribute `:fog`. Under **Fog machine**, enable **Model fog output** and enter
the rated flow in cubic metres per minute. The off and full fields describe the
coarse DMX byte at each end of the output range. A fixture whose output increases
as its DMX value falls can use 255 for off and 0 for full.

Set the plume mixing time in seconds and the nozzle direction in world-space
X, Y, Z. Y points up. For example, `[1 0 0]` points along positive X. The
renderer normalizes direction. The default nozzle is `[0 0 1]`, mixing time
is 8 seconds and DMX endpoints are 0 and 255. **Validate & publish type** saves
the profile with its fixture definition. **Add fixture to rig** patches an
instance. Removing its fog channel removes the profile.

Under **Rig & space → Room → Atmosphere**, enter the venue’s air changes
per hour and the fog half-life in seconds, then **Save rig**. Leave a field
empty to use the model’s default of zero air changes per hour or a 180-second
half-life. Room dimensions remain in metres. The model combines the natural
decay and the air exchange, and derives emission from delivered fog DMX.

## The built-in show

The built-in demo show has a floor fog machine upstage left: one DMX channel
(universe 1, address 97) after its eight beams, profiled at 2100 m³/min, a
large touring machine (#1531).

- The room opens in an even haze of 0.17: fog volume at rated output density
  per cubic metre of room air. At the default extinction of 1.25 m⁻¹ that
  removes about 19% of the light per metre of sightline. It is a thick haze:
  beams are solid from every side and the far wall is nearly gone. Thicker
  than this, the fog between the audience and the stage dims the beams faster
  than it lights them.
- [Venue fog control](venue-fog.md#hold-a-venue-fog-level) is armed at that
  level, with a band of 0.03 either side. The haze clears with the model's
  180-second half-life. About every two minutes the room reaches the bottom
  of the band (0.14) and the control pumps it back up through the fog channel:
  three half-second bursts, six seconds apart, each adding 0.03. **Debug →
  DMX output** shows the channel pulse, and each burst shows as a cloud at
  the machine.
- The **Fog** cue on the page runs the machine at full for twelve beats, six
  seconds at 120 BPM. That is 210 m³, 0.35 in the 12 × 5 × 10 m room: one
  press takes the room close to whiteout, and a tenth of it is still there
  ten minutes later. Held or toggled it keeps pumping, as a real
  machine would. A running fog cue takes the machine from the automatic
  control. Auto never picks this cue.
- **Fog** under the preview, and **Pump fog into the room** in the command
  palette, run that cue once, immediately. On any rig with profiled foggers
  they run the first cue whose effect has a fog output, or failing that the
  first cue filed under atmosphere. A rig with foggers and no such cue hides the
  button, and the palette action says what is missing.
- On a physical output the built-in show has the same rig and cue, but the
  venue estimate starts from clear air and the automatic control starts
  disarmed: nothing claims a haze the real room may not have, and nothing
  pulses a real fog channel unasked. Arm the control under
  **Connections → Fog**.
- On a physical output **Fog** and the palette action drive the real machine,
  as the cue pad does. A key, pad or macro bound to the palette action does
  too.

`tolglow.demo/model` is the eight beams alone in clear air. A runtime created
without a model opens `tolglow.demo/built-in`, which adds the fog machine and
cue (`with-fog-machine`), the hold's settings (`held`) and, in a preview, the
starting haze (`hazed`).

## A rig without a fog machine

A rig with no profiled fogger, such as an imported show whose fixtures have no
fog channel, has no venue fog to model. The Room preview then keeps a room of
its own so the beams still read (#1531). It uses the same unit as the venue
model.

- The room stands in an even haze of 0.17, the built-in show's level.
- When the preview opens, a short burst from the floor nozzle adds 0.05: the
  room starts hazed and thickens over the first seconds.
- **Fog** under the preview pumps 216 m³ from a floor nozzle over six
  seconds. Pressing again while it runs extends the burst, up to eight seconds
  queued. The palette action does the same.
- The cloud spreads through the room in about a minute and is even after about
  three and a half. The room is closed, so no fog leaves through a wall: one press adds
  0.36 to the mean of a 12 × 5 × 10 m room, close to whiteout.
- Meanwhile the excess over the standing haze clears with a 180-second
  half-life, the venue model's default. About 0.17 of a press is left by the
  time the room is even, and 0.04 after ten minutes. The room never clears
  below its standing haze.
- **Atmosphere** scales what the preview draws, from none to all of it. It does
  not change the room.
- With reduced motion requested, the cloud is shown for eight seconds and then
  joins the even haze at once.

The work light also lights the haze, so the preview opens with little of it
(0.03): enough to make out the rig. Turn it up to work on the rig, down to
zero for a dark venue.

Beams show from every side. A sight line along a beam passes through far more
lit haze than one across it, so with the same scattering toward every side a
beam aimed past the camera would outshine a side-on one by more than a screen
can show. The preview therefore sends more of the scattered light sideways:
up to seven times as much across a narrow beam as along it, and less for a
wide wash, which is broad across already. A beam seen end-on is unchanged.

Even air is drawn directly: each beam is computed as a cone of lit haze. The
cloud renderer lights only the part of the picture that looks through a dense
plume (from **Fog** here, or from a fog machine with venue fog), and the rest
of the room is drawn the direct way at the same time. The two look the same, so
nothing changes on screen as a plume spreads and thins. It only gets cheaper to
draw. The built-in show's fog hold puffs three times in thirteen seconds about
every two minutes: while those clouds spread, only the plume at the machine
is drawn by the cloud renderer.

Once the rig has a fogger with **Model fog output** on, that room is replaced by
the venue model. Fog then comes from delivered fog DMX: a fog cue, or
[venue fog control](venue-fog.md#hold-a-venue-fog-level).

## Reading the room preview

The three captures show the same three fixtures, aim, light levels, camera and work light in an 8 × 4 × 7 m room. The test show ran a 360 m³/min fog machine at full DMX for two seconds, then stopped its pump. The mixing time was six seconds and the measured clearance half-life was 300 seconds. The preview used the room's extinction coefficient of 2 m⁻¹ and a 7 m reference sightline.

| Show time | Delivered pump DMX | Fog near the nozzle | Fog mixed into the room | Light lost along the reference sightline from mixed fog |
| --- | ---: | ---: | ---: | ---: |
| Before the cue | 0 | 0 m³ | 0 m³ | 0% |
| End of the 2 s burst | 255 | 10.18 m³ | 1.79 m³ | 10.6% |
| 28 s after the pump stopped | 0 | 0.09 m³ | 11.13 m³ | 50.1% |

The volumes are cubic metres at the machine's rated output density. The sightline percentage measures the mixed background. A nozzle plume can block much more light locally.

**Before the cue.** The lenses and the spots on the floor are visible in clear air.

![Clear room with blue, pale blue and red spots on the floor](media/venue-fog/clear-room.png)

**At two seconds.** A dense, shaped plume catches the light near the nozzle. From this camera, the floor and outer walls are still readily visible.

![A localized blue and red plume in front of the stage](media/venue-fog/nozzle-plume.png)

**At thirty seconds.** Fog has reached the rest of the room. The beams are visible through the air, and even the wall between them loses contrast.

![Haze across the room with three illuminated shafts reaching the floor](media/venue-fog/mixed-room.png)

These captures came from the production Studio in Chromium using the mobile rendering preset and SwiftShader. The show drove its preview DMX buffer, and the browser received the atmosphere over the Studio Transit WebSocket. The same nozzle volumes, mixed volumes and sightline percentages reached the offscreen renderer as appeared in the Ring snapshot.
