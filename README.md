# Push 2 Solo / Mute · Tolglow #1196

[Capture matrix](push-2-solo-mute-capture.png) · [Animated replay](push-2-solo-mute-demo.gif)

The probe fed the same raw MIDI bytes through the Push 2 codec and the Tolglow profile on each revision. It used palette-ready profile state and an in-memory running instance with ID `0:1`. The logs record each input's raw bytes, decoded event and commands emitted by the profile before host dispatch. The GIF steps through the recorded press and release pairs and displays the captured commands.

| `:effect-selection-buttons` | Baseline | Fixed |
|---|---|---|
| Omitted | Mute and Solo | Mute and Solo |
| `#{61}` | Mute and Solo | Solo only |
| `#{}` | Mute and Solo | No command from either button |

The presses are `B0 3C 7F` for CC 60 (Mute) and `B0 3D 7F` for CC 61 (Solo). Their releases use a final byte of `00`. The capture showed no commands on either release. The full logs also include explicit `nil`, a timeline-encoder reservation, and selection disabled.

- Tolglow baseline `7c839b8c6d191c2a01847c4265217006ae7638f9`.
- Tolglow fix `b4b73fa5672377c2f6d2815506450b8312258801`.
- Afterglow `6545eb4569af7c72910a4476627d8614b8c4ba4b` in both runs. Its tree matches Tolglow CI pin `dde534b4618eab0747e04ef53177df9b087c9127`.
- [Probe source](raw-midi.clj) · [Baseline EDN](raw-midi-before.edn) · [Fixed EDN](raw-midi-after.edn) · [Displayed rows in JSON](capture.json).

Suggested alt text for either media file. Raw Push 2 MIDI capture comparing baseline and fixed Solo and Mute behavior. With the option omitted both buttons emit commands. With `#{61}` the baseline emits both commands and the fix emits only Solo. With `#{}` the baseline emits both commands and the fix emits neither.
