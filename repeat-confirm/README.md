# Forced Push checkpoint confirmation replay

This test uses the real show owner, checkpoint confirmation, device-session opening, and display worker. MIDI input and display output use the repository's captured Push 2 and Push 3 profiles with injected transports. The script pauses each replacement device after its transport opens and before the owner registers its session. The first restore uses a named save on Push 2 and working recovery on Push 3.

In `original` mode, the virtual device can browse and confirm, but its request reaches the owner before registration and is refused with `:stale-device-session`. The script releases the gate, confirms the same checkpoint again, and checks that it restores. In `fixed` mode, the first confirmation remains pending over three presented frames while the gate is held. The script verifies that no additional request reaches the owner before registration and that releasing the gate restores the checkpoint without pressing Confirm again.

Run on a machine with Git, Python 3, Java, and Leiningen. The script instruments temporary archives and cleans them up on exit. It opens no physical device or output.

```bash
bash replay.sh /path/to/tolglow /path/to/afterglow 5e482efb190af1b8d6ccb6678cc59a4ef0313cca original
bash replay.sh /path/to/tolglow /path/to/afterglow bb63298ed4f114c5da0476fb88f494055500a492 fixed
```

Both commands use Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f` unless given a fifth argument. `LEIN` can name a Leiningen executable. `TMPDIR` selects where to unpack the temporary archives.
