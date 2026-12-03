# Push Grid blackout retune reproduction

This capture-only check goes through Tolglow's real show owner and the paired Push 3 User Mode adapter. It feeds MIDI bytes through an injected transport and captures DMX in memory. [Tolglow #1028](https://github.com/tolgraven/tolglow/pull/1028) · [Review finding](https://github.com/tolgraven/tolglow/pull/1028#issuecomment-7368857687)

| Receipt | Tolglow | Afterglow |
| --- | --- | --- |
| `exact-head.log` | `d77862eaf1cbe461f7eda11ad7d19476f132b4f8` | `0258712873bd04bc8aeced2a44b0ad29095fee27` |
| `current-master-merge-tree.log` | `80354af882071dd05a9d23db8abc981f255683a8`, the clean merge tree of master `808c904d9cb3ae1aae93e1b9d06a68ebda90fa97` and the PR head | Same companion |

At 120 BPM with grid `{:beats 1}`, the underlay sets both dimmers to 153 at 0 ms. Push note-on `[0x90 36 127]` at 125 ms queues a persistent launch for the ordinary effect. A real definition publication at 250 ms replaces that unpinned effect with version 2 of `post/group-blackout`. At beat 1, 500 ms, the owner renders the new effect as a persistent mask. The selected dimmer is zero at 750 ms even when note-off `[0x80 36 0]` arrived at 375 or 525 ms.

The stable mask controls exercise the existing held gesture. Release at 375 ms cancels the queued hold. Release at 525 ms restores `[153,153]` after the beat-1 mask. Both source lanes produced identical dimmer values, launch modes and receipt outcomes. Physical pad, LED and fixture confirmation remains separate.

## Replay on Linux

Use Git with `merge-tree --write-tree`, Bash, OpenJDK 21 and a Maven cache with the jars listed in `maven-classpath.txt`. The list preserves the recorded classpath order. Fetch the exact source objects before invoking the wrapper.

```bash
git -C /path/to/tolglow fetch origin 808c904d9cb3ae1aae93e1b9d06a68ebda90fa97 d77862eaf1cbe461f7eda11ad7d19476f132b4f8
git -C /path/to/afterglow fetch origin 0258712873bd04bc8aeced2a44b0ad29095fee27
bash replay.sh /path/to/tolglow /path/to/afterglow --verify
PUSH_RETUNE_MAVEN_CACHE=/path/to/maven-cache bash replay.sh /path/to/tolglow /path/to/afterglow both > replay.log
```

The wrapper verifies the archived byte checksums and reconstructs the exact prospective tree. `head` or `merge` runs one lane. Both lanes should end with `{:stable-hold-controls :pass, :persistent-retune-reproduced true}`. Session-generated IDs vary between invocations. The two archived logs are the original receipts.
