# Full-show signal admission evidence

Checked Tolglow `216769250e175982e480dfe50ddc70dddae1b540` with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` on OpenJDK 21.0.13. The first guard commit is `0d3eeef0e14b4395e82832b1b3ba74743dff0f53`. Both extend draft #971 at `93f9c6e49c42d0cd2edf404a43196defe04346ae` with #944 as its base. [Draft #971](https://github.com/tolgraven/tolglow/pull/971)

The original whole-file failure accepted a 2 MiB recording on a 15,744,893-byte show, then refused the next export. [Original reproduction](https://github.com/tolgraven/tolglow/tree/f27f73bf56b89417144a84edc046d6ef3e291bbb)

## Observed results

- Two competing puts individually fit near the limit. One was accepted and the other received the 16 MiB UTF-8 error. The 16,761,636-byte backup restored the accepted bundle exactly.
- A show settings edit completed while a size check was parked. After rechecking, the put was rejected and the show exported at 16,269,497 bytes. Both checks ran without the lighting owner lock.
- At 40 Hz the sink published frames 7, 8 and 9 while a size check was parked. The put remained pending during the hold, then accepted all 4,096 rows after checking frame 10.
- An independent 8,000-byte REPL scratch edit completed at the commit boundary. The put was rejected and the scratch-only backup used 24,472 bytes under a reduced 26,211-byte test cap. [Raw guard receipts](full-save-guard.txt) · [Replay source](full-save-guard.clj)
- The independent rerun also verified that full restore fences a parked old write, the new epoch's write later succeeds, and advancing the frame during each of the eight attempts returns `:stale-save-basis` without a committed recording. A separate Transit probe checked cache rollover, Unicode, escaping and tag shapes. [Independent replay and logs](independent/README.md)
- The focused run passed 81 tests and 912 assertions, including version 1 archive compatibility and Studio export and restore. The 133-test broader run on the first guard commit had three failures in the existing full-concert replay assertions. [Focused log](full-save-guard-tests.txt) · [Broader run](broader-first-guard.txt) · [Rehearsal PR #944](https://github.com/tolgraven/tolglow/pull/944)

A scheduled put can need another attempt under sustained frame churn, particularly near the file cap. These runs establish ordering and byte limits on a capture sink. They give no frame-time, throughput or physical-device qualification.

## Reproduce

Check out the Tolglow and Afterglow revisions above. Run from Tolglow with `AFTERGLOW_ROOT` set to the paired checkout and `CAPTURE_DIR` set to the absolute path of this evidence directory. Use the normal Leiningen project classpath.

```sh
classpath=$(AFTERGLOW_ROOT="$AFTERGLOW_ROOT" lein classpath)
java -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xms128m -Xmx1024m \
  -Djava.awt.headless=true -cp "$classpath" clojure.main \
  "$CAPTURE_DIR/full-save-guard.clj"
java -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xms128m -Xmx1024m \
  -Djava.awt.headless=true -cp "$classpath" clojure.main \
  "$CAPTURE_DIR/run-focused.clj"
```

The `independent/` directory includes a replay for the race on the first guard commit and its corrected rerun. Frame IDs and which concurrent put succeeds can vary.

## REPL receipt

On a running show, `@(tracks/store! runtime bundle)` waits for the accepted or rejected put receipt. For a manually driven runtime, keep the returned promise, call `show/tick!` to queue the save check, then dereference the promise from outside the owner cycle. [Running-show REPL example](https://github.com/tolgraven/tolglow/blob/216769250e175982e480dfe50ddc70dddae1b540/docs/signal-tracks.md#on-a-running-show) · [Receipt and backup behavior](https://github.com/tolgraven/tolglow/blob/216769250e175982e480dfe50ddc70dddae1b540/docs/signal-tracks.md#backups-and-sharing)
