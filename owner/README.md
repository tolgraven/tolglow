# Saved-link envelope owner replay

Run the replay with Java 21 and the paired Afterglow checkout at
`b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`.

```bash
./run.sh /path/to/tolglow <tolglow-commit> /path/to/afterglow
```

The optional fourth argument is a saved Leiningen classpath. The replay uses
only its JAR entries and takes source from the requested Git revision and
paired checkout. Set `TOL967_SNAPSHOT_PARENT` to an existing writable directory
to change the temporary checkout location. Pass `baseline` as the fifth
argument to exercise the full REPL command on a commit predating the partial
edit. The default `candidate` mode also exercises the partial form.
`overlay` is for development and prints the overlaid owner source blob hash.

An unscheduled show runs at 120 BPM with three beats per bar and five bars per
phrase. The script ticks the owner directly and injects its physical clock.
The memory sink encodes the committed fixture bytes into ArtDMX datagrams.
It opens no UDP sockets and uses no physical fixtures.

- Turn one saved continuous link to `5/6`. At beat `0.8` pause clock advancement
  and change its attack from `1/3` to `2/3` bars. Both command forms must
  preserve the ongoing level, velocity and target at that beat. Sample the
  new move and compare its full ArtDMX packets through settling.
- Confirm that `5/7` phrases, `1/3` beat and both exact range endpoints remain
  saved in their original units. The destination schema's display unit stays
  in the projection. The authored unit of a separate variable link stays
  saved when adding and clearing a release.
- Change a range and direction through a full REPL replacement before the
  partial timing save. Both independent REPL fields must survive.
- Reject stale partial saves after a REPL attack edit, release edit,
  destination change or row deletion. The refusal preserves the owner model
  revision, link and motion. Resubmitting with the updated release as its
  baseline then preserves that release and commits the new attack.
- Accept the whole-number wire form of an authored `1.0` without rewriting
  that stage. An invalid duration is refused with its saved link and revision
  unchanged.

The EDN receipt includes the exact revisions, model and packet samples,
full-packet SHA-256 digests, and checks, receipt and packet counts. The
Studio-source command is submitted to the owner queue directly. Browser
rendering and request delivery are covered by the separate Studio replay.

## Recorded runs

`baseline.log` records Tolglow `8c3370ece46042e45d7c97b9608cfde4add3bd66`.
`final.log` records Tolglow `d9d7c659bac57909baf0902596021cf7774e8534`.
Both use the paired Afterglow revision above. The final replay passed 810
checks across 177 captured datagrams and 44 command receipts. The full REPL
edit and partial Studio edit produced the same 47 ArtDMX datagrams.
