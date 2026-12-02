# Tolglow #969 signal-track import receipt

![Captured signal-track import receipt showing four owner frames and three sink publications during preparation, followed by one accepted store commit.](signal-import.png)

[Short GIF](signal-import.gif) · [Baseline capture](baseline.json) · [Candidate capture](candidate.json) · [Focused test log](focused-tests.txt)

The capture used a rehearsed show model, synthetic signal rows and an in-memory output sink. The GIF highlights event order. Its frame durations are presentation settings.

## Observed results

| Check | Archived #944 `3db0d8ba` | Candidate #969 `09dd62f8` |
| --- | --- | --- |
| One-row control digest | One call on the lighting owner tick | One call on the submitting thread |
| 4,096-row digest | One call on the lighting owner tick | One call on the submitting thread |
| Manual admission receipts | Accepted and stored bundles matched | Accepted and stored bundles matched |

With the candidate’s submitting thread paused at digest entry, the owner committed frames **3, 4, 5 and 6**. The sink published frames **2, 4 and 5** during the hold. The recording was absent and the owner had made zero store commits. Releasing the caller yielded one accepted receipt, one owner commit and 4,096 matching stored rows. A 187,669-byte full backup restored the same version-one bundle in a fresh runtime. [Scheduled capture](candidate.json)

The focused run covered the live store’s conservative 8 MiB admission budget, cache-dependent Transit size, epoch fencing, and restore of a version-one recording with its original digest and metadata. The 16 MiB full-show file limit remains in place. [Focused test log](focused-tests.txt)

## Reproduce

Use Java 21 and Leiningen with the Tolglow revisions below, paired with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Put this directory outside the checkouts and set `CAPTURE_DIR` and `AFTERGLOW_ROOT` to absolute paths. The script constructs the same 1-row and 4,096-row inputs and asserts the stage and receipt invariants.

From the archived Tolglow checkout at `3db0d8ba1faa77f3f7fbb4bf5413022713a25836`, run

```sh
AFTERGLOW_ROOT="$AFTERGLOW_ROOT" lein trampoline run -m clojure.main \
  "$CAPTURE_DIR/capture.clj" baseline \
  3db0d8ba1faa77f3f7fbb4bf5413022713a25836 \
  b80b3452fd36fa34712bffc4abcf3521f6c6c5ee > "$CAPTURE_DIR/baseline.json"
```

From the candidate checkout at `09dd62f85f79b0939b3a6b65487bf3aea051c48f`, run

```sh
AFTERGLOW_ROOT="$AFTERGLOW_ROOT" lein trampoline run -m clojure.main \
  "$CAPTURE_DIR/capture.clj" candidate \
  09dd62f85f79b0939b3a6b65487bf3aea051c48f \
  b80b3452fd36fa34712bffc4abcf3521f6c6c5ee > "$CAPTURE_DIR/candidate.json"
```

Run `python "$CAPTURE_DIR/render.py"` with Pillow and DejaVu Sans installed. A scheduler run may produce different frame IDs and counts. The script waits for at least three committed owner frames and three sink publications during the hold.

## Complete backup limit

In a separate synthetic replay on `93f9c6e49c42d0cd2edf404a43196defe04346ae`, the show starts with 15 MiB of text in a portable extension. Its first full export is 15,744,893 bytes. The owner then accepts one recorded track with one row and 2 MiB of attachment metadata. The signal store fits its 8 MiB budget, but the next full export is refused at the 16 MiB file limit. The replay uses manual ticks and opens no output device. [Probe source](whole-file-limit.clj) · [Observed output](whole-file-limit.txt)

From that Tolglow checkout with Java 21 and the same paired Afterglow revision, run

```sh
AFTERGLOW_ROOT="$AFTERGLOW_ROOT" lein trampoline run -m clojure.main \
  "$CAPTURE_DIR/whole-file-limit.clj" > "$CAPTURE_DIR/whole-file-limit.txt"
```
