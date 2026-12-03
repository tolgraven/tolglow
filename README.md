# Recovering reference-only signal recordings

The archived writer `03eb78d2ad195bbc60aa7a418183c85a00aa298b` uses two layers. The show document holds recording IDs, each bundle's SHA-256, byte length, and summary under `[:extensions :tolglow.signal-tracks/recordings :recordings]`. The actual rows and their per-track hashes live in bundle files. The archive's ordinary `save-show!` exports the named bundles under `<save-path>.signal-tracks/`. The archive's working autosave and the Studio show document export carry references only. The autosave can be paired with the old runtime's configured file store if it still exists. With the default in-memory store, a working autosave leaves just the references after the process ends unless a manual backup or separate bundle survives.

The original reader restored both bundles from the complete manual backup. It reported both as missing when it loaded the autosave by itself, then recovered both when pointed at the archived configured store. The manual and autosave show documents were byte-identical in this fixture. The difference was where each path wrote the separate bundles.

## Compatibility

| Paths exercised | Master `d07b39fe` | Ordered reader `31f68688` (#1003) |
| --- | --- | --- |
| Load the archived complete manual backup, a copy without sidecars, or a copy with one same-size corrupt sidecar | Show loads and keeps its two reference entries. The recording list is empty. | Same |
| Load the archived working checkpoint through Show Recovery | Show loads and keeps both references. The recording list is empty. | Same |
| Save the restored show to a fresh path | References survive. The new path gets no sidecar files. | Same |
| Verify the synthetic sidecar bytes, then submit their two ordered version-one bundles through `recorder/store!` | The older bundle reader rejects the ordered rows. | Both puts complete. An inline backup restores both recordings with their original metadata, rows, and hashes. The two shared tracks are kept only once. |

An accepted restore receipt confirms the show was installed. To establish signal recovery, inspect the recording list or retrieve each bundle. Recovering rows requires the matching sidecar or a byte-identical copy in the archived configured store. The public `store!` calls in this fixture import the validated bundles one at a time. They preserve the old reference extension as well.

## Recover a verified bundle at the REPL

Use the ordered reader. Restore the original show first. Identify the old reference by recording ID and match its length, SHA-256 and recording ID to a bundle from the archived file store or the manual backup's sibling directory. The fixture verifier shows those checks on known inputs. On a running show, submit the decoded bundle and wait for its owner receipt.

```clojure
(require '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])

(def receipt (recorder/store! runtime (tracks/validate-bundle verified-bundle)))
(deref receipt 5000 :pending)
(recorder/bundle runtime (get-in verified-bundle [:recording :id]))
```

Once the receipt is accepted and the bundle is present, save the recovered show to a new path with `show/save-show!`. The resulting file carries the recovered tracks inline. Preserve the original checkpoint and its store while resolving missing, corrupt or rejected bundles.

## Automatic recovery gap

An automatic conversion still needs an off-owner, all-or-none preparation and adoption path. It must resolve the selected checkpoint's referenced hashes in a bounded source, check raw bytes against the recorded length and SHA-256, validate decoded recording identity and per-track hashes, and check the whole prepared store and backup together. The old writer allowed up to 256 recording references and a 256 MiB store by default. New imports must fit 64 recordings, 1,024 unique tracks, the 8 MiB signal budget and the complete 16 MiB UTF-8 backup limit. The signal cap is measured under the current encoded-size admission rules. A sum of old file lengths is insufficient. A previous complete inline backup already accepted under the 16 MiB file limit has a separate restore path.

## Rerun the checks

Use a Tolglow source checkout at the stated revision, paired with Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. Run from the application checkout. Set `evidence` to the absolute path of this fixture checkout.

```sh
lein run -m clojure.main "$evidence/check-sidecar.clj" "$evidence/fixture" legacy-inline
```

Run the same command with `ordered` on `31f68688df942ed186c638f889d3ce821ad8e92f` to check explicit recovery. The verifier reads small synthetic inputs, writes variants in a temporary directory and exercises the existing show and single-bundle APIs with a memory sink.

`write-old-fixture.clj` generated the fixture through the archived writer's real `store!`, `save-show!` and working-autosave paths, paired with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. For provenance, the initial bundle is the existing synthetic ordered fixture from #1003. The second keeps the same tracks with a different recording ID. Run the generator from an archived writer checkout with the output directory and `ordered-input.transit.json` as its two arguments. The archived source revision is required only to regenerate the inputs. The fixture contains no operator show, device or private capture data.
