# Grid receipt ordering on a 64-launch beat

Afterglow's grid tick sorts due entries by exact due beat and intake order. The previous comparison built two vectors per comparison. The draft reads the same fields from the two receipts and compares intake order only when the due beats match. The mixed-boundary regression crosses the persistent array-map threshold and verifies intake order within adjacent integer and fractional due beats. The launch preparation worker and definition-only admission proposal remain on their existing Tolglow paths. [Tolglow #918](https://github.com/tolgraven/tolglow/issues/918) · [Tolglow #940](https://github.com/tolgraven/tolglow/issues/940)

The Linux comparison uses Tolglow `4416ca0063fae640e8730d7d3017e634a8ae5bf4` and Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`, with OpenJDK 21.0.13, one effective processor, and a 2 GiB G1 heap in a shared 4-CPU container. The stock mixed fixture has 2,112 fixtures and 100 standing instances before the 64 scheduled one-shot launches. The diagnostic captures three real fully prepared due-beat snapshots from the stock owner and replays the same immutable inputs in both orders. Added publication wait occurs while collecting snapshots, outside the replay measurements. Each arm measures 120 iterations after warmup.

| Scope | Stock allocation p50 | Candidate allocation p50 | Paired allocation reduction p50 | Paired CPU change p50 / p95 |
| --- | ---: | ---: | ---: | ---: |
| Grid tick | 257.98 KiB | 143.90 KiB | 114.08 KiB | −0.048 / +0.071 ms |
| Complete grid admission | 2,754.45 KiB | 2,641.87 KiB | 114.08 KiB | −0.143 / +11.294 ms |

Every complete grid admission matched the original owner model and ordered receipts with all 64 preparations installed. Allocation fell at least 112.54 KiB in every pair. The two scopes overlap. Allocation and CPU cover their respective replay scopes, excluding rendering, publication, comparator verification and model equality checks. The shared-host CPU tails and these isolated transitions leave whole-owner wall time open.

![Owner-thread allocation saved per replayed 64-launch beat](grid-receipt-allocation.png)

The separate real show capture compared both code paths in inline, prepared-ahead, and prepared-thread modes using explicit fixture targets or fixture-ID selectors. The 12 runs each matched all 100 ordered ArtDMX frame digests. The aggregate digest was `8bb30ba2bc66fe7ca5cc0dd8160df62473281202e2214d20b5fac46edb96ebd1`. Every prepared cell installed all 128 launches. All packets went to memory. [Complete raw samples and frame digests](replay.log)

On current Afterglow `3895916f043771ccb8765b3af5167b30acf510ee`, candidate `549c47ba0e54bdc1fe2990fd38d73ccd5c22fda2` passed every control and codec test namespace, 357 tests with 29,985 assertions, and the definition-spacing checker. The candidate's quantization source matches the replay candidate byte for byte. [Current test receipt](current.log) Tolglow `d6778384d94686b38e1a1dce8215c16886d09552` with the same candidate passed 31 focused launch, admission and cue-timing tests with 4,829 assertions. [Paired test receipt](current-paired.log)

The stock 20-burst owner wall p50 under 8 ms at sampled one-minute load under 4 remains a separate Naut qualification.

## Reproduce

Use checkouts containing the two recorded source SHAs and a Maven cache with the listed artifacts. Set `TOLGLOW_918_JAVA` if the requested Java binary differs from `java`.

```bash
sha256sum -c SHA256SUMS  # or shasum -a 256 -c SHA256SUMS on macOS
TOLGLOW_918_MAVEN_CACHE=/path/to/cache ./replay.sh /path/to/tolglow /path/to/afterglow
```

The optional `stock-bursts` and `candidate-bursts` modes run the same stock capture-only 20-burst benchmark in fresh processes. The candidate arm changes only the quantization source file in the scratch checkout. Record per-arm owner wall/CPU/allocation and sampled one-minute load on the independent Mac before interpreting either wall result.
