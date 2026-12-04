# Feeding rich keyhole colour writes to the existing typed compositor

This experimental wrapper exercises the normal capture-only rich-output show fixture. It intercepts the one validated 192-row modifier block, constructs a colour column for the same fixture indices and calls the existing typed planner. It asserts the expected path before comparing the rich fixture values, target order and full captured packets with the general compositor. The fixture sets modifier opacity to 1.0 and 0.6 in separate cases. The code assumes the specific measured input shape and is intended only for this comparison.

Use JDK 21 and Leiningen with Tolglow at `8614025ae58d496b9a1fa56b96f9595a8f205941` and a sibling Afterglow at `b17bd35872e738fc4befb95d04f00c369b153d16`. From the Tolglow checkout, run the following with the absolute location of the downloaded probe.

```sh
lein with-profile +test run -m clojure.main /path/to/probe.clj
```

The cloud replay ran against application source at Tolglow `9cfb8f7d55e939fab975134fed9cb1243ebda179` paired with the above Afterglow revision. The two Tolglow commits differ only in CI workflow pins. Each case matched 12 frames across three ArtDMX universes. This establishes first-case compatibility. Throughput, full range of blend modes, fault paths and exact numeric semantics outside this fixture still need qualification. [Issue #908](https://github.com/tolgraven/tolglow/issues/908)
