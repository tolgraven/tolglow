# Capture of CPU field retirement

Source revisions: Tolglow `3305e2abb6b815210889d0629f6c38456cd80dcd` (before) and `0f954cc302f887810eee40e92b49badfde3c73cd` (after). Both use Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`.

The owner launched a spatial wave on a two-worker CPU show with a memory sink. A latch in the first shared-field cache miss held the worker through its deadline. The owner either ended the last cue or stopped the show. The replay then let the worker finish and queried the two original evaluator objects with `reuse/retains?`. The PNG and GIF display these recorded counts.

The same standalone probe on both revisions uses the existing real show test fixture. With Tolglow and its pinned Afterglow checked out as siblings, run this from each Tolglow checkout:

```bash
java -Djava.awt.headless=true -cp "test:dev:$(lein classpath)" clojure.main /path/to/count-retained.clj
```

The before run intentionally exits with two failed assertions. The after run must pass both release and shutdown. The production regression also exercises the distributed predictive sampler and relaunch.
