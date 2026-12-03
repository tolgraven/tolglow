# Java 25 Live writer verification for PR #1151

The PNG and animated GIF are rendered reports of the hosted failure and the verification recorded in PR #1151.

The original Java 25 hosted pure lane at `b8588029476a32ac66b1a999a10ec6be1c7c15a5` observed zero writer threads where it expected one, followed by a zero-argument call to `clojure.core/<` in the ordering assertion. Local original-test repeats failed the global writer count in 14 of 15 iterations. [Hosted job](https://github.com/tolgraven/tolglow/actions/runs/47226100608/job/144680946695) · [Exact hosted excerpt](hosted-failure.log)

The replacement at PR head `0b2549e195af7603f86795903f663116a708e2f0` used Java 25 and Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. On the exact CI merge for #1144, it passed 25 of 25 repeats with 15 assertions per repeat. On master `708ffe1e858158b402f2a05125874bf5710f5eac`, all 23 Live device namespace tests passed with 273 assertions. The candidate pure suite passed 2,827 tests and 233,470 assertions. In a separate temporary test copy that ran the writer inline, the owner-progress assertions failed as expected. [PR verification](https://github.com/tolgraven/tolglow/pull/1151) · [Pinned verification summary](naut-pr-verification.json)
