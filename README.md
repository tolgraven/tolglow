# Arrangement placement through the loopback companion

These figures visualize the actual JSON receipts from a real loopback HTTP bridge with an injected Live Set. The replay asked to copy a 5.375-beat take over the span beginning at beat 16.375, then repeated the request using the same ID. The Set returned either the requested duration, a shortened clip or an extended clip. Each case made exactly one external write.

In disposable checkouts of Tolglow at `eccfe3b56cac1dad041646e603fef26c651441b7` and `3d107fbfb3c2dc90b7ecfff3b3d791e5a9d41882`, copy `replay.cjs` to the checkout root and run `node replay.cjs`. Compare the output with `before.json` and `after.json`. The latter revision also passed all 79 companion tests and the independent seven-case loopback replay recorded in `boundary-cases.json`.

At follow-up revision `cf057688111788bcc43aa4ba670725fcaaed00d0`, `endpoint.cjs` also tests independent LiveAPI rounding of clip length and end beat. The full 2/3-beat clip succeeded. Where the next clip falls inside the rounding uncertainty, the companion refuses to write. A genuine one-tick overlap also produced zero writes. All 80 companion tests passed. This remains a loopback replay with a simulated Set.
