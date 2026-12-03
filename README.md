# Independent Studio audio selection review

Tolglow `04a3a10edae4de5ddea47f5b75e3c52978460495`, with Afterglow `4463c67c4158d02cee39041abb25bc2f230a2999`. The local ClojureScript harness runs Studio's registered re-frame handlers and reads the actual rendered control attributes. The harness observes the emitted HTTP effects and supplies the corresponding capture status transitions.

The two original regressions passed. The two-client replay observed the initiating window select the newer device from published state, then emit the earlier device in a later Start request after the original acceptance arrived. [Exact-head GitHub review](https://github.com/tolgraven/tolglow/pull/1044#pullrequestreview-6166721233) · [Inline finding](https://github.com/tolgraven/tolglow/pull/1044#discussion_r4782354595)

Naut's production Chrome receipt used the exact reviewed frontend and a companion Core Audio host. Its physical BlackHole input delivered 25,920 frames after a delayed Start response while the original stable ID survived rename and namesake substitution. [Naut browser receipt](https://github.com/tolgraven/tolglow-ci/tree/b64988cd61a9fc172845c4f472fc2ddca6a51c0a/studio-audio-review)

The exact-head focused replay ran 124 tests and 1,022 assertions with one failure and zero errors. The failure was the subsequent Start posting `coreaudio:original` after the newer run had selected `coreaudio:newer`. The test includes distinct capture run IDs. It confirmed the initiating window's disabled controls, the second window's enabled Stop/device/Start controls, and the generation fence after closing and reopening Connections.

## Replay

Use the reviewed Tolglow and Afterglow sources in a disposable checkout with its ordinary Studio dependencies. Copy `provider_review_test.cljs` to `src/studio/tolglow/studio/provider_review_test.cljs`, then run `npm run studio:test`. For the focused run, set the `:studio-test` build's `:ns-regexp` in the disposable checkout to `"^tolglow[.]studio[.]provider-review-test$"`. The harness also loads the existing event-test namespace. On the reviewed revision, expect exactly the one two-client failure shown in `studio-review.log`.
