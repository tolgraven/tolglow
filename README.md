# macOS helper source provenance fixture

The still and animation compare Linux fixture runs of `bundle-macos` at Tolglow `d12b31177b00419f09556baffd86d683640fe822` and `8cea4ed0380158e400c1315d9053d429f4a69120`. They show the synthetic source markers observed by the signing stub and the focused regression result at each revision.

The two miniature Git repositories record their HEADs in the source manifest. Their indexes contain staged marker changes. The fixture uses stub Java, helper build scripts and signing, then stops before Xcode. The graphics document package source selection in [Tolglow #1153](https://github.com/tolgraven/tolglow/pull/1153).
