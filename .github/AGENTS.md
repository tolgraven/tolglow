# CI

Keep focused and full parity lanes visible, with nonzero failure propagation.
Use the checksum-verified Leiningen bootstrap and the canonical project profiles. The
companion Afterglow revision is the `checkouts/afterglow` submodule gitlink; check out
with `submodules: true` (or read `git rev-parse HEAD:checkouts/afterglow`) instead of
writing SHAs into workflows, and move it deliberately after paired changes.
A historical baseline job is not evidence for a changed dependency branch.
Keep Java 17/21 coverage separate from claims about locally observed runs.

## Pull request evidence

Include a still image and a short GIF or video in every PR description. Use a
running build, a simulator with identified input, or a replay of captured
runtime output. Give the build revision and the actions a reviewer is seeing.
Update both when the demonstrated behavior changes. For a 3D change, capture
the moving scene at a representative camera angle and include the touch layout
when its behavior changes. For a performance change, show the measured workload,
units and missed deadlines alongside the typical result.

Attach the media directly on GitHub or use commit-pinned links to a dedicated
media branch. Open the published still and recording from the PR to confirm
both are readable. Keep binary review captures off the application branch.
