# Review follow-up for Tolglow #1165

Candidate `574a4ca18d8c4e389ace031e1cadfbff20c095d2`. The green runs use prospective merge tree `d8bfda617cff8a0e906a5ff07b4e92a1f2c0fea2` on Tolglow `e1d0f914d97cbaa77e6636006d4a389c0ae67767` and Afterglow `3895916f043771ccb8765b3af5167b30acf510ee`.

`before.log` uses previous head `48c5b51f` and its paired Afterglow revision. The same regression tests reproduce a patch save retargeting an orphaned string knob to a keyword namesake, a rejected REPL save enabling the previous graph, and a knob-authored four-beat morph retaining its old bar unit. The latter case covers both direct and enveloped turns, followed by a meter change.

`merged.log` records the passing focused JVM run with the three regressions. The Chromium replay serves the verified release bundle against the updated owner. The replay saves and reopens both typed knob routes, refuses an invalid REPL route while the old graph is disabled, and refuses a Studio save once its text knob has been removed. The prior patch and keyword knob stay as they were. The Browser replay uses a preview sink and synthesized stems.
