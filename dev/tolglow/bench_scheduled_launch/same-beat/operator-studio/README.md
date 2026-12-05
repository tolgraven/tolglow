# Set and inspect the scheduled launch cap in Studio

In the desktop **Perform** view, scroll to **Goals** and enter `3` under **Launches per beat**. Select **Save limit**. The running show confirms `Configured: 3`. The capture then posts five agent cue launches for beat 240.5. The owner keeps North wash, Back light and Beam sweep and records Low fill and Edge light as `over-budget` refusals at admission.

In **Debug → Agent observation → Read snapshot**, choose `budgets` to inspect the limit and three retained launches, then `sched` to inspect both refusals. The **Scheduled** list in **Perform** shows the three retained cues. The GIF presents five screenshots from the Chromium session.

The browser checked the rendered JSON against the observation endpoint. `agent-owner-receipt.edn` records the result of the `schedule_events` tool call. `repl-schedule.edn` records the public REPL readback and forecast. `studio-state-schedule.json` contains the schedule from Studio’s `/api/state` endpoint.

## Reproduce the capture

From the Tolglow and paired Afterglow revisions in `revisions.txt`, build Studio using `npm run studio:build`. With Chromium and the project’s Node dependencies installed, run the commands below from the Tolglow root. Replace `/path/to/packet` with the directory containing these scripts.

```sh
capture_dir=$(mktemp -d)
java -cp "$(lein classpath)" clojure.main \
  /path/to/packet/capture.clj /path/to/packet/capture.mjs "$capture_dir" operator-form
python /path/to/packet/make-gif.py "$capture_dir"
```

The host binds to loopback, uses Preview output and stores credentials in a disposable directory. The production build ran at the commit in `REVISION`. The final form, production frontend inputs and tracked Studio assets match the Tolglow revision in `revisions.txt`. `studio-assets.sha256` identifies the JavaScript and stylesheet verified against the running server. `browser-report.json` records Chromium’s version, the viewport and the observation read tokens.
