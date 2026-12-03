# Studio timeline transport trace

Both lines come from the production ClojureScript timeline reducer. A simulated monotonic clock advances between two committed playing samples. Fifty milliseconds into that transition the server commits pause at the same beat and show timestamp. The graph samples the displayed beat every ten milliseconds. The animation slows down that same trace for legibility.

The baseline is Tolglow 56048ae639311905f7555e1b7ef5758fd84eb5ae. The corrected reducer is eec5f2d9fdfb97a2ab327a06bd8d84fab22ed363. To reproduce, compile clock_trace.cljs for Node with both versions of timeline_model.cljs on the classpath, renaming the baseline namespace to baseline.timeline-model. Run the resulting JS and save its output to clock-trace.json. Run python3 draw.py with Pillow installed to rebuild the images.

## Release browser interaction

The PNGs named zoom-* and report.json come from the optimized Studio browser route on the corrected commit, using dev/studio/timeline-browser-qa.mjs in zoom mode with a capture-only loopback show. The host served the local release bundle byte for byte. The check waits for the ruler geometry as well as the zoom text at each stop and opens a specific event from the crowded timeline. production.sha256 identifies the served JavaScript.

The combined-phone folder records an independent 390 CSS pixel replay of #1073 and #1074 together on master dbdd2c2c. Prospective tree daa5fbe3b7d9fa9fa27e71f90027ad0a9fafe7de. The host accepted live loopback connections while the browser temporarily withheld reconnections. The test read the frozen and restored ruler, zoom and connection status. The three stills show consecutive states of that run.
