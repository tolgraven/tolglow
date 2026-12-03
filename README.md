# Studio timeline transport trace

Both lines come from the production ClojureScript timeline reducer. A simulated monotonic clock advances between two committed playing samples. Fifty milliseconds into that transition the server commits pause at the same beat and show timestamp. The graph samples the displayed beat every ten milliseconds. The animation slows down that same trace for legibility.

The baseline is Tolglow 56048ae639311905f7555e1b7ef5758fd84eb5ae. The corrected reducer is eec5f2d9fdfb97a2ab327a06bd8d84fab22ed363. To reproduce, compile clock_trace.cljs for Node with both versions of timeline_model.cljs on the classpath, renaming the baseline namespace to baseline.timeline-model. Run the resulting JS and save its output to clock-trace.json. Run python3 draw.py with Pillow installed to rebuild the images.
