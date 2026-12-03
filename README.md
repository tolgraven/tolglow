# Recorded Push take and agent observations

Tolglow `4d7e9cdf3ce038d7422a8515e469e5d3d5f7638a` with Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The two controller writes come from the version-one ordered Transit fixture checked into Tolglow. Each run reads that file anew, starts Ember and Breathe on a fresh capture-only show owner and records the agent's full-profile digest and Ember level after every commit. Both cue rows remained running and neither instance had a recorded fault on any tick. Each column in the images corresponds to one tick. The JSON contains all four runs and the full digest strings.

From the Tolglow checkout, `lein test tolglow.agent-observation-test` runs the regression. To regenerate the JSON, run the sibling capture.clj with clojure.main on the Leiningen test classpath and pass the desired JSON path as its argument. From this evidence directory, run `python3 draw.py` with Pillow and DejaVu Sans installed to regenerate the still and animation.
