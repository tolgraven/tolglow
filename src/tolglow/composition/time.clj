(ns tolglow.composition.time
  "Authoring facade over the shared explicit musical clock."
  (:require [afterglow.time :as time]))

(def default-meter time/default-meter)

(def normalize-meter time/normalize-meter)

(def validate-duration time/validate-duration)

(def normalize-duration time/normalize-duration)

(def duration->beats time/duration->beats)

(def frame-clock time/frame-clock)

(def coordinate time/coordinate)

(def start time/start)

(def sample time/sample)

(def estimate-ms time/estimate-ms)

(defn interval-position
  "The exact beat at a number of musical intervals from beat zero."
  [beats-per-interval intervals]
  (*' (rationalize beats-per-interval) (rationalize intervals)))

(defn beat-double
  "Round once to the published beat coordinate."
  [beat]
  ;; Ratio.doubleValue rounds to DECIMAL64 first. That can collapse doubles
  ;; beside a grid line onto the line.
  (if (ratio? beat)
    (.doubleValue (.decimalValue ^clojure.lang.Ratio beat java.math.MathContext/DECIMAL128))
    (double beat)))
