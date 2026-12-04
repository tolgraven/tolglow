(ns tolglow.composition.time
  "Authoring facade over the shared explicit musical clock."
  (:require [afterglow.control.quantization :as quantization]
            [afterglow.time :as time]))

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

(def beat-double quantization/beat-double)
