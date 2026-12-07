(ns tolglow.perf.composition-survey
  "Which native-layer composition each frame of the showcase timelines gets.

  The general layer path costs tens of milliseconds per modifier on a large
  rig, against a fraction of a millisecond on typed colour columns (#1245).
  This plays every showcase timeline on a manual clock with a capture sink and
  counts `[:status :composition]` per frame: `:typed`, `:none` or the general
  path's fallback reason. For each fallback reason it lists the running cue
  sets and the frame time, so the commonest reason can move to the typed path
  first.

      lein with-profile +benchmark run -m tolglow.perf.composition-survey [seed]

  Nothing leaves the process."
  (:require [clojure.pprint :as pprint]
            [tolglow.bench-show :as bench]
            [tolglow.show :as show]
            [tolglow.showcase :as showcase]
            [tolglow.showcase.timeline :as timeline]))

(defn- quantile [xs q]
  (when (seq xs)
    (let [v (vec (sort xs))]
      (nth v (min (dec (count v)) (long (Math/floor (* q (count v)))))))))

(defn- survey-timeline [seed source]
  (let [frame-ms 25
        beats-per-ms (/ (:bpm source) 60000.0)
        bar-ms (/ (:beats-per-bar (:meter source)) beats-per-ms)
        bars (/ (timeline/position->beats (:length source) (:meter source))
                (:beats-per-bar (:meter source)))
        runtime (show/create-runtime {:model (showcase/model {:seed seed}) :workspace-options nil
                                      :worker-timeout-ms 60000 :sink (bench/capture-sink)})]
    (try
      (#'showcase/start-player! runtime {:timeline source :origin 0.0} nil)
      (let [rows (loop [t 0 rows []]
                   (if (> t (+ (* bars bar-ms) frame-ms))
                     rows
                     (do (show/tick! runtime t)
                         (let [{:keys [status model]} @(:state runtime)]
                           (recur (+ t frame-ms)
                                  (conj rows {:composition (:composition status)
                                              :frame-ms (:frame-ms status)
                                              :cues (into (sorted-set) (map :cue-id) (vals (:instances model)))}))))))
            by-kind (group-by :composition rows)]
        {:timeline (:id source) :bars bars :frames (count rows)
         :composition (frequencies (map :composition rows))
         :frame-ms (into (sorted-map)
                         (for [[kind rs] by-kind :let [ms (keep :frame-ms rs)]]
                           [kind {:p50 (quantile ms 0.5) :p95 (quantile ms 0.95) :max (when (seq ms) (apply max ms))}]))
         :fallback-cues (into (sorted-map)
                              (for [[kind rs] by-kind :when (not (#{:typed :none} kind))]
                                [kind (->> (frequencies (map :cues rs)) (sort-by (comp - val)) (take 8) vec)]))})
      (finally (show/stop! runtime)))))

(defn -main [& [seed-text]]
  (let [seed (if seed-text (parse-long seed-text) showcase/default-seed)]
    (try
      (binding [pprint/*print-right-margin* 160]
        (pprint/pprint {:benchmark :composition-survey :seed seed
                        :source-revisions {:tolglow (bench/revision ".")
                                           :afterglow (bench/revision ((requiring-resolve 'tolglow.build-manifest/fork-path)))}
                        :timelines (mapv (partial survey-timeline seed) (vals showcase/timelines))}))
      (finally (shutdown-agents)))))
