(ns tolglow.perf.weighted-radial-meter
  "Count certified readers and radial miss classes with the metered Afterglow patch."
  (:require [afterglow.spatial.beam]
            [tolglow.perf.weighted-live.scene :as scene]
            [tolglow.perf.weighted-membership]
            [tolglow.show :as show]))

(defn -main [& [pixel-arg]]
  (let [pixels (parse-long (or pixel-arg "20000"))
        counters (ns-resolve 'afterglow.spatial.beam 'radial-experiment-counts)
        create-runtime show/create-runtime]
    (when-not counters
      (throw (ex-info "Expected Afterglow with radial-meter.patch applied" {})))
    (with-redefs [show/create-runtime #(create-runtime (assoc % :worker-timeout-ms 10000))]
      (let [{:keys [model volume-ids]} (scene/build pixels)
            fixed-show (requiring-resolve 'tolglow.perf.weighted-membership/fixed-show)
            fixed-step (requiring-resolve 'tolglow.perf.weighted-membership/fixed-step)
            runtime (fixed-show model)
            indices [0 pixels (+ pixels 1) (+ pixels 2)]
            run! #(fixed-step runtime volume-ids indices %)]
        (try
          (dotimes [i 4] (run! i))
          (let [before (counters)
                packets (reduce (fn [total i] (+ total (count (:packets (run! i))))) 0 (range 4 12))
                delta (merge-with - (counters) before)]
            (prn (assoc delta :frames 8 :packets packets :effect-worker-timeout-ms 10000)))
          (finally (show/stop! (:runtime runtime)) (shutdown-agents)))))))
