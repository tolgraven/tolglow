(ns clock-trace
  (:require [tolglow.studio.timeline-model :as current]
            [baseline.timeline-model :as original]))

(defn capture [accept position]
  (let [sample {:beat 10.4 :time-ms 1200 :playing? true :epoch 1}
        first-sample (assoc sample :beat 10 :time-ms 1000)
        first-state (accept nil first-sample 5000)
        transition (accept first-state sample 5200)
        pause (accept transition (assoc sample :playing? false) 5250)]
    {:before (position transition 5250)
     :sample (:sample pause)
     :trace (mapv (fn [ms]
                    {:ms (- ms 5200)
                     :beat (position (if (< ms 5250) transition pause) ms)})
                  (range 5200 5421 10))}))

(defn -main []
  (println (js/JSON.stringify
             (clj->js {:original (capture original/accept original/position)
                       :candidate (capture current/accept current/position)}))))

(set! *main-cli-fn* -main)
