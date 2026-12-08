(ns tolglow.perf.guard-checks
  "Owner-tick cost of scheduler guards checked every frame (#645): the
  worst case of 256 pending events, each with four predicates, all checked
  continuously. Prints per-frame milliseconds for check-guards (the pass
  advance-runs makes) in three histories: nothing new since the post, a
  newer event of another type (the scan case), and with no no-event guard."
  (:require [tolglow.demo :as demo]
            [tolglow.event-subscribers :as sub]
            [tolglow.human-holds :as holds]
            [tolglow.timeline :as timeline]))

(def ^:private check-guards @#'sub/check-guards)

(defn- model-with [guard]
  (let [model (-> (demo/model) (assoc-in [:transport :beat] 0.0)
                  (assoc-in [:variables :audio/energy] 0.7) (assoc-in [:variables :audio :features :time-ms] 0.0)
                  (assoc-in [:variables :mood] 3)
                  (timeline/remember-breakdowns (mapv (fn [i] {:type :audio/breakdown-start :sequence i :time-ms i}) (range 32)))
                  (holds/touch [{:target :variable :variable :x}] {:adapter :push :session-id "p"} nil))]
    (reduce (fn [m batch]
              (:model (sub/apply-operation m {:op :schedule/post :source {:adapter :repl :session-id "repl"}
                                              :command-id (str "c" batch) :time-ms 0
                                              :events (mapv (fn [i] {:op :variable/set :id (str batch "-" i) :variable :other :value i
                                                                     :at {:bar (+ 10 i)} :guard guard :check :continuous})
                                                            (range 64))})))
            model (range 4))))

(defn- measure [label model]
  (let [runs (get-in model [:event-subscribers :runs])
        pass #(check-guards model runs 0.0 100.0)]
    (dotimes [_ 3000] (pass))
    (let [samples (vec (sort (for [_ (range 2000)]
                               (let [t (System/nanoTime)] (pass) (/ (- (System/nanoTime) t) 1e6)))))]
      (println (format "%-34s runs %d cancelled %3d  p50 %.3f ms  p99 %.3f ms  max %.3f ms"
                       label (count runs) (- (count runs) (count (second (pass))))
                       (samples 1000) (samples 1980) (peek samples))))))

(defn -main [& _]
  (try
    (let [passing [{:var "audio/energy" :op :gt :value 0.5} {:var :mood :op :lt :value 5}
                   {:var :mood :op :gte :value 1} {:no-event :audio/breakdown-end}]
          model (model-with passing)]
      (measure "nothing new since the post" model)
      (measure "newer event of another type"
               (timeline/remember-breakdowns model [{:type :audio/breakdown-start :sequence 99 :time-ms 99}]))
      (measure "vars + human idle (all fail last)"
               (model-with [{:var "audio/energy" :op :gt :value 0.5} {:var :mood :op :lt :value 5}
                            {:var :mood :op :gte :value 1} {:human-idle {:target :variable :variable :x} :for {:bars 2}}])))
    (finally (shutdown-agents))))
