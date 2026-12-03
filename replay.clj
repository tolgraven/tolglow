(require '[clojure.data.json :as json]
         '[clojure.test :as t]
         '[tolglow.agent-observation :as ao]
         '[tolglow.agent-observation-test]
         '[tolglow.automation.red-show :as red-show])
(let [input {:runtime-id "reference" :frame-rate 40 :state {:model (red-show/model) :output {}}}
      actual (ao/observe (ao/create-store) input {:profile :full :session "planner"})
      example (json/read-str (slurp "docs/research/native-agent/examples/observation.snapshot.json"))]
  (spit (System/getenv "LEGEND_RECEIPT")
        (json/write-str {:owner (get-in actual ["sched" "legend"])
                         :example (get-in example ["sched" "legend"])})))
(let [outcome (t/run-tests 'tolglow.agent-observation-test)]
  (System/exit (if (zero? (+ (:fail outcome) (:error outcome))) 0 1)))
