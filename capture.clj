(require '[clojure.test :as t]
         '[clojure.data.json :as json]
         '[tolglow.agent-observation-test :as suite])

(let [observe #'suite/archived-take-observations
      replay @observe
      lanes (atom [])
      capture (fn [workers]
                (let [frames (replay workers)]
                  (swap! lanes conj {:workers workers :frames frames})
                  frames))
      result (with-redefs-fn {observe capture}
               #(t/run-tests 'tolglow.agent-observation-test))]
  (spit (first *command-line-args*) (json/write-str {:tests result :lanes @lanes}))
  (shutdown-agents)
  (System/exit (if (t/successful? result) 0 1)))
