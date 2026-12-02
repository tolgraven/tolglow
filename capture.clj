(require '[afterglow.control.model :as model]
         '[afterglow.control.model-test :as mt]
         '[clojure.test :as t]
         '[clojure.data.json :as json])
(let [domain model/apply-domain-command
      rows (atom [])]
  (binding [t/*report-counters* (ref t/*initial-report-counters*)]
    (with-redefs [model/apply-domain-command
                  (fn [show command reducer]
                    (let [result (domain show command reducer)]
                      (swap! rows conj {:status (get-in result [:ack :status])
                                        :code (get-in result [:ack :code])
                                        :details (get-in result [:ack :details])
                                        :identical (identical? show (:model result))
                                        :events (mapv (comp str :type) (:events result))})
                      result))]
      (t/test-vars [#'mt/a-retarget-conflict-inside-a-domain-reducer-is-a-structured-rejection]))
    (prn @t/*report-counters*)
    (assert (zero? (+ (:fail @t/*report-counters*) (:error @t/*report-counters*))))
    (assert (= [:rejected :accepted] (mapv :status @rows)))
    (spit "result.json" (json/write-str {:cases @rows :counts @t/*report-counters*}))))
(shutdown-agents)
