(require '[clojure.edn :as edn] '[clojure.java.io :as io])

(defn unpack [{:keys [jobs seq]}]
  (let [total (:published-after-submit-ns (last jobs))
        dispatch (:start-after-submit-ns (first jobs))
        wall (reduce + (map #(- (:finish-after-submit-ns %) (:start-after-submit-ns %)) jobs))
        cpu (reduce + (map :cpu-ns jobs))]
    (assert (apply <= (mapcat (juxt :start-after-submit-ns :finish-after-submit-ns :published-after-submit-ns) jobs)))
    {:seq seq :total-ms (/ total 1e6) :first-dispatch-ms (/ dispatch 1e6)
     :job-cpu-ms (/ cpu 1e6) :job-wall-minus-cpu-ms (/ (- wall cpu) 1e6)
     :accounting-between-jobs-ms (/ (- total dispatch wall) 1e6)}))

(defn report [{:keys [bpm phase batches stock-budget bank-thread-cpu-ns]}]
  (let [ordered (sort bank-thread-cpu-ns)
        rows (mapv unpack batches)]
    {:bpm bpm :phase phase :published (get-in stock-budget [:shape-delay-ms :count])
     :bank-only-p999-ms (/ (nth ordered (dec (long (Math/ceil (* 0.999 (count ordered)))))) 1e6)
     :stock-max-ms (get-in stock-budget [:shape-delay-ms :max])
     :batches rows}))

(with-open [input (io/reader (first *command-line-args*))]
  (doseq [line (line-seq input)]
    (prn (report (edn/read-string line)))))
