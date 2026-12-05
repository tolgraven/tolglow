(require '[clojure.edn :as edn]
         '[clojure.string :as str])

(defn quantile [q values]
  (let [xs (vec (sort values))]
    (nth xs (dec (int (Math/ceil (* q (count xs))))))))

(defn emit! [arm k unit scale xs]
  (println (str/join "\t" (concat [arm k unit (count xs)]
                                  (map #(/ (double (quantile % xs)) scale) [0.5 0.95 0.99 1])))))

(println "arm\tmetric\tunit\tn\tp50\tp95\tp99\tmax")
(doseq [[arm lookup-path paced-path] (partition 3 *command-line-args*)]
  (let [lookup (edn/read-string (slurp lookup-path))
        paced (edn/read-string (slurp paced-path))
        rows (group-by :phase (:raw paced))
        posts (:agent-post rows)]
    (doseq [[pos n] [[0 1] [1 64]]
            [k unit divisor] [[:cpu-ns "ms" 1e6] [:wall-ns "ms" 1e6] [:bytes "bytes" 1.0]]]
      (emit! arm (str "resolve-" n "-" (name k)) unit divisor
             (map #(get (nth % pos) k) (:samples lookup))))
    (doseq [phase [:agent-post :operator-post :due]]
      (emit! arm (name phase) "ms" 1e6 (map :wall-ns (get rows phase))))
    (doseq [k [:before-submit :events :enqueue :owner-tick :after-tick]]
      (emit! arm (name k) "ms" 1e6 (map #(get-in % [:stages-ns k]) posts)))))
