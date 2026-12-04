(require '[clojure.edn :as edn] '[clojure.java.io :as io])

(defn- records [root arm fork]
  (let [path (io/file root (format "%s-%s.edn" arm fork))]
    (when (.isFile path)
      (with-open [reader (io/reader path)]
        (mapv edn/read-string (filter #(.startsWith ^String % "{") (line-seq reader)))))))

(defn- median [values]
  (let [sorted (vec (sort values))
        n (count sorted)]
    (if (odd? n)
      (nth sorted (quot n 2))
      (/ (+ (nth sorted (dec (quot n 2))) (nth sorted (quot n 2))) 2.0))))

(defn- normalized [samples key]
  (mapv (fn [{:keys [ticks] :as sample}] (/ (double (key sample)) ticks)) samples))

(defn- render-micro [runs]
  (println "| Workload | Baseline bytes/tick | Candidate bytes/tick | Baseline CPU µs/tick | Candidate CPU µs/tick | Baseline wall µs/tick | Candidate wall µs/tick |")
  (println "|---|---:|---:|---:|---:|---:|---:|")
  (doseq [label [:stable :jittered :fractional-jitter :tempo-edits]]
    (let [[baseline candidate] (for [arm ["baseline" "candidate"]]
                                 (mapcat :samples (filter #(and (= :micro (:kind %)) (= label (:case %))) (get runs arm))))
          stats (for [[key scale] [[:allocated-bytes 1.0] [:thread-cpu-ns 1000.0] [:wall-ns 1000.0]]
                      samples [baseline candidate]]
                  (/ (median (normalized samples key)) scale))]
      (assert (= [10 10] (mapv count [baseline candidate])))
      (println (apply format "| %s | %.0f | %.0f | %.3f | %.3f | %.3f | %.3f |" (name label) stats))))
  (println)
  (doseq [label [:stable :jittered :fractional-jitter :tempo-edits]
          arm ["baseline" "candidate"]]
    (let [forks (filter #(and (= :micro (:kind %)) (= label (:case %))) (get runs arm))
          per-fork (mapv #(/ (median (normalized (:samples %) :thread-cpu-ns)) 1000.0) forks)]
      (printf "%s %s thread CPU fork medians µs/tick %.3f, %.3f\n" (name label) arm (first per-fork) (second per-fork)))))

(defn- render-public [runs]
  (println "| Workload | Targets in beats | Expected logical ms | Baseline fired at ms | Candidate fired at ms | Universe packets, baseline / candidate |")
  (println "|---|---|---|---|---|---|")
  (let [fixtures (fn [arm] (filter #(= :fixtureless (:kind %)) (get runs arm)))]
    (assert (= [6 6] (mapv #(count (fixtures %)) ["baseline" "candidate"])))
    (doseq [[baseline candidate] (map vector (fixtures "baseline") (fixtures "candidate"))]
      (assert (= (:case baseline) (:case candidate)))
      (assert (= 0 (:captured-sends baseline) (:captured-sends candidate)))
      (printf "| %s | %s | %s | %s | %s | %s / %s |\n"
              (name (:case baseline))
              (mapv :target (:observed baseline))
              (mapv :expected-ms (:observed baseline))
              (mapv #(get-in % [:outcome :time-ms]) (:observed baseline))
              (mapv #(get-in % [:outcome :time-ms]) (:observed candidate))
              (:captured-sends baseline) (:captured-sends candidate)))))

(let [[root] *command-line-args*
      runs (into {} (for [arm ["baseline" "candidate"]]
                      [arm (let [forks (into (records root arm 1) (records root arm 2))
                                 public (records root arm "public")]
                             (if (seq public)
                               (into (filterv #(not= :fixtureless (:kind %)) forks) public)
                               forks))]))]
  (render-micro runs)
  (println)
  (render-public runs))
