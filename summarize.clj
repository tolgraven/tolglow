(require '[clojure.edn :as edn] '[clojure.java.io :as io])
(def folder (first *command-line-args*))
(def runs ["baseline-1" "baseline-2" "candidate-1" "candidate-2"])
(defn cell [row] (mapv row [:scenario :unrelated :op]))
(defn median [xs]
  (let [xs (vec (sort xs)) n (count xs)]
    (/ (+ (xs (quot (dec n) 2)) (xs (quot n 2))) 2.0)))
(defn rows [arm]
  (with-open [r (io/reader (io/file folder (str arm ".edn")))]
    (mapv edn/read-string (line-seq r))))
(def data (into {} (for [run runs
                       :let [[meta & measurements] (rows run)
                             grouped (group-by cell measurements)]]
                    (do
                      (assert (= 20 (count grouped)))
                      (assert (= 16 (:rounds meta)))
                      (assert (every? #(= 16 (count %)) (vals grouped)))
                      (assert (every? #(every? pos? (map :cpu-ns-per-frame %)) (vals grouped)))
                      [run grouped]))))
(defn duration [run key]
  (/ (median (map :cpu-ns-per-frame (get-in data [run key]))) 1000.0))
(println "scenario | unrelated | operation | baseline JVM 1 | baseline JVM 2 | candidate JVM 1 | candidate JVM 2 |")
(println "--- | ---: | --- | ---: | ---: | ---: | ---: |")
(doseq [[scenario count op :as key] (sort (keys (data "baseline-1")))]
  (println (format "%s | %d | %s | %.3f | %.3f | %.3f | %.3f |"
                   (name scenario) count (name op) (duration "baseline-1" key) (duration "baseline-2" key)
                   (duration "candidate-1" key) (duration "candidate-2" key))))
