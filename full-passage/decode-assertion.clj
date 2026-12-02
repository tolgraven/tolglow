(require '[clojure.edn :as edn] '[clojure.java.io :as io] '[clojure.string :as string] '[clojure.set :as set])
(defn compare-values [before after path]
  (cond
    (= before after) []
    (and (map? before) (map? after))
    (mapcat #(compare-values (get before % ::absent) (get after % ::absent) (conj path %))
            (set/union (set (keys before)) (set (keys after))))
    :else [[path before after]]))
(with-open [input (io/reader (first *command-line-args*))]
  (let [line (first (filter #(string/starts-with? % "  actual: (not (= [{:beat") (line-seq input)))
        [_ [_ recorded replayed]] (edn/read-string (subs line (count "  actual: ")))
        failures (keep-indexed (fn [index [before after]] (when (not= before after) [index before after]))
                               (map vector recorded replayed))]
    (prn {:count [(count recorded) (count replayed)] :failures (count failures)
          :first (first (map first failures)) :last (last (map first failures))
          :edits (frequencies (mapcat (fn [[_ before after]] (map first (compare-values before after []))) failures))})
    (doseq [[index before after] (take 4 failures)]
      (prn {:index index :beat (:beat before) :recorded-instance (get-in before [:instances "0:132"])
            :replayed-instance (get-in after [:instances "0:132"])
            :nearby (mapv (fn [position]
                           (let [a (nth recorded position) b (nth replayed position)]
                             [(:beat a) (get-in a [:instances "0:132" :params :level])
                              (get-in b [:instances "0:132" :params :level])]))
                         (range (- index 2) (+ index 3)))
            :changes (take 16 (compare-values before after []))}))))
