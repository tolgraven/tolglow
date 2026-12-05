(require '[clojure.edn :as edn])
(defn stats [values]
  (let [v (vec (sort values))
        pct (fn [q] (nth v (dec (int (Math/ceil (* (count v) q))))))]
    (mapv #(double (/ % 1e6)) [(pct 0.5) (pct 0.95) (pct 0.99) (peek v)])))
(doseq [path *command-line-args*]
  (let [r (edn/read-string (slurp path))
        posts (filter #(= :agent-post (:phase %)) (:raw r))
        due (filter #(= :due (:phase %)) (:raw r))]
    (println path)
    (doseq [row posts]
      (assert (<= (reduce + (vals (:stages-ns row))) (:wall-ns row))))
    (doseq [k [:events :before-submit :enqueue :owner-tick :after-tick]]
      (let [xs (map #(get-in % [:stages-ns k]) posts)]
        (prn k (stats xs) :above-25 (count (filter #(> % 25000000) xs)))))
    (prn :post (stats (map :wall-ns posts)) :late (count (filter #(> (:wall-ns %) 25000000) posts)))
    (prn :post-frame-segment (stats (map #(* 1e6 (get-in % [:committed :frame-ms])) posts)))
    (prn :due (stats (map :wall-ns due)))
    (prn :due-frame-segment (stats (map #(* 1e6 (get-in % [:committed :frame-ms])) due)))
    (prn :worst-post (apply max-key :wall-ns posts))
    (prn :worst-due (apply max-key :wall-ns due))))
