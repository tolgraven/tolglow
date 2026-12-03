(require '[clojure.edn :as edn])
(let [arms (mapv #(edn/read-string (slurp %)) *command-line-args*)
      expected (:parity (first arms))]
  (when-not (and (seq arms) (every? #(= 16 (count (:parity %))) arms) (apply = (map :pixels arms)))
    (throw (ex-info "Incomparable replay arms" {:arms (mapv #(select-keys % [:pixels :frames]) arms)})))
  (doseq [[i arm] (map-indexed vector arms)
          [j frame] (map-indexed vector (:parity arm))]
    (when-not (= frame (nth expected j))
      (throw (ex-info "Replay output changed" {:arm i :frame j :actual frame :expected (nth expected j)})))
    (when-not (= (:isolated frame) (select-keys frame [:compact :dmx :universes]))
      (throw (ex-info "Isolated renderer did not reproduce host fixture output" {:arm i :frame j :frame-data frame}))))
  (prn {:arms (count arms) :frames (count expected) :pixels (:pixels (first arms))
        :artdmx-packets (transduce (map #(get-in % [:packets :count])) + expected)
        :compact-value-and-mask-bytes (transduce (map #(get-in % [:compact :bytes])) + expected)
        :ordered-spatial-events (transduce (map #(get-in % [:ordered-spatial-events :count])) + expected)})
  (doseq [[path arm] (map vector *command-line-args* arms)]
    (prn path (update-vals (:render arm) #(select-keys % [:p50 :p95 :p99])))))
