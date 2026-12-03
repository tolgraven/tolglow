(require '[clojure.edn :as edn]
         '[clojure.string :as str])

(defn summaries [file]
  (map edn/read-string (filter #(str/starts-with? % "{") (str/split-lines (slurp file)))))

(defn stats [sample key]
  (mapv #(get-in sample [:beat-stats key %]) [:p50 :p95]))

(doseq [file *command-line-args*]
  (println file)
  (doseq [row (summaries file)]
    (cond
      (:arm row)
      (prn {:arm (:arm row) :label (:label row) :loads (mapv row [:load-before :load-after])
            :wall (stats row :tick-ms) :cpu (stats row :owner-cpu-ms) :alloc (stats row :owner-alloc-kb)
            :grid-cpu (stats row :grid-admission-cpu-ms) :compiles (:frame-compiles row)
            :beat-compiles (mapv #(get-in % [:beat-frame :frame-compiles] 0) (:raw row))
            :latency (mapv :launch-latency-frames (:raw row))})

      (:capture-only row)
      (prn {:aggregate-sha (:aggregate-sha row) :capture-runs (count (:comparisons row))
            :frames (count (:ordered-frame-digests row))})

      :else (prn (dissoc row :raw)))))
