(require '[clojure.edn :as edn]
         '[clojure.java.io :as io])

(def frame-digest
  "8bb30ba2bc66fe7ca5cc0dd8160df62473281202e2214d20b5fac46edb96ebd1")

(defn require-result [ok file reason]
  (when-not ok
    (throw (ex-info reason {:file file}))))

(defn read-report [file]
  (with-open [reader (java.io.PushbackReader. (io/reader file))]
    (let [header (edn/read reader)
          report (edn/read reader)]
      (require-result (= :reload-takeover (:benchmark header)) file "Unexpected benchmark header")
      (require-result (= ::end (edn/read {:eof ::end} reader)) file "Unexpected additional report")
      report)))

(defn verify-capture [file]
  (let [report (read-report file)
        runs (:runs report)
        target (if (.contains ^String file "selector-capture.edn") :fixture-id-selector :explicit)]
    (require-result
      (and (= :prepared-launch-capture (:check report))
           (= target (:launch-targets report))
           (= frame-digest (:inline-digest-of-all-frames report))
           (= [2 64] ((juxt :rounds :launches-per-round) report))
           (= [:inline :prepared-ahead :prepared-thread] (mapv :mode runs))
           (every? #(and (= 100 (:frames %)) (true? (:identical-to-inline? %))
                         (nil? (:first-different-frame %))) runs)
           (every? #(= 128 (get-in % [:prepared-launches :installed])) (rest runs)))
      file "Capture output or launch preparation differed")
    (println file target frame-digest)))

(defn describe-timing [file]
  (let [report (read-report file)
        burst (:grid-burst report)
        frame (:beat-frame burst)]
    (require-result (= [:mixed-2048-64 :background 2112 100 20]
                       ((juxt :rig :mode :fixtures :instances :rounds) report)) file "Unexpected timing workload")
    (require-result (= [64 :explicit 20] [(:heads burst) (:launch-targets burst) (:n frame)])
                    file "Unexpected burst shape")
    (prn {:file file
          :owner-wall-ms (select-keys (:tick-ms frame) [:p50 :p95])
          :owner-cpu-ms (select-keys (:owner-cpu-ms frame) [:p50 :p95])
          :owner-alloc-kib (select-keys (:owner-alloc-kb frame) [:p50 :p95])
          :grid-admission-ms (select-keys (:grid-admission-ms frame) [:p50 :p95])
          :max-frames-late (get-in burst [:launch-latency-frames :max])
          :max-frame-compiles (get-in burst [:compiles-in-frames-per-burst :max])
          :preparation (:prepared-launches burst)})))

(let [[mode & files] *command-line-args*
      verify (case mode "captures" verify-capture "timings" describe-timing)]
  (doseq [file files] (verify file)))
