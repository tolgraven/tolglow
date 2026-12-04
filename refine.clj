(require '[clojure.test :as test]
         '[clojure.java.io :as io]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-worker :as worker]
         '[tolglow.audio.shape-test]
         '[candidate.shape :as candidate])
(import '[java.lang.management ManagementFactory ThreadMXBean]
        '[java.util Arrays Random])

(def scratch (first *command-line-args*))
(def mode (second *command-line-args*))
(defn section [source start end]
  (let [start (.indexOf ^String source ^String start)
        end (.indexOf ^String source ^String end (inc start))]
    (assert (<= 0 start end) [start end])
    (subs source start end)))

(load-string (section (slurp (io/file scratch "qa.clj")) "(def budget-lfos\n" "\n\n"))
(let [source (slurp (io/file scratch "published.clj"))]
  (load-string (.replace ^String (section source "(def sample-rate " "(defn observe-stages ") "qa/budget-lfos" "budget-lfos"))
  (load-string (section source "(defn with-real-worker " "(defn measured-stages "))
  (load-string (section source "(defn candidate-function " "(defn paired ")))
(let [old (slurp (io/file scratch "standalone.clj"))]
  (load-string (-> (section old "(defn refine-cases " "(def ^ThreadMXBean cpu-clock ")
                   (.replace "#'reference/refine-period" "#'shape/refine-period")
                   (.replace "(bitwise " "(bits "))))

(defn verify-fixtures []
  (reduce +
          (for [passage fixtures/passages bpm [70.0 120.0 180.0]
                offset [-30 -25 -20 -15 -10 -5 0 2 5 8 10]
                :let [jobs (mapcat identity (job-batches passage bpm 3 offset))]]
            (do
              (doseq [job jobs]
                (let [reference (shape/finish-job job) actual (candidate/finish-job job)]
                  (assert-state! (= reference actual) [passage bpm offset (:id job) (:seq job)])
                  (assert-state! (= (bits reference) (bits actual)) [:bits passage bpm offset (:id job) (:seq job)])))
              (count jobs)))))

(defn verify []
  (require 'candidate.shape-test)
  (let [tests (test/run-tests 'tolglow.audio.shape-test 'candidate.shape-test)]
    (assert-state! (zero? (+ (:fail tests) (:error tests))) :shape-tests))
  (prn {:refinement-cases (refine-cases) :fixture-extractions (verify-fixtures) :fixture-cells 99})
  (doseq [bpm tempos jobs (take 2 (job-batches :delay-synth bpm 5 0))]
    (prn {:bpm bpm :bar (:seq (first jobs))
          :by-band (into {} (for [job jobs]
                              [(:id job) {:reference (refine-work 'tolglow.audio.shape [job])
                                          :candidate (refine-work 'candidate.shape [job])}]))})))

(defn measure []
  (let [inputs (vec (for [bpm tempos jobs (take 2 (job-batches :delay-synth bpm 5 0))] [bpm jobs]))
        rotation (if (= mode "one") 0 1)
        reference shape/finish-job
        candidate candidate/finish-job
        dispatch (fn [job]
                   (let [finish (case (::arm job) :reference reference :candidate candidate)
                         start (cpu-time)
                         result (finish job)]
                     [result {:finish (- (cpu-time) start)}]))]
    (with-real-worker
      dispatch
      (fn [run]
        (let [trials (fn [rounds]
                       (for [round (range rounds)
                             slot (range 4)
                             :let [index (mod (+ slot round rotation) 4)
                                   [bpm jobs] (inputs index)]]
                         (assoc (measure-pair run jobs (+ rotation round index))
                                :mode mode :bpm bpm :round round)))]
          (run! (constantly nil) (trials 48))
          (run! prn (vec (trials 96))))))))

(assert-state! (.isCurrentThreadCpuTimeSupported thread-clock) :thread-cpu)
(when-not (.isThreadCpuTimeEnabled thread-clock) (.setThreadCpuTimeEnabled thread-clock true))
(prn {:mode mode :java (System/getProperty "java.version") :clojure (clojure-version) :processors
      (.availableProcessors (Runtime/getRuntime))})
(if (= mode "verify") (verify) (measure))
(shutdown-agents)
