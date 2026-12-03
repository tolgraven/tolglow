(require '[clojure.test :as test]
         '[reference.audio.shape :as base]
         '[tolglow.audio.capture-test]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-test]
         '[tolglow.audio.shape-worker :as worker]
         '[tolglow.audio-lfo-test]
         '[tolglow.qa.audio-lfo :as qa]
         '[tolglow.qa.audio-lfo-studio-test])
(import '[java.lang.management ManagementFactory ThreadMXBean]
        '[java.util Arrays Random])

(def sample-rate 48000.0)
(def block-frames 480)
(def ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))
(def finishes {:baseline base/finish-job :candidate shape/finish-job})
(def offsets [-30 -25 -20 -15 -10 -5 0 2 5 8 10])

(defn shaped-jobs [^doubles samples bpm offset specs]
  (let [clock {:time-ms 0.0 :beat (* (/ (- (double offset)) 60000.0) bpm) :bpm bpm :playing? true}]
    (loop [start 0 bank (shape/new-bank sample-rate) jobs []]
      (if (>= start (alength samples))
        jobs
        (let [end (min (+ start block-frames) (alength samples))
              next (shape/advance-bank bank specs
                                       {:samples (Arrays/copyOfRange samples (int start) (int end))
                                        :sample-rate sample-rate :started-at-ms (* 1000.0 (/ start sample-rate))
                                        :clock clock})]
          (recur end (:bank next) (into jobs (:jobs next))))))))

(defn equivalent-job! [job context]
  (let [expected (base/finish-job job)
        actual (shape/finish-job job)]
    (when-not (= expected actual)
      (throw (ex-info "Extraction differs from the original full YIN search" {:context context :expected expected :actual actual})))
    actual))

(defn check-fixtures []
  (let [specs (select-keys qa/budget-lfos [:full :bass-fine])
        cells (vec (for [bpm [70.0 120.0 180.0] passage fixtures/passages
                         :let [samples (fixtures/passage passage {:bpm bpm :bars 3})]
                         offset offsets
                         :let [jobs (shaped-jobs samples bpm offset specs)]]
                     (do
                       (assert (seq jobs) [passage bpm offset])
                       {:bpm bpm :passage passage :offset offset
                        :statuses (frequencies (map #(:status (equivalent-job! % [passage bpm offset (:id %) (:seq %)])) jobs))})))]
    {:fixture-cells (count cells) :exact-extractions (reduce + (mapcat (comp vals :statuses) cells))
     :statuses (apply merge-with + (map :statuses cells)) :cells cells}))

(defn make-job [id ^doubles samples]
  {:id id :spec (assoc shape/default-spec :band :full :extract :cycle)
   :seq 1 :sample-rate sample-rate :samples samples :n (alength samples) :sum-sq (reduce + (map #(* % %) samples))
   :window {:index 0 :start-beat 0.0 :end-beat 4.0}})

(defn boundary-tests []
  (let [random (Random. 912)
        noise (double-array (repeatedly 8192 #(- (.nextDouble random) 0.5)))
        bin-shape (fn [frequency n]
                    (double-array (map #(Math/sin (* (/ (* 2.0 Math/PI frequency) sample-rate) %)) (range n))))
        discordant (double-array (map + (bin-shape 181.0 8192) (bin-shape 307.0 8192) (bin-shape 397.0 8192)))
        signals {:silence (double-array 8192)
                 :almost-silent (double-array (map #(* 0.0001 %) (bin-shape 110.0 8192)))
                 :discordant discordant :unstructured-noise noise
                 :short (bin-shape 82.5 255)
                 :one-sample-before-yin (bin-shape 82.5 3199)
                 :first-full-yin-tail (bin-shape 82.5 3200)
                 :lowest-full-frequency (bin-shape 30.0 8192)
                 :highest-full-frequency (bin-shape 2000.0 8192)}
        results (into {} (map (fn [[id samples]] [id (:status (equivalent-job! (make-job id samples) id))])) signals)
        cases (vec (for [trial (range 2400)
                         :let [max-lag (+ 3 (.nextInt random 70))
                               min-lag (.nextInt random (inc max-lag))
                               pulse (vec (repeatedly (+ 2 (.nextInt random 10)) #(- (.nextInt random 5) 2)))
                               n (+ (* 2 max-lag) (- (.nextInt random 5) 2))
                               samples (double-array (if (even? trial)
                                                       (take n (cycle pulse))
                                                       (repeatedly n #(- (.nextDouble random) 0.5))))
                               expected (base/yin samples min-lag max-lag)
                               actual (shape/yin samples min-lag max-lag)]]
                     (do (assert (= expected actual) [trial min-lag max-lag expected actual])
                         (cond (nil? expected) :none
                               (< (:aperiodicity expected) shape/yin-threshold) :early
                               :else :fallback))))
        estimate (base/yin (Arrays/copyOfRange noise 4992 8192) 24 1600)]
    (assert (and estimate (>= (:aperiodicity estimate) shape/yin-threshold)) estimate)
    (assert (= :silent (:silence results) (:almost-silent results)))
    (assert (= :low-confidence (:unstructured-noise results)))
    {:direct-extraction-cases results
     :exact-yin-comparisons (count cases)
     :yin-outcomes (frequencies cases)
     :fallback-aperiodicity (:aperiodicity estimate)
     :fallback-job (make-job :full noise)}))

(defn quantiles [nanoseconds]
  (let [values (vec (sort nanoseconds))
        rank #(nth values (dec (long (Math/ceil (* % (count values))))))]
    {:p50-ms (/ (rank 0.50) 1e6)
     :p95-ms (/ (rank 0.95) 1e6)
     :p99-ms (/ (rank 0.99) 1e6)
     :max-ms (/ (peek values) 1e6)}))

(defn worker-benchmark [label batches]
  (let [pending (volatile! nil)
        errors (atom [])
        analyze (fn [{:keys [benchmark-revision] :as job}]
                  (let [finish (finishes benchmark-revision)
                        cpu (.getCurrentThreadCpuTime threads)
                        result (finish job)
                        used (- (.getCurrentThreadCpuTime threads) cpu)]
                    (assoc result ::worker-cpu-ns used)))
        publish! (fn [result]
                   (let [{:keys [expected reply observed]} @pending
                         [id row] (first result)
                         rows (vswap! observed assoc id row)]
                     (when (= expected (count rows)) (deliver reply rows))))]
    (with-redefs [shape/finish-job analyze]
      (let [worker (worker/start! publish! #(swap! errors conj (str %)))
            measure (fn [revision jobs]
                      (let [reply (promise)
                            observed (volatile! {})
                            payload (mapv #(assoc % :benchmark-revision revision) jobs)
                            _ (vreset! pending {:expected (count jobs) :reply reply :observed observed})
                            start (System/nanoTime)
                            _ ((:submit! worker) payload)
                            result (deref reply 5000 ::timeout)]
                        (assert (map? result) (pr-str [label revision @errors]))
                        {:revision revision
                         :publication-ns (- (reduce max (map :finished-ns (vals result))) start)
                         :full-worker-cpu-ns (get-in result [:full ::worker-cpu-ns])
                         :batch-worker-cpu-ns (reduce + (map ::worker-cpu-ns (vals result)))}))]
        (try
          (dotimes [i 24]
            (let [jobs (nth batches (mod i (count batches)))]
              (measure :baseline jobs)
              (measure :candidate jobs)))
          (let [samples (vec (for [i (range 64)
                                   :let [jobs (nth batches (mod i (count batches)))]
                                   revision (if (even? i) [:baseline :candidate] [:candidate :baseline])]
                               (measure revision jobs)))
                report (into {} (for [[revision rows] (group-by :revision samples)]
                                  [revision (into {} (for [metric [:publication-ns :full-worker-cpu-ns :batch-worker-cpu-ns]]
                                                       [metric (quantiles (map metric rows))]))]))]
            (assert (empty? @errors) (pr-str @errors))
            {:benchmark label :batch-shapes (count (first batches)) :warmup-per-arm 24 :samples-per-arm 64
             :summary report :samples samples})
          (finally (assert ((:stop! worker) true 5000))))))))

(let [result (test/run-tests 'tolglow.audio.shape-test 'tolglow.audio.capture-test 'tolglow.audio-lfo-test 'tolglow.qa.audio-lfo-studio-test)]
  (when (pos? (+ (:fail result) (:error result))) (System/exit 1)))

(let [{:keys [fallback-job] :as boundaries} (boundary-tests)
      fixtures (check-fixtures)]
  (prn {:parity {:boundaries (dissoc boundaries :fallback-job) :fixtures fixtures}})
  (flush)
  (doseq [bpm [70.0 180.0]]
    (let [samples (fixtures/passage :delay-synth {:bpm bpm :bars 5})
          jobs (shaped-jobs samples bpm 0 qa/budget-lfos)
          batches (->> jobs (group-by :seq) (sort-by key) (mapv val))]
      (assert (= 4 (count batches)))
      (assert (every? #(= 6 (count %)) batches))
      (doseq [job jobs] (equivalent-job! job [:budget bpm (:id job) (:seq job)]))
      (prn (worker-benchmark {:bpm bpm :workload :six-lfo} batches))
      (flush)))
  (prn (worker-benchmark {:workload :full-band-fallback} [[fallback-job]]))
  (flush))
(shutdown-agents)
