(require '[candidate.shape :as candidate]
         '[clojure.test :as test]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as reference]
         '[tolglow.audio.shape-test]
         '[tolglow.audio.shape-worker :as worker])
(import '[java.lang.management ManagementFactory ThreadMXBean]
        '[java.util Arrays Random])

(def sample-rate 48000.0)
(def block-size 480)
(def specs
  (into {}
        (map (fn [[id config]] [id (assoc config :extract :cycle
                                         :digest (hash config)
                                         :extractor-generation 7)]))
        {:sub {:band :sub}
         :bass {:band :bass}
         :bass-fine {:band :bass :points 63}
         :low-mid {:band :low-mid}
         :mid {:band :mid}
         :full {:band :full}}))

(defn window-batches [^doubles samples bpm offset]
  (let [clock {:time-ms 0.0 :beat (* (/ (- (double offset)) 60000.0) bpm)
               :bpm bpm :playing? true}]
    (loop [start 0 bank (reference/new-bank sample-rate) batches []]
      (if (>= start (alength samples))
        batches
        (let [end (min (+ start block-size) (alength samples))
              next (reference/advance-bank bank specs
                                           {:samples (Arrays/copyOfRange samples (int start) (int end))
                                            :sample-rate sample-rate :started-at-ms (* 1000.0 (/ start sample-rate))
                                            :clock clock})
              jobs (mapv #(with-meta % {:guard bpm :capture-offset offset}) (:jobs next))]
          (recur end (:bank next) (cond-> batches (seq jobs) (conj jobs))))))))

(defn bitwise [value]
  (cond
    (double? value) (Double/doubleToRawLongBits value)
    (vector? value) (mapv bitwise value)
    (map? value) (update-vals value bitwise)
    :else value))

(defn compare-maps! [job context]
  (let [expected (reference/finish-job job)
        actual (candidate/finish-job job)]
    (assert (= expected actual) [context (:id job) (:seq job)])
    (assert (= (bitwise expected) (bitwise actual)) [context (:id job) (:seq job)])
    (:status actual)))

(defn fixture-parity []
  (let [cells (doall
               (for [bpm [70.0 120.0 180.0] passage fixtures/passages
                     :let [samples (fixtures/passage passage {:bpm bpm :bars 3})]
                     offset [-30 -25 -20 -15 -10 -5 0 2 5 8 10]
                     :let [jobs (mapcat identity (window-batches samples bpm offset))]]
                 (do
                   (assert (= #{:bass :bass-fine :full :low-mid :mid :sub} (set (map :id jobs))))
                   (frequencies (mapv #(compare-maps! % [bpm passage offset]) jobs)))))]
    {:cells (count cells) :results (apply merge-with + cells)}))

(defn difference-cases []
  (let [random (Random. 873912)
        values (double-array [0.0 -0.0 1.0 -1.0 Double/MIN_VALUE
                              Double/MAX_VALUE Double/NaN Double/POSITIVE_INFINITY])
        boundaries [[(double-array 0) 0 0] [values 0 0] [values 1 0] [values 8 0]
                    [values 1 7] [values 7 1] [values 2 6]]
        inputs (into boundaries
                     (for [trial (range 4000)
                           :let [size (inc (.nextInt random 2400))
                                 lag (.nextInt random (inc size))
                                 span (.nextInt random (inc (- size lag)))
                                 samples (double-array
                                          (if (even? trial)
                                            (take size (cycle [0.0 -0.0 1.0 -1.0 Double/MIN_VALUE]))
                                            (repeatedly size #(- (.nextDouble random) 0.5))))]]
                       [samples span lag]))]
    (doseq [[samples span lag] inputs]
      (let [expected (#'reference/difference samples (long span) (long lag))
            actual (#'candidate/difference samples (long span) (long lag))]
        (assert (= (bitwise expected) (bitwise actual)) [span lag expected actual])))
    (count inputs)))

(defn refine-cases []
  (let [random (Random. 912)
        short (double-array 12)
        constant (double-array (repeat 2048 0.25))
        impulse (doto (double-array 256) (aset-double 250 1.0))
        periodic (double-array (take 4096 (cycle [0.0 1.0 0.0 -1.0])))
        nan (doto (double-array 128) (aset-double 127 Double/NaN))
        infinity (doto (double-array 128) (aset-double 127 Double/POSITIVE_INFINITY))]
    (assert (= 17.0 (#'candidate/refine-period short 17.0 8)))
    (assert (= 37.0 (#'candidate/refine-period constant 21.0 16)))
    (assert (= 100.0 (#'candidate/refine-period periodic 96.0 5)))
    (let [inputs (into [[short 17.0 8] [constant 21.0 16] [impulse 2.3 1]
                        [periodic 96.0 5] [nan 18.0 8] [infinity 18.0 8]]
                       (for [trial (range 2400)
                             :let [size (+ 8 (.nextInt random 1536))
                                   period (+ 2.0 (* size (.nextDouble random)))
                                   radius (inc (.nextInt random 16))
                                   values (double-array
                                           (if (even? trial)
                                             (take size (cycle (repeatedly (+ 1 (.nextInt random 20))
                                                                          #(- (.nextInt random 4) 2))))
                                             (repeatedly size #(- (.nextDouble random) 0.5))))]]
                         [values period radius]))]
      (doseq [[values period radius] inputs]
        (let [expected (#'reference/refine-period values period radius)
              actual (#'candidate/refine-period values period radius)]
          (assert (= (bitwise expected) (bitwise actual)) [period radius expected actual])))
      (count inputs))))

(defn refine-work [namespace jobs]
  (let [refine-var (ns-resolve namespace 'refine-period)
        difference-var (ns-resolve namespace 'difference)
        finish (ns-resolve namespace 'finish-job)
        refine @refine-var
        ^clojure.lang.IFn$OLLD difference @difference-var
        in-refine? (volatile! false)
        calls (volatile! 0)
        terms (volatile! 0)]
    (with-redefs-fn {refine-var (fn [values period radius]
                                (vreset! in-refine? true)
                                (try (refine values period radius)
                                     (finally (vreset! in-refine? false))))
                     difference-var (fn ^double [^doubles values ^long span ^long lag]
                                      (when @in-refine?
                                        (vswap! calls inc)
                                        (vswap! terms + span))
                                      (.invokePrim difference values span lag))}
      #(do (run! finish jobs) {:calls @calls :squared-difference-terms @terms}))))

(def ^ThreadMXBean cpu-clock (ManagementFactory/getThreadMXBean))
(defn cpu-time [] (.getCurrentThreadCpuTime cpu-clock))

(defn worker-probe [work]
  (let [current (volatile! nil)
        reference-finish reference/finish-job
        candidate-finish candidate/finish-job
        finish (fn [{:keys [probe-arm] :as job}]
                 (let [analyze (case probe-arm :reference reference-finish :candidate candidate-finish)
                       start (cpu-time)
                       result (analyze job)]
                   (assoc result ::cpu-ns (- (cpu-time) start))))
        publish (fn [result]
                  (let [{:keys [reply rows count]} @current
                        [id row] (first result)
                        arrived (vswap! rows conj [id (dissoc row :finished-ns ::cpu-ns) (meta result) (::cpu-ns row)])]
                    (when (= count (clojure.core/count arrived)) (deliver reply arrived))))
        error (fn [error] (deliver (:reply @current) error))]
    (with-redefs [reference/finish-job finish]
      (let [worker (worker/start! publish error)]
        (try
          (work
           (fn [arm jobs]
             (let [reply (promise)]
               (vreset! current {:reply reply :rows (volatile! []) :count (count jobs)})
               ((:submit! worker) (mapv #(assoc % :probe-arm arm) jobs))
               (let [result @reply]
                 (when (instance? Throwable result) (throw result))
                 result))))
          (finally (assert ((:stop! worker) true 0))))))))

(defn checked-pair [run arms jobs]
  (let [rows (into {} (map #(vector % (run % jobs))) arms)
        values #(mapv (fn [[id result metadata _]] [id result metadata]) (rows %))
        expected-order (sort-by str (map :id jobs))]
    (assert (= expected-order (map first (:reference rows)) (map first (:candidate rows))))
    (assert (= (values :reference) (values :candidate)))
    (assert (= (bitwise (values :reference)) (bitwise (values :candidate))))
    (assert (= (mapv (comp meta (into {} (map (juxt :id identity)) jobs)) expected-order)
               (mapv #(nth % 2) (:candidate rows))))
    (update-vals rows #(into {} (map (fn [[id _ _ cpu-ns]] [id cpu-ns])) %))))

(defn median [numbers]
  (nth (vec (sort numbers)) (quot (count numbers) 2)))

(defn p95 [numbers]
  (nth (vec (sort numbers)) (dec (long (Math/ceil (* 0.95 (count numbers)))))))

(defn summaries [pairs]
  (let [total #(reduce + (vals %))
        deltas (map #(- (total (:reference %)) (total (:candidate %))) pairs)
        per-arm (fn [arm]
                  (let [rows (map arm pairs)
                        totals (map total rows)]
                    {:batch-p50-ns (median totals)
                     :batch-p95-ns (p95 totals)
                     :lfo-p50-ns (into {} (for [id (keys (first rows))]
                                           [id (median (map id rows))]))}))]
    {:candidate (per-arm :candidate) :reference (per-arm :reference)
     :paired-median-saving-ns (median deltas)
     :candidate-faster (count (filter pos? deltas)) :pairs (count pairs)}))

(defn worker-results [batches-by-tempo mode]
  (worker-probe
   (fn [run]
     (doseq [[bpm batches] batches-by-tempo]
       (assert (= 4 (count batches)))
       (assert (every? #(= 6 (count %)) batches))
       (let [pair (fn [iteration]
                    (checked-pair run (if (even? iteration) [:reference :candidate] [:candidate :reference])
                                  (nth batches (mod (quot iteration 2) (count batches)))))]
         (if (= mode "verify")
           (do (run! pair (range (* 2 (count batches))))
               (prn {:bpm bpm :exact-ordered-results-per-arm (* 6 (count batches))
                     :order (vec (sort-by str (keys specs))) }))
           (do
             (run! pair (range 64))
             (let [pairs (mapv pair (range 192))]
               (prn {:bpm bpm :summary (summaries pairs)
                     :by-order {:reference-first (summaries (take-nth 2 pairs))
                                :candidate-first (summaries (take-nth 2 (rest pairs)))}
                     :pairs pairs}))))))
     (flush))))

(defn check-one-window-per-tempo []
  (worker-probe
   (fn [run]
     (doseq [bpm [70.0 180.0]]
       (let [samples (fixtures/passage :delay-synth {:bpm bpm :bars 2})
             batches (window-batches samples bpm 0)
             jobs (first batches)]
         (assert (= 1 (count batches)))
         (assert (= 6 (count jobs)))
         (checked-pair run [:reference :candidate] jobs)
         (checked-pair run [:candidate :reference] jobs)
         (prn {:bpm bpm :exact-ordered-results-per-arm (count jobs)
               :order (vec (sort-by str (keys specs)))}))))))

(let [[arm mode] *command-line-args*
      batches (when (contains? #{"verify" "cpu"} mode)
                (mapv (fn [bpm] [bpm (window-batches (fixtures/passage :delay-synth {:bpm bpm :bars 5}) bpm 0)])
                      [70.0 180.0]))]
  (prn {:arm arm :mode mode :java (System/getProperty "java.version")
        :clojure (clojure-version) :processors (.availableProcessors (Runtime/getRuntime))})
  (assert (.isThreadCpuTimeSupported cpu-clock))
  (assert (.isThreadCpuTimeEnabled cpu-clock))
  (when (= mode "smoke")
    (let [values (double-array (take 4096 (cycle [0.0 1.0 0.0 -1.0])))]
      (assert (= 100.0 (#'reference/refine-period values 96.0 5)
                       (#'candidate/refine-period values 96.0 5)))))
  (when (= mode "direct")
    (prn {:exact-direct-difference-cases (difference-cases)
          :exact-direct-refine-cases (refine-cases)}))
  (when (= mode "order") (check-one-window-per-tempo))
  (when (= mode "verify")
    (let [result (test/run-tests 'tolglow.audio.shape-test)]
      (assert (zero? (+ (:fail result) (:error result)))))
    (let [candidate-ns (the-ns 'candidate.shape)
          reference-ns (the-ns 'tolglow.audio.shape)
          publics (keys (ns-publics reference-ns))]
      (with-redefs-fn (into {} (map (fn [name] [(ns-resolve reference-ns name) @(ns-resolve candidate-ns name)])) publics)
        #(let [result (test/run-tests 'tolglow.audio.shape-test)]
           (assert (zero? (+ (:fail result) (:error result)))))))
    (prn {:exact-direct-difference-cases (difference-cases)
          :exact-direct-refine-cases (refine-cases) :fixtures (fixture-parity)})
    (doseq [[bpm groups] batches]
      (let [jobs (mapcat identity groups)]
        (prn {:bpm bpm
              :reference-refine-work (refine-work 'tolglow.audio.shape jobs)
              :candidate-refine-work (refine-work 'candidate.shape jobs)}))))
  (when (seq batches) (worker-results batches mode))
  (when (and (= arm "guard") (= mode "verify"))
    (dotimes [repeat 2]
      (prn {:paired-worker-cpu-repeat (inc repeat)})
      (worker-results batches "cpu"))))
