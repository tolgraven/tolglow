(require '[clojure.test :as test]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-worker :as worker]
         '[tolglow.audio.shape-test]
         '[tolglow.qa.audio-lfo :as qa])
(import '[java.lang.management ManagementFactory ThreadMXBean]
        '[java.util ArrayList Arrays Random])

(def sample-rate 48000.0)
(def block-size 480)
(def tempos [70.0 180.0])
(def ids [:bass :bass-fine :full :low-mid :mid :sub])
(def specs (into {} (map (fn [[id spec]] [id (assoc spec :digest (hash spec))])) qa/budget-lfos))
(def ^ThreadMXBean thread-clock (ManagementFactory/getThreadMXBean))

(defn cpu-time []
  (.getCurrentThreadCpuTime thread-clock))

(defn job-batches [passage bpm bars offset]
  (let [samples (fixtures/passage passage {:bpm bpm :bars bars})
        clock {:time-ms 0.0 :beat (* (/ (- (double offset)) 60000.0) bpm) :bpm bpm :playing? true}]
    (loop [start 0 bank (shape/new-bank sample-rate) batches []]
      (let [end (+ start block-size)]
        (if (>= end (alength ^doubles samples))
          batches
          (let [{:keys [bank jobs]}
                (shape/advance-bank bank specs
                                    {:samples (Arrays/copyOfRange ^doubles samples (int start) (int end))
                                     :sample-rate sample-rate :started-at-ms (* 1000.0 (/ start sample-rate))
                                     :clock clock})
                jobs (mapv #(with-meta % {:bpm bpm :passage passage :offset offset}) jobs)]
            (recur end bank (cond-> batches (seq jobs) (conj jobs)))))))))

(defn bits [value]
  (cond
    (double? value) (Double/doubleToRawLongBits value)
    (vector? value) (mapv bits value)
    (map? value) (update-vals value bits)
    :else value))

(defn assert-state! [condition message]
  (when-not condition (throw (ex-info "Shape replay mismatch" {:detail message}))))

(defn observe-stages [namespace work]
  (let [finish-var (ns-resolve namespace 'finish-job)
        finish @finish-var
        active (volatile! nil)
        stages {:decimate 'decimate :yin 'yin :refine 'refine-period
                :resample 'cycle-points :phase 'fundamental-phase :normalize 'normalize}
        wrappers (into {}
                       (for [[key name] stages
                             :let [function-var (ns-resolve namespace name) function @function-var]]
                         [function-var (if (= key :decimate)
                                         (fn [samples factor]
                                           (let [start (cpu-time)
                                                 value (function samples factor)]
                                             (vswap! active update key (fnil + 0) (- (cpu-time) start))
                                             value))
                                         (fn [& args]
                                           (let [start (cpu-time)
                                                 value (apply function args)]
                                             (vswap! active update key (fnil + 0) (- (cpu-time) start))
                                             value)))]))]
    (with-redefs-fn wrappers
      #(work (fn [job]
               (vreset! active {})
               (let [start (cpu-time)
                     result (finish job)
                     total (- (cpu-time) start)
                     stages @active]
                 [result (assoc stages :finish total :other (- total (reduce + (vals stages))))]))))))

(defn with-real-worker [finish work]
  (let [current (volatile! nil)
        drain (fn [result]
                (let [{:keys [reply rows count]} @current
                      [id result-row] (first result)
                      arrived (vswap! rows conj [id (dissoc result-row :finished-ns ::timings)
                                                 (meta result) (::timings result-row)])]
                  (when (= count (clojure.core/count arrived)) (deliver reply arrived))))
        error (fn [error] (deliver (:reply @current) error))]
    (with-redefs [shape/finish-job #(let [[result timings] (finish %)]
                                    (assoc result ::timings timings))]
      (let [owner (worker/start! drain error)]
        (try
          (work (fn [jobs]
                  (let [reply (promise)]
                    (vreset! current {:reply reply :rows (volatile! []) :count (count jobs)})
                    ((:submit! owner) jobs)
                    (let [result (deref reply 10000 ::timeout)]
                      (when (instance? Throwable result) (throw result))
                      (assert-state! (not= ::timeout result) [:worker-timeout (mapv :id jobs)])
                      (assert-state! (= ids (mapv first result)) [:result-order (mapv first result)])
                      result))))
          (finally (assert-state! ((:stop! owner) true 10000) :worker-stop)))))))

(defn measured-stages [batches]
  (observe-stages
   'tolglow.audio.shape
   (fn [finish]
     (with-real-worker
      finish
      (fn [run]
        (doseq [[phase bpm jobs] (concat
                                 (map #(vector :warmup 180.0 %) (job-batches :delay-synth 180.0 3 0))
                                 (for [[bpm groups] batches jobs groups] [:measure bpm jobs]))]
          (let [rows (run jobs)]
            (prn {:phase phase :bpm bpm :seq (:seq (first jobs))
                  :timings (into {} (map (fn [[id row _ row-stages]] [id {:status (:status row) :stages row-stages}])) rows)}))))))))

(defn describe-work [batches]
  (let [difference @#'shape/difference
        yin shape/yin
        refine @#'shape/refine-period
        stage (volatile! nil)
        counts (volatile! {})
        measure (fn [key f]
                  (fn [& args]
                    (vreset! stage key)
                    (try (apply f args)
                         (finally (vreset! stage nil)))))]
    (with-redefs [shape/yin (measure :yin yin)]
      (with-redefs-fn {#'shape/refine-period (measure :refine refine)
                        #'shape/difference (fn ^double [^doubles samples ^long span ^long lag]
                                             (vswap! counts update-in [@stage :lags] (fnil inc 0))
                                             (vswap! counts update-in [@stage :terms] (fnil + 0) span)
                                             (.invokePrim ^clojure.lang.IFn$OLLD difference samples span lag))}
        #(doseq [[bpm groups] batches jobs groups]
           (let [rows (into (sorted-map)
                            (for [job jobs]
                              (do
                                (vreset! counts {})
                                (let [result (shape/finish-job job)]
                                  [(:id job) {:status (:status result) :work @counts}]))))]
             (prn {:bpm bpm :seq (:seq (first jobs)) :work rows})))))))

(defn candidate-function [sym]
  (require 'candidate.shape)
  @(ns-resolve 'candidate.shape sym))

(defn median [numbers]
  (nth (vec (sort numbers)) (quot (count numbers) 2)))

(defn total-cpu [rows]
  (reduce + (map #(-> % (nth 3) :finish) rows)))

(defn measure-pair [run jobs iteration]
  (let [order (if (even? iteration) [:reference :candidate] [:candidate :reference])
        runs (into {} (map (fn [arm] [arm (run (mapv #(assoc % ::arm arm) jobs))])) order)
        musical-output (fn [rows] (mapv #(subvec % 0 3) rows))
        reference (musical-output (:reference runs))
        candidate (musical-output (:candidate runs))]
    (assert-state! (= reference candidate) [:worker-results (:bpm (meta (first jobs))) (:seq (first jobs))])
    (assert-state! (= (bits reference) (bits candidate)) [:worker-double-bits (:seq (first jobs))])
    (assert-state! (= (mapv (comp meta (into {} (map (juxt :id identity)) jobs)) ids)
                     (mapv #(nth % 2) candidate))
                   [:worker-metadata (:seq (first jobs))])
    {:order order :seq (:seq (first jobs))
     :reference (total-cpu (:reference runs)) :candidate (total-cpu (:candidate runs))
     :per-lfo (update-vals runs #(into {} (map (fn [[id _ _ timing]] [id (:finish timing)])) %))}))

(defn paired [batches]
  (let [reference shape/finish-job
        candidate (candidate-function 'finish-job)
        dispatch (fn [job]
                   (let [finish (case (::arm job) :reference reference :candidate candidate)
                         start (cpu-time)
                         result (finish job)]
                     [result {:finish (- (cpu-time) start)}]))]
    (with-real-worker
     dispatch
     (fn [run]
       (doseq [[bpm groups] batches
               :let [measure (fn [iteration]
                               (measure-pair run (nth groups (mod (quot iteration 2) 4)) iteration))]]
         (run! measure (range 48))
         (let [pairs (mapv measure (range 96))]
           (prn {:bpm bpm :pairs pairs
                 :median-ns {:reference (median (map :reference pairs))
                             :candidate (median (map :candidate pairs))
                             :saving (median (map #(- (:reference %) (:candidate %)) pairs))}
                 :first-bar-median-ns (let [first-bar (filter #(= 1 (:seq %)) pairs)]
                                        {:reference (median (map :reference first-bar))
                                         :candidate (median (map :candidate first-bar))
                                         :saving (median (map #(- (:reference %) (:candidate %)) first-bar))})})))))))

(defn verify []
  (let [candidate (candidate-function 'finish-job)
        suite (fn []
                (let [{:keys [fail error]} (test/run-tests 'tolglow.audio.shape-test)]
                  (assert-state! (zero? (+ fail error)) :shape-tests)))
        _ (suite)
        publics (keys (ns-publics 'tolglow.audio.shape))
        _ (with-redefs-fn (into {} (map (fn [name] [(ns-resolve 'tolglow.audio.shape name)
                                                   (candidate-function name)])) publics)
                         suite)
        cycle-points @#'shape/cycle-points
        candidate-points (candidate-function 'cycle-points)
        random (Random. 912)
        point-cases (vec (concat
                          (for [periods (range 1 9) points [8 17 32 63] offset [-0.0 0.0 0.125 0.99]
                                :let [size (inc (.nextInt random 1024))
                                      samples (double-array (repeatedly size #(- (.nextDouble random) 0.5)))
                                      period (+ 2.0 (* size (.nextDouble random)))]]
                            [samples period periods offset points])
                          (for [periods (range 1 9) value [0.0 -0.0 Double/MIN_VALUE (- Double/MIN_VALUE)]]
                            [(double-array (repeat 64 value)) 5.5 periods 0.375 32])))
        checked (reduce + (for [passage fixtures/passages bpm [70.0 120.0 180.0]
                                offset [-30.0 -25.0 -20.0 -15.0 -10.0 -5.0 0.0 2.0 5.0 8.0 10.0]
                                :let [jobs (mapcat identity (job-batches passage bpm 3 offset))]]
                            (do
                              (doseq [job jobs]
                                (let [expected (shape/finish-job job) actual (candidate job)]
                                  (assert-state! (= expected actual) [:fixture passage bpm offset (:id job) (:seq job)])
                                  (assert-state! (= (bits expected) (bits actual))
                                                 [:fixture-double-bits passage bpm offset (:id job) (:seq job)])))
                              (count jobs))))]
    (doseq [[samples period periods offset points :as args] point-cases]
      (assert-state! (= (bits (apply cycle-points args)) (bits (apply candidate-points args)))
                     [:cycle-points (alength ^doubles samples) period periods offset points]))
    (prn {:exact-point-cases (count point-cases) :exact-extractions checked})))

(assert-state! (.isCurrentThreadCpuTimeSupported thread-clock) :thread-cpu)
(when-not (.isThreadCpuTimeEnabled thread-clock)
  (.setThreadCpuTimeEnabled thread-clock true))
(defn paced-cells [arm]
  (assert-state! (contains? #{"reference" "candidate"} arm) [:invalid-paced-arm arm])
  (doseq [[phase bpm bars] [[:warmup 180.0 3] [:measure 70.0 5] [:measure 180.0 5]]]
    (let [report (qa/capture-budget bpm bars)]
      (assert-state! (= (* 6 (dec bars)) (get-in report [:shape-delay-ms :count]))
                     [:paced-shape-count phase bpm])
      (prn {:arm (keyword arm) :phase phase :stock report})
      (flush))))

(defn paced-stages [arm]
  (assert-state! (contains? #{"reference" "candidate"} arm) [:invalid-paced-arm arm])
  (observe-stages
   'tolglow.audio.shape
   (fn [finish]
     (doseq [[phase bpm bars] [[:warmup 180.0 3] [:measure 70.0 5] [:measure 180.0 5]]]
       (let [rows (ArrayList. (* 6 (dec bars)))
             report (with-redefs [shape/finish-job (fn [job]
                                                    (let [[result stages] (finish job)]
                                                      (.add rows {:id (:id job) :seq (:seq job)
                                                                  :status (:status result) :stages stages})
                                                      result))]
                      (qa/capture-budget bpm bars))]
         (assert-state! (= (* 6 (dec bars)) (count rows) (get-in report [:shape-delay-ms :count]))
                        [:paced-shape-count phase bpm])
         (assert-state! (every? #(= ids (mapv :id %)) (partition-by :seq rows))
                        [:paced-shape-order phase bpm])
         (assert-state! (= (update-vals (group-by :id rows) #(mapv :status %)) (:results report))
                        [:paced-shape-statuses phase bpm])
         (prn {:arm (keyword arm) :phase phase :stock report :rows (vec rows)})
         (flush))))))

(prn {:java (System/getProperty "java.version") :clojure (clojure-version)
      :processors (.availableProcessors (Runtime/getRuntime))})
(let [[mode arm] *command-line-args*]
  (case mode
    "paced" (paced-cells arm)
    "paced-stages" (paced-stages arm)
    (let [batches (mapv (fn [bpm] [bpm (job-batches :delay-synth bpm 5 0)]) tempos)]
      (assert-state! (= [4 4] (mapv (comp count second) batches)) :four-batches)
      (case mode
        "stages" (measured-stages batches)
        "counts" (describe-work batches)
        "paired" (paired batches)
        "verify" (verify)))))
(shutdown-agents)
