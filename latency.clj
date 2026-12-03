(require '[baseline.audio.shape :as base]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio.shape-worker :as worker]
         '[tolglow.qa.audio-lfo :as qa])
(import '[java.lang.management ManagementFactory ThreadMXBean]
        '[java.util Arrays])

(def ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))
(def sample-rate 48000.0)
(def block-frames 480)
(def specs (update-vals qa/budget-lfos #(assoc % :digest (hash %))))
(def revisions
  {:baseline [base/new-bank base/advance-bank base/finish-job #'base/yin]
   :guard [shape/new-bank shape/advance-bank shape/finish-job #'shape/yin]})

(defn sleep-until! [due]
  (loop []
    (let [remaining (- due (System/nanoTime))]
      (when (pos? remaining)
        (Thread/sleep (quot remaining 1000000) (int (mod remaining 1000000)))
        (recur)))))

(defn bass-pair [jobs]
  (let [[bass fine] (map #(some (fn [job] (when (= % (:id job)) job)) jobs) [:bass :bass-fine])]
    (and bass fine
         (= (dissoc (:spec bass) :points) (dissoc (:spec fine) :points))
         (= (:sample-rate bass) (:sample-rate fine))
         (= (:window bass) (:window fine))
         (Arrays/equals ^doubles (:samples bass) ^doubles (:samples fine)))))

(defn trace-arm [revision bpm bars phase]
  (let [[new-bank advance finish yin-var] (revisions revision)
        yin @yin-var
        samples (fixtures/passage :delay-synth {:bpm bpm :bars bars})
        handed (atom {})
        rows (atom [])
        errors (atom [])
        latest-job (volatile! nil)
        yin-trace (volatile! nil)
        observe-yin (fn [values low high]
                      (let [cpu (.getCurrentThreadCpuTime threads)
                            result (yin values low high)
                            used (- (.getCurrentThreadCpuTime threads) cpu)]
                        (vreset! yin-trace {:cpu-ns used :min-lag low :max-lag high})
                        result))
        observe-finish (fn [job]
                         (vreset! yin-trace nil)
                         (let [started (System/nanoTime)
                               cpu (.getCurrentThreadCpuTime threads)
                               result (finish job)
                               used (- (.getCurrentThreadCpuTime threads) cpu)
                               ended (System/nanoTime)]
                           (vreset! latest-job (merge (select-keys job [:id :seq])
                                                      {:start-ns started :end-ns ended :finish-cpu-ns used :yin @yin-trace}))
                           result))
        publish! (fn [result]
                   (let [callback (System/nanoTime)
                         [id extraction] (first result)
                         seq-num (:seq extraction)
                         job @latest-job
                         handoff (get @handed seq-num)]
                     (assert (= [id seq-num] ((juxt :id :seq) job)))
                     (assert handoff)
                     (swap! rows conj (merge job handoff
                                             {:finished-ns (:finished-ns extraction)
                                              :callback-ns callback
                                              :result (select-keys extraction [:status :frequency-hz :confidence :shape])}))))
        begin (System/nanoTime)]
    (with-redefs-fn {#'shape/finish-job observe-finish yin-var observe-yin}
      (fn []
        (let [worker (worker/start! publish! #(swap! errors conj (str %)))]
          (try
            (loop [start 0 bank (new-bank sample-rate)]
              (when (< (+ start block-frames) (alength ^doubles samples))
                (sleep-until! (+ begin (long (* 1e9 (/ (+ start block-frames) sample-rate)))))
                (let [{:keys [bank jobs]}
                      (advance bank specs
                               {:samples (Arrays/copyOfRange ^doubles samples (int start) (int (+ start block-frames)))
                                :sample-rate sample-rate :started-at-ms (* 1000.0 (/ start sample-rate))
                                :clock {:time-ms 0.0 :beat 0.0 :bpm bpm :playing? true}})]
                  (when (seq jobs)
                    (let [sequence (:seq (first jobs))
                          same-bass-input? (bass-pair jobs)]
                      (assert (= (count specs) (count jobs)))
                      (assert (every? #(= sequence (:seq %)) jobs))
                      (swap! handed assoc sequence {:handoff-ns (System/nanoTime) :bass-inputs-equal? same-bass-input?})
                      ((:submit! worker) jobs)))
                  (recur (+ start block-frames) bank))))
            (assert ((:stop! worker) true 5000))
            (finally ((:stop! worker) false 1000))))))
    (assert (empty? @errors) (pr-str @errors))
    (assert (= (set (keys specs)) (set (map :id @rows))))
    (assert (every? #(= (dec bars) %) (vals (frequencies (map :id @rows)))))
    (let [relative (fn [row first-ns earlier-cpu-ns]
                     (let [{:keys [handoff-ns finished-ns callback-ns start-ns end-ns]} row]
                       (-> row
                           (dissoc :handoff-ns :start-ns :end-ns :finished-ns :callback-ns)
                           (assoc :publication-ns (- finished-ns handoff-ns)
                                  :handoff-to-first-ns (- first-ns handoff-ns)
                                  :earlier-jobs-wall-ns (- start-ns first-ns)
                                  :earlier-jobs-cpu-ns earlier-cpu-ns
                                  :finish-wall-ns (- end-ns start-ns)
                                  :finish-to-publication-ns (- finished-ns end-ns)
                                  :publication-to-callback-ns (- callback-ns finished-ns)))))
          ordered (mapcat (fn [[_ batch]]
                            (let [batch (sort-by :start-ns batch)
                                  first-ns (:start-ns (first batch))]
                              (map relative batch (repeat first-ns) (reductions + 0 (map :finish-cpu-ns batch)))))
                          (sort-by key (group-by :seq @rows)))]
      {:revision revision :bpm bpm :phase phase :bars bars :rows (vec ordered)})))

(defn quantiles [nanoseconds]
  (let [values (vec (sort nanoseconds))
        rank #(nth values (dec (long (Math/ceil (* % (count values))))))]
    {:p50-ms (/ (rank 0.50) 1e6) :p95-ms (/ (rank 0.95) 1e6)
     :p99-ms (/ (rank 0.99) 1e6) :max-ms (/ (peek values) 1e6)}))

(defn summarize [{:keys [rows] :as run}]
  (let [summaries (into (sorted-map)
                        (map (fn [[id values]]
                               [id {:jobs (count values)
                                    :finish-cpu (quantiles (map :finish-cpu-ns values))
                                    :yin-cpu (quantiles (map #(get-in % [:yin :cpu-ns] 0) values))}]))
                        (group-by :id rows))
        slowest (apply max-key :publication-ns rows)]
    (merge (dissoc run :rows)
           {:jobs (count rows)
            :publication (quantiles (map :publication-ns rows))
            :handoff-to-first (quantiles (map :handoff-to-first-ns (filter #(zero? (:earlier-jobs-wall-ns %)) rows)))
            :bass-inputs-equal? (every? :bass-inputs-equal? rows)
            :by-lfo summaries
            :slowest (dissoc slowest :result)})))

(let [runs (doall (for [[bpm bars revisions phase] [[180.0 3 [:baseline :guard] :warmup]
                                                   [70.0 5 [:baseline :guard :guard :baseline] :measure]
                                                   [180.0 5 [:guard :baseline :baseline :guard] :measure]]
                        revision revisions]
                    (let [run (trace-arm revision bpm bars phase)]
                      (prn {:summary (summarize run) :raw run})
                      (flush)
                      run)))
      measured (filter #(= :measure (:phase %)) runs)]
  (doseq [[[revision bpm] [a b]] (group-by (juxt :revision :bpm) measured)]
    (assert (= (map :result (:rows a)) (map :result (:rows b))) (str revision " " bpm)))
  (prn {:verified :per-revision-repeat-result-equality :measured-cells (count measured)}))
(shutdown-agents)
