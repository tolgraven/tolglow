(load-file (str (first *command-line-args*) "/crossover-support.clj"))

(def permutations {:bass [0 1 2 3 4 5] :full [2 1 0 3 4 5]})
(def callback-orders (update-vals permutations #(mapv ids %)))
(def inputs (vec (for [bpm tempos bar [1 2]] [bpm bar])))

(defn run-arm [send! ordinals batches coords arm gap]
  (vreset! ordinals (permutations arm))
  (send! (get batches coords) gap))

(defn arm-order [rotation round input-index]
  (if (even? (+ rotation round input-index)) [:bass :full] [:full :bass]))

(defn finish-row [result]
  (let [[id extraction] (first result)
        [trigger acquired acquired-cpu entry entry-cpu ready-cpu] (::worker/timing (meta result))
        ready (:finished-ns extraction)]
    (check! (and (= trigger :signal) (<= acquired entry ready) (<= 0 acquired-cpu entry-cpu ready-cpu))
            [:worker-clocks id])
    {:id id :ready ready :entry entry :acquired acquired :finish-cpu-ns (- ready-cpu entry-cpu)
     :status (:status extraction)}))

(defn check-and-report [expected events {:keys [coords arm handed submitted idle-ns callbacks round chronology]}]
  (let [musical (into {} (map (fn [callback]
                               (let [[id extraction] (first callback)]
                                 [id [(bits (dissoc extraction :finished-ns))
                                      (dissoc (meta callback) ::worker/timing)]]))) callbacks)
        rows (mapv finish-row callbacks)
        acquired (:acquired (first rows))
        first-entry (:entry (first rows))
        ready (:ready (peek rows))
        finish-cpu (reduce + (map :finish-cpu-ns rows))
        finish-wall (transduce (map #(- (:ready %) (:entry %))) + rows)]
    (check! (= (callback-orders arm) (mapv :id rows)) [:callback-order coords round arm])
    (check! (= (get expected coords) musical) [:exact-by-id coords round arm])
    (check! (and (<= handed acquired first-entry ready)
                 (apply = (map :acquired rows))
                 (every? (fn [[a b]] (<= (:ready a) (:entry b))) (partition 2 1 rows)))
            [:serial-readiness coords round arm])
    {:bpm (first coords) :bar (second coords) :first arm :round round :chronology chronology
     :idle-ns idle-ns :submit-ns (- submitted handed) :handoff-to-acquire-ns (- acquired handed)
     :acquire-to-first-ns (- first-entry acquired) :handoff-to-ready-ns (- ready handed)
     :between-finishes-ns (- ready first-entry finish-wall) :finish-cpu-ns finish-cpu
     :finish-wall-minus-cpu-ns (- finish-wall finish-cpu)
     :events (frequencies (map :kind (filter #(and (< (:start %) ready) (> (:end %) handed)) events)))
     :jobs (mapv (fn [ordinal row]
                   (-> row (assoc :ordinal ordinal
                                  :handoff-to-ready-ns (- (:ready row) handed)
                                  :finish-wall-ns (- (:ready row) (:entry row)))
                       (dissoc :acquired :entry :ready)))
                 (range 1 7) rows)}))

(let [^ThreadMXBean clock worker/threads]
  (check! (.isCurrentThreadCpuTimeSupported clock) :thread-cpu)
  (when-not (.isThreadCpuTimeEnabled clock) (.setThreadCpuTimeEnabled clock true)))

(let [bars (into {} (for [bpm tempos] [bpm (subvec (job-batches :delay-synth bpm 5 0) 0 2)]))
      batches (into {} (for [[bpm bar :as coords] inputs] [coords (get-in bars [bpm (dec bar)])]))
      manifest (input-manifest bars)
      published (with-open [reader (io/reader (str scratch "/kit/worker-crossover/short-1.jsonl"))]
                  (json/read-str (.readLine reader)))
      reference (update-vals batches
                             (fn [jobs]
                               (into {} (map (fn [job] [(:id job) [(bits (shape/finish-job job)) (meta job)]])) jobs)))
      [rotation rounds warm-rounds gap] (case run-name
                                         "smoke" [0 2 2 1000000]
                                         "ordinal-1" [0 48 16 40000000]
                                         "ordinal-2" [1 48 16 40000000])
      ordinals (volatile! (:bass permutations))]
  (check! (= (json/read-str (json/write-str manifest)) (get published "input-manifest"))
          :published-exact-inputs)
  (println (json/write-str {:run run-name :java (System/getProperty "java.version") :clojure (clojure-version)
                            :processors (.availableProcessors (Runtime/getRuntime)) :heap-bytes (.maxMemory (Runtime/getRuntime))
                            :rounds-per-input rounds :rotation rotation :warm-batches (* 8 warm-rounds)
                            :requested-idle-ns gap :callback-orders callback-orders :input-manifest manifest
                            :jfr ["jdk.Compilation" "jdk.GCPhasePause"]}))
  (with-open [recording (Recording.)]
    (doseq [event ["jdk.Compilation" "jdk.GCPhasePause"]]
      (.withoutStackTrace (.withThreshold (.enable recording event) Duration/ZERO)))
    (.start recording)
    (binding [worker/*diagnostic-ordinals* ordinals]
      (with-worker
        (fn [send!]
          (doseq [round (range warm-rounds) [index coords] (map-indexed vector inputs)
                  arm (arm-order rotation round index)]
            (run-arm send! ordinals batches coords arm 0))
          (let [anchor0 (anchor)
                raw (vec (for [round (range rounds)
                               lane (range (count inputs))
                               :let [index (mod (+ lane round rotation) (count inputs))
                                     coords (inputs index)
                                     order (arm-order rotation round index)]
                               arm order]
                           (merge {:coords coords :round round :arm arm :chronology order}
                                  (run-arm send! ordinals batches coords arm gap))))
                anchor1 (anchor)
                events (jfr-events recording anchor0)]
            (doseq [observation raw]
              (println (json/write-str (check-and-report reference events observation))))
            (println (json/write-str {:run run-name :checked-callbacks (* 6 (count raw))
                                      :clock-anchor-drift-ns (- (event-nano anchor0 (:wall anchor1)) (:nano anchor1))
                                      :anchor-brackets-ns [(:span anchor0) (:span anchor1)]
                                      :jfr-event-counts (frequencies (map :kind events))}))))))))
(shutdown-agents)
