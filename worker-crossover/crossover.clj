(require '[clojure.data.json :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io])
(import '[java.io PushbackReader]
        '[java.lang.management ThreadMXBean]
        '[java.security MessageDigest]
        '[java.time Duration Instant]
        '[java.util ArrayList HexFormat]
        '[jdk.jfr Recording]
        '[jdk.jfr.consumer RecordedEvent RecordingFile])

(def scratch (first *command-line-args*))
(def run-name (second *command-line-args*))
(load-file (str scratch "/prepared.clj"))

(defn check! [condition detail]
  (when-not condition (throw (ex-info "Crossover check failed" {:detail detail}))))

(defn read-forms [path]
  (with-open [reader (PushbackReader. (io/reader path))]
    (into [] (take-while #(not= ::eof %) (repeatedly #(edn/read {:eof ::eof} reader))))))

(defn digest [value]
  (-> (MessageDigest/getInstance "SHA-256")
      (.digest (.getBytes (pr-str value) "UTF-8"))
      ((fn [bytes] (.formatHex (HexFormat/of) bytes)))))

(defn input-manifest [batches]
  (into (sorted-map)
        (for [[bpm bars] batches]
          [bpm (mapv (fn [jobs]
                       {:ids (mapv :id jobs) :seq (:seq (first jobs))
                        :lengths (mapv #(alength ^doubles (:samples %)) jobs)
                        :sha256 (digest (mapv #(bits (update % :samples vec)) jobs))})
                     bars)])))

(defn call-batch! [submit! jobs waiting gap-ns]
  (let [reply (promise)
        rows (ArrayList. 6)]
    (vreset! waiting [reply rows])
    (let [idle-start (System/nanoTime)]
      (when (pos? gap-ns)
        (Thread/sleep (quot gap-ns 1000000) (int (mod gap-ns 1000000))))
      (let [handed (System/nanoTime)
            _ (submit! jobs)
            submitted (System/nanoTime)
            callbacks (deref reply 5000 ::timeout)]
        (when (instance? Throwable callbacks) (throw callbacks))
        (check! (identical? rows callbacks) [:timeout (mapv :id jobs)])
        {:handed handed :submitted submitted :idle-ns (- handed idle-start)
         :callbacks callbacks}))))

(defn with-worker [work]
  (let [waiting (volatile! nil)
        owner (worker/start!
               (fn [callback]
                 (let [[reply ^ArrayList rows] @waiting]
                   (.add rows callback)
                   (when (= 6 (.size rows)) (deliver reply rows))))
               (fn [error] (deliver (first @waiting) error)))]
    (try
      (work #(call-batch! (:submit! owner) %1 waiting %2))
      (finally (check! ((:stop! owner) true 5000) :stopped)))))

(defn anchor []
  (apply min-key :span
         (repeatedly 8 #(let [n0 (System/nanoTime) wall (Instant/now) n1 (System/nanoTime)]
                          {:nano (+ n0 (quot (- n1 n0) 2)) :span (- n1 n0) :wall wall}))))

(defn event-nano [{:keys [^Instant wall nano]} ^Instant at]
  (+ nano (.toNanos (Duration/between wall at))))

(defn jfr-events [^Recording recording anchor0]
  (let [output (.toPath (io/file scratch (str run-name ".jfr")))]
    (.stop recording)
    (.dump recording output)
    (mapv (fn [^RecordedEvent event]
            {:kind (.getName (.getEventType event))
             :start (event-nano anchor0 (.getStartTime event))
             :end (event-nano anchor0 (.getEndTime event))})
          (RecordingFile/readAllEvents output))))

(defn summarize-batch [{:keys [bpm input position pair order handed submitted idle-ns callbacks]}
                       expected events]
  (let [musical (mapv (fn [callback]
                        (let [[id extraction] (first callback)]
                          [id (bits (dissoc extraction :finished-ns))
                           (dissoc (meta callback) ::worker/timing)])) callbacks)
        rows (mapv (fn [callback]
                     (let [[id {:keys [finished-ns seq status]}] (first callback)
                           [trigger acquired acquired-cpu entry entry-cpu ready-cpu]
                           (::worker/timing (meta callback))]
                       (check! (and (= :signal trigger) (<= handed acquired entry finished-ns)
                                    (<= 0 acquired-cpu entry-cpu ready-cpu)) [:timing id seq])
                       {:id id :seq seq :status status :acquired acquired :entry entry :ready finished-ns
                        :finish-cpu-ns (- ready-cpu entry-cpu) :finish-wall-ns (- finished-ns entry)}))
                   callbacks)
        start (:acquired (first rows))
        ready (:ready (peek rows))
        counts (frequencies (map :kind (filter #(and (< (:start %) ready) (> (:end %) handed)) events)))
        finish-cpu (reduce + (map :finish-cpu-ns rows))
        finish-wall (reduce + (map :finish-wall-ns rows))]
    (check! (= (get-in expected [bpm input]) musical) [:output bpm input position pair order])
    (check! (= ids (mapv :id rows)) [:order bpm input position pair order])
    (check! (and (apply = (map :acquired rows))
                 (every? (fn [[a b]] (<= (:ready a) (:entry b))) (partition 2 1 rows)))
            [:serial-timing bpm input position])
    {:run run-name :bpm bpm :input (inc input) :position position :pair pair :order order
     :idle-ns idle-ns :submit-ns (- submitted handed) :handoff-to-acquire-ns (- start handed)
     :acquire-to-ready-ns (- ready start) :handoff-to-ready-ns (- ready handed)
     :acquire-to-first-ns (- (:entry (first rows)) start)
     :between-finishes-ns (- ready (:entry (first rows)) finish-wall)
     :finish-cpu-ns finish-cpu :finish-wall-minus-cpu-ns (- finish-wall finish-cpu)
     :events counts
     :jobs (mapv #(-> % (assoc :handoff-to-ready-ns (- (:ready %) handed))
                      (dissoc :acquired :entry :ready)) rows)}))

(let [^ThreadMXBean clock worker/threads]
  (check! (.isCurrentThreadCpuTimeSupported clock) :thread-cpu)
  (when-not (.isThreadCpuTimeEnabled clock) (.setThreadCpuTimeEnabled clock true)))

(let [batches (into {} (map (fn [bpm] [bpm (subvec (job-batches :delay-synth bpm 5 0) 0 2)]) tempos))
      expected (update-vals batches
                            (fn [bars]
                              (mapv (fn [jobs]
                                      (mapv (fn [job] [(:id job) (bits (shape/finish-job job)) (meta job)])
                                            (sort-by (comp str :id) jobs))) bars)))
      modes {"smoke" [1 tempos 1000000] "short-1" [16 tempos 40000000]
             "short-2" [16 (reverse tempos) 40000000] "bar-gap" [3 (reverse tempos) nil]}
      [pairs tempo-order short-gap] (get modes run-name)
      warm-loops (if (= run-name "smoke") 2 32)
      phase-offset (if (= run-name "short-2") 1 0)]
  (check! pairs :run-name)
  (doseq [file ["trace-1.edn" "trace-2.edn"]
          :let [traces (read-forms (str scratch "/kit/naut/" file))
                by-bpm (into {} (map (juxt :bpm :rows) (filter #(= :measure (:phase %)) traces)))]
          bpm tempos
          i (range 2)]
    (let [expected-rows (mapv (fn [[id result _]] [id (:seq result) (:status result)]) (get-in expected [bpm i]))
          archived (mapv (juxt :id :seq :status) (nth (vec (partition 6 (get by-bpm bpm))) i))]
      (check! (= expected-rows archived) [:recorded-status file bpm i])))
  (println (json/write-str {:run run-name :java (System/getProperty "java.version")
                            :processors (.availableProcessors (Runtime/getRuntime))
                            :pairs-per-tempo pairs :jfr ["jdk.Compilation" "jdk.GCPhasePause"]
                            :warm-batches (* 4 warm-loops) :input-manifest (input-manifest batches)}))
  (with-open [recording (Recording.)]
    (doseq [event ["jdk.Compilation" "jdk.GCPhasePause"]]
      (.withoutStackTrace (.withThreshold (.enable recording event) Duration/ZERO)))
    (.start recording)
    (with-worker (fn [send!]
                   (dotimes [_ warm-loops]
                     (doseq [bpm tempos jobs (batches bpm)] (send! jobs 0)))))
    (let [anchor0 (anchor)
          raw (vec
               (for [pair (range pairs)
                     bpm (if (even? pair) tempo-order (reverse tempo-order))
                     :let [tempo-index (if (= bpm (first tempos)) 0 1)
                           orders (if (even? (+ phase-offset pair tempo-index)) [[0 1] [1 0]] [[1 0] [0 1]])
                           gap-ns (or short-gap (long (/ 240000000000.0 bpm)))]
                     order orders
                     row (with-worker (fn [send!]
                                        (mapv (fn [position input]
                                                (merge {:bpm bpm :input input :position position
                                                        :pair pair :order (mapv inc order)}
                                                       (send! (get-in batches [bpm input]) gap-ns)))
                                              ["fresh" "reused"] order)))]
                 row))
          anchor1 (anchor)
          events (jfr-events recording anchor0)]
      (doseq [observation raw]
        (println (json/write-str (summarize-batch observation expected events))))
      (println (json/write-str {:run run-name :checked-callbacks (* 6 (count raw))
                                :clock-anchor-drift-ns (- (event-nano anchor0 (:wall anchor1)) (:nano anchor1))
                                :anchor-brackets-ns [(:span anchor0) (:span anchor1)]
                                :jfr-event-counts (frequencies (map :kind events))})))))
(shutdown-agents)
