(binding [*command-line-args* nil]
  (load-file (str (.getParent (.getParentFile (java.io.File. *file*))) "/profile.clj")))
(require '[clojure.java.io :as io])
(def scratch (.getParent (io/file *file*)))
(load-file (str scratch "/prefix-template.clj"))

(def physical? (= "naut" (first *command-line-args*)))
(def stock-submit show/submit!)
(def ^com.sun.management.ThreadMXBean allocation-bean
  (java.lang.management.ManagementFactory/getThreadMXBean))

(defn overrides [scenario]
  (case scenario
    :ordinary nil
    :mixed (let [options (mapv #(hash-map :level (/ % 4.0)) (range 4))]
             (into [] (mapcat #(repeat 16 %)) options))
    :unique (mapv #(hash-map :level (/ % 64.0)) (range 64))))

(defn run-arm [arm scenario expected-launches run]
  (let [values (overrides scenario)
        count-launches (volatile! 0)
        publication (volatile! nil)
        submit (fn submit
                 ([runtime payload] (submit runtime :command payload nil))
                 ([runtime type payload] (submit runtime type payload nil))
                 ([runtime type payload authority]
                  (let [burst? (and (= :command type) (= :cue/launch (:op payload))
                                    (= :burst (:cue-id payload)) (:grid payload))
                        payload (if burst?
                                  (let [index (mod (dec (vswap! count-launches inc)) 64)]
                                    (cond-> payload values (assoc-in [:launch :params] (nth values index))))
                                  payload)
                        reply (stock-submit runtime type payload authority)]
                    (when (and (= :definition type) (= :burst (get-in payload [:definition :id])))
                      (vreset! publication reply))
                    reply)))
        definitions (cond-> {#'show/submit! submit}
                      (= :candidate arm) (merge candidate-defs))
        result (try
                 (with-redefs-fn definitions run)
                 (catch Exception failure
                   (binding [*out* *err*]
                     (let [receipt (when-let [pending @publication] (deref pending 0 :pending))]
                       (prn {:qualification-error (.getMessage failure) :arm arm :scenario scenario
                             :offered @count-launches
                             :publication (if (map? receipt) (select-keys receipt [:status :code :reason]) receipt)})))
                   (throw failure)))]
    (assert (= expected-launches @count-launches) {:arm arm :scenario scenario :offered @count-launches})
    result))

(defn with-grid-allocation [recorder]
  (let [{:keys [redefs frame]} recorder
        advance (redefs #'timing/advance)]
    (assoc redefs #'timing/advance
           (fn [& args]
             (if @frame
               (let [before (.getCurrentThreadAllocatedBytes allocation-bean)
                     result (apply advance args)
                     allocated (/ (- (.getCurrentThreadAllocatedBytes allocation-bean) before) 1024.0)]
                 (vswap! frame update-in [:grid-admission :alloc-kib] (fnil + 0.0) allocated)
                 result)
               (apply advance args))))))

(defn distribution [samples]
  (let [values (vec (sort samples))
        n (count values)
        percentile #(nth values (dec (long (Math/ceil (* n %)))))]
    {:n n :p50 (percentile 0.50) :p95 (percentile 0.95)
     :min (first values) :max (peek values)}))

(defn measures [bursts]
  (let [frames (map :beat-frame bursts)]
    {:owner-wall-ms (distribution (map :ms frames))
     :owner-cpu-ms (distribution (map :cpu-ms frames))
     :owner-alloc-kib (distribution (map :alloc-kb frames))
     :grid-wall-ms (distribution (map #(get-in % [:grid-admission :ms]) frames))
     :grid-cpu-ms (distribution (map #(get-in % [:grid-admission :cpu-ms]) frames))
     :grid-alloc-kib (distribution (map #(get-in % [:grid-admission :alloc-kib]) frames))}))

(defn pace-smoke [deadline]
  (loop [remaining (- deadline (System/nanoTime))]
    (when (pos? remaining)
      (java.util.concurrent.locks.LockSupport/parkNanos remaining)
      (recur (- deadline (System/nanoTime))))))

(defn timed-run! []
  (let [{:keys [rt clock heads]} (#'bench/burst-runtime true)
        {:keys [frame] :as recorder} (#'bench/stage-recorder rt)
        standing (count (get-in @(:state rt) [:model :instances]))
        fixtures (count (get-in @(:state rt) [:model :rig :fixtures]))
        shapes (if physical?
                 (vec (concat (repeat 4 :ordinary) [:mixed :unique] (repeat 4 :ordinary) [:mixed :unique]))
                 [:ordinary :mixed :unique])
        warm-arms [[:reference :ordinary] [:candidate :ordinary]
                   [:reference :ordinary] [:candidate :ordinary] [:candidate :mixed] [:candidate :unique]]
        arms [[:reference :a1] [:candidate :b] [:reference :a2]]
        row (fn [arm scenario]
              (let [before (#'bench/load-average)
                    result (run-arm arm scenario 64 #(#'bench/burst! recorder clock heads))
                    after (#'bench/load-average)]
                (assert (= 64 (get-in result [:beat-frame :rendered])) result)
                (assert (zero? (:launch-latency-frames result)) result)
                (assert (number? (get-in result [:beat-frame :grid-admission :alloc-kib])) result)
                (dotimes [_ 30] (#'bench/measured-tick! recorder clock))
                (assoc (select-keys result [:case :beat-frame :frame-compiles :launch-latency-frames])
                       :scenario scenario :load-before before :load-after after)))]
    (try
      (assert (= [64 100 2112] [(count heads) standing fixtures]))
      (#'bench/count-frame-compiles! rt frame (Thread/currentThread))
      (with-redefs-fn
        (cond-> (with-grid-allocation recorder)
          (not physical?) (assoc #'bench/mid-frame! (fn [] (Thread/sleep 120))
                                 #'bench/spin-until! pace-smoke))
        (fn []
          (dotimes [_ 60] (#'bench/measured-tick! recorder clock))
          (doseq [[arm scenario] warm-arms] (row arm scenario))
          (doseq [[arm label] arms]
            (let [results (mapv #(row arm %) shapes)]
              (prn {:arm arm :label label :standing standing :fixtures fixtures
                    :metrics (into {} (map (fn [[scenario rows]] [scenario (measures rows)]))
                                   (group-by :scenario results))
                    :raw results})
              (flush)))))
      (let [counts ((requiring-resolve 'tolglow.show.launch-prep/counts) (:launch-prep rt))
            launches (* 64 (+ (count warm-arms) (* (count arms) (count shapes))))]
        (assert (= launches (:installed counts)) {:expected launches :actual counts})
        (prn {:prepared-counters counts})
        (flush))
      (finally (show/stop! rt)))))

(defn parity-run! []
  (let [cases (for [scenario [:ordinary :mixed :unique]
                    arm [:reference :candidate]]
                [scenario arm])
        expected-hits {:ordinary 63 :mixed 15 :unique 0}
        output (reduce (fn [results [scenario arm]]
                         (let [hits (volatile! 0)
                               captured (binding [*hits* hits]
                                          (run-arm arm scenario 64 #(bench/capture 1 :prepared-ahead false)))
                               packet-log (:digests captured)
                               aggregate (#'bench/frame-digest (map #(.getBytes ^String %) packet-log))]
                           (assert (= 60 (count packet-log)))
                           (assert (= 64 (get-in captured [:prepared-launches :installed])))
                           (assert (= @hits (if (= :candidate arm) (expected-hits scenario) 0))
                                   {:scenario scenario :arm arm :hits @hits})
                           (when (= :candidate arm)
                             (assert (= (get-in results [[scenario :reference] :digests]) packet-log) scenario))
                           (assoc results [scenario arm]
                                  {:digests packet-log :aggregate-sha aggregate :installed 64 :hits @hits})))
                       (sorted-map) cases)]
    (prn {:parity :ordered-artdmx :scenarios output})
    (flush)))

(prn {:capture-only true :naut-screen physical? :java (System/getProperty "java.version")
      :jdk-vendor (System/getProperty "java.vendor") :os (System/getProperty "os.name")
      :arch (System/getProperty "os.arch") :effective-cpus (.availableProcessors (Runtime/getRuntime))
      :maximum-heap (.maxMemory (Runtime/getRuntime)) :load-at-start (#'bench/load-average)})
(flush)
(timed-run!)
(parity-run!)
(prn {:load-at-end (#'bench/load-average)})
(shutdown-agents)
