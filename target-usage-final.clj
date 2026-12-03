(require '[clojure.java.io :as io]
         '[tolglow.aim-paths :as aim]
         '[tolglow.bench-reload-takeover :as bench]
         '[tolglow.bench-show :as bench-show]
         '[tolglow.cue-timing :as timing]
         '[tolglow.show :as show]
         '[tolglow.spatial :as spatial]
         '[tolglow.spatial.targets :as targets])

(def ^:private stock targets/remember)
(def ^:private scratch (.getParent (io/file *file*)))
(def ^:private candidate
  (try
    (binding [*ns* (the-ns 'tolglow.spatial.targets)]
      (load-string (slurp (io/file scratch "target-usage-candidate.clj"))))
    targets/remember
    (finally (alter-var-root #'targets/remember (constantly stock)))))
(def ^:private variants {:stock stock :candidate candidate})
(def ^:private prepared? (boolean (ns-resolve 'tolglow.bench-reload-takeover 'capture)))
(def ^:private mode (keyword (first *command-line-args*)))
(def ^:private rounds (or (some-> (second *command-line-args*) Long/parseLong) 8))
(def ^com.sun.management.ThreadMXBean threads (java.lang.management.ManagementFactory/getThreadMXBean))

(defn direct-shape-oracle! []
  (let [checks (for [launch [nil {} {:targets []} {:targets [:f]} {:targets [:f :f :g]}
                             {:selector {:fixture-ids [:f :g]} :targets [:f :g]}
                             {:selector {:group-id :group :volume-id :volume} :targets [:f :g]}
                             {:selector {:volume-id :volume} :targets [:f :g]}]
                     source [:repl :studio :spatial :auto :autopilot nil]
                     [type id] [[:cue :c] [:effect :e]]
                     status [:accepted :rejected]
                     events [[] [:event]]
                     usage [nil false (array-map :cue {:c nil} :fixture (sorted-map :f 7 :g nil)
                                           :volume {:volume 4} :group {:group 3} :effect {:e 1})]]
                 (let [result {:model (assoc-in {:other :unchanged} targets/usage-path usage) :ack {:status status} :events events}
                       command {:op (keyword (name type) "launch") :source {:adapter source}
                                (keyword (str (name type) "-id")) id :launch launch}
                       before (stock result command)
                       after (candidate result command)]
                   (assert (= before after) {:command command :before before :after after})
                   (assert (= (pr-str before) (pr-str after)) {:command command :before before :after after})
                   1))]
    (prn {:nested-usage-cases (reduce + checks)})))

(defn measure-admission [arm {:keys [inputs prepared committed expected]}]
  (let [counts (volatile! {})]
    (with-redefs [targets/remember (variants arm)]
      (with-bindings {(ns-resolve 'tolglow.spatial '*prepared-launches*)
                      {:lookup prepared :outcome (fn [_ outcome] (vswap! counts update outcome (fnil inc 0)))}
                      #'aim/*committed-values* committed}
        (let [cpu (.getCurrentThreadCpuTime threads)
              bytes (.getCurrentThreadAllocatedBytes threads)
              observed (apply timing/advance (conj inputs @#'show/command))
              used-bytes (- (.getCurrentThreadAllocatedBytes threads) bytes)
              used-cpu (- (.getCurrentThreadCpuTime threads) cpu)]
          (assert (= {:installed 64} @counts) {:arm arm :counts @counts})
          (assert (= (timing/fired-outcomes expected) (timing/fired-outcomes observed)) {:arm arm})
          (assert (= expected observed) {:arm arm})
          {:cpu-ms (/ used-cpu 1.0e6) :alloc-kib (/ used-bytes 1024.0)})))))

(declare capture-due-frames)

(defn admission-ab! []
  (let [frames (capture-due-frames)
        n (count frames)
        measures (fn [i]
                   (let [fixture (nth frames (mod i n))]
                     (into {} (map #(vector % (measure-admission % fixture)))
                           (if (even? i) [:stock :candidate] [:candidate :stock]))))]
    (assert (= 3 n))
    (dotimes [i 100] (measures i))
    (let [rows (mapv measures (range 120))
          stat (fn [rows] (into {} (for [key [:cpu-ms :alloc-kib]] [key (bench-show/distribution (map key rows))])))]
      (prn {:admission-replay-beats n :pair-count (count rows)
            :metrics (into {} (for [arm [:stock :candidate]] [arm (stat (map arm rows))]))
            :paired-delta (stat (for [{:keys [stock candidate]} rows] (merge-with - candidate stock)))
            :raw rows}))))

(defn measure-profile [arm label]
  (let [summary @#'bench/summary
        raw (volatile! [])
        start-load (#'bench/load-average)
        result (with-redefs [targets/remember (variants arm)
                            bench/mid-frame! (fn [] (Thread/sleep 120))
                            bench/summary (fn [observations]
                                            (when (and (= rounds (count observations))
                                                       (every? #(= 64 (:rendered %)) observations))
                                              (vreset! raw (vec observations)))
                                            (summary observations))]
                 (bench/profile (#'bench/mixed-rig) rounds :background true))
        burst (:grid-burst result)]
    (assert (= rounds (count @raw)) {:arm arm :observed (count @raw) :rounds rounds})
    (assert (zero? (get-in burst [:launch-latency-frames :max])) {:arm arm :burst burst})
    (println (pr-str {:arm arm :label label :prepared? prepared? :head-count (:heads burst) :fixtures (:fixtures result)
                      :before-load start-load :after-load (#'bench/load-average)
                      :burst burst :raw @raw}))
    (flush)
    (when prepared?
      (assert (= (* 64 (inc rounds)) (get-in burst [:prepared-launches :installed])) {:arm arm :burst burst}))))

(defn capture-report! []
  (let [capture (if prepared?
                  (ns-resolve 'tolglow.bench-reload-takeover 'capture)
                  (do
                    (binding [*ns* (the-ns 'tolglow.bench-reload-takeover)]
                      (load-string (slurp (io/file scratch "inline-master-capture.clj"))))
                    (ns-resolve 'tolglow.bench-reload-takeover 'capture)))
        modes (if prepared? [:inline :prepared-ahead :prepared-thread] [:inline])
        order [[:stock false] [:candidate true] [:candidate false] [:stock true]]
        all (into {} (for [[arm selector?] order launch-mode modes]
                       [[arm selector? launch-mode]
                        (with-redefs [targets/remember (variants arm)]
                          (capture 2 launch-mode selector?))]))
        baseline (:digests (get all [:stock false :inline]))]
    (assert (= 100 (count baseline)))
    (doseq [[[arm selector? launch-mode :as k] result] all]
      (assert (= baseline (:digests result)) {:capture k})
      (when (and prepared? (not= :inline launch-mode))
        (assert (= 128 (get-in result [:prepared-launches :installed])) {:capture k :result (dissoc result :digests)})))
    (prn {:capture-only true :ordered-frame-digests baseline
          :aggregate-sha ((ns-resolve 'tolglow.bench-reload-takeover 'frame-digest) (map #(.getBytes ^String %) baseline))
          :comparisons (into {} (map (fn [[k v]] [k (dissoc v :digests)])) all)})))

(direct-shape-oracle!)
(case mode
  :admission (do
               (assert prepared?)
               (load-file (str scratch "/capture-three-beats.clj"))
               (admission-ab!))
  :timing (do
            (when-not prepared? (capture-report!) (flush))
            (doseq [[arm label] [[:stock :a1] [:candidate :b1] [:candidate :b2] [:stock :a2]]]
              (measure-profile arm label)))
  :capture (capture-report!)
  :qualify (do
             (load-file (str scratch "/compact-owner.clj"))
             ((resolve 'same-runtime-tick-ab!))
             (when prepared?
               (load-file (str scratch "/capture-three-beats.clj"))
               (admission-ab!))
             (capture-report!))
  :verify (do
            (capture-report!)
            (flush)
            (doseq [[arm label] [[:stock :a1] [:candidate :b1] [:candidate :b2] [:stock :a2]]]
              (measure-profile arm label)))
  (throw (ex-info "Unknown diagnostic mode" {:mode mode})))
(shutdown-agents)
