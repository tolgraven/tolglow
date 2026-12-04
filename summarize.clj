(require '[clojure.edn :as edn] '[clojure.pprint :as pp])

(defn us [ns] (when (number? ns) (Math/round (/ (double ns) 1000.0))))

(defn dist [values]
  (let [xs (vec (sort (remove nil? values)))
        n (count xs)]
    (when (pos? n)
      (into {:max (us (peek xs)) :mean (us (/ (reduce + xs) n))}
            (map (fn [[label q]]
                   (let [i (dec (long (Math/ceil (* q n))))]
                     [label (us (nth xs i))]))
                 [[:p50 0.50] [:p95 0.95] [:p99 0.99]])))))

(defn duration [[_ start end]] (- end start))
(defn cpu [[_ _ _ cpu]] cpu)
(defn gap [span] (- (duration span) (cpu span)))
(defn covered? [[_ from to] [_ start end]] (<= from start end to))

(defn tree [spans]
  (loop [[span & remaining] (sort-by (fn [[_ start end]] [start (- end)]) spans) out []]
    (if span
      (let [parent (last (keep-indexed (fn [i node] (when (covered? (:span node) span) i)) out))]
        (recur remaining (cond-> (conj out {:span span})
                           parent (update-in [parent :children] (fnil conj []) span))))
      out)))

(defn exclusive [spans]
  (reduce (fn [result {:keys [span children]}]
            (let [key (first span)
                  wall (- (duration span) (transduce (map duration) + 0 children))
                  cpu (- (cpu span) (transduce (map cpu) + 0 children))]
              (update result key #(merge-with + % {:wall wall :cpu cpu :gap (- wall cpu)}))))
          {} (tree spans)))

(defn overlap [row start end shift-start shift-end]
  (max 0 (- (min (:end-ns row) (+ end shift-end))
            (max (:start-ns row) (+ start shift-start)))))

(defn covered-by-jfr? [row capture]
  (let [[start end] (get-in capture [:gc-pauses :clock :coverage-ns])]
    (and (= :aligned (get-in capture [:gc-pauses :status]))
         (<= start (:start-ns row) (:end-ns row) end))))

(defn jfr-intervals [row capture]
  (when (covered-by-jfr? row capture)
    (let [[low high] (get-in capture [:gc-pauses :clock :offset-ns])
          annotate
          (fn [{:keys [start-ns end-ns duration-ns] :as event}]
            (let [end (or end-ns (+ start-ns duration-ns))
                  least (overlap row start-ns end high low)
                  most (overlap row start-ns end low high)]
              (when (pos? most)
                (assoc (select-keys event [:type :thread :path :gc-id])
                       :overlap-lower-us (us least) :overlap-upper-us (us most)))))]
      {:gc (into [] (keep annotate) (get-in capture [:gc-pauses :pauses]))
       :other (into [] (keep annotate) (:jfr-events capture))})))

(defn stages-by-wall [spans n]
  (into []
        (comp (take n) (map (fn [[stage times]]
                              (into {:stage stage}
                                    (map (fn [[key value]] [(keyword (str (name key) "-us")) (us value)]))
                                    times))))
        (sort-by (comp - :wall val) spans)))

(defn sum-in [stage spans measure]
  (transduce (comp (filter #(= stage (first %))) (map measure)) + 0 spans))

(defn summarize-row [{:keys [i start-ns end-ns owner-cpu-ns worker-cpu-ns owner-runqueue-ns worker-runqueue-ns
                              cgroup-throttle-events owner-spans worker-spans changes] :as row}
                    capture]
  (let [wall (- end-ns start-ns)
        stages (exclusive (conj owner-spans [:tick-shell start-ns end-ns owner-cpu-ns]))
        jfr (jfr-intervals row capture)]
    (cond-> {:frame i :logical-ms (* 25 i)
             :wall-us (us wall) :owner-cpu-us (us owner-cpu-ns) :worker-cpu-us (us worker-cpu-ns)
             :off-owner-cpu-us (us (- wall owner-cpu-ns)) :owner-runqueue-us (us owner-runqueue-ns)
             :worker-runqueue-us (us worker-runqueue-ns)
             :cgroup-throttle-events cgroup-throttle-events :changes changes :jfr jfr}
      (seq owner-spans)
      (assoc :largest-exclusive-owner-spans (stages-by-wall stages 4)
             :render-frame-wall-us (us (sum-in :render-frame owner-spans duration))
             :engine-wall-us (us (sum-in :engine owner-spans duration))
             :owner-worker-map-wall-us (when (some #(= :worker-map (first %)) owner-spans)
                                         (us (sum-in :worker-map owner-spans duration)))
             :owner-worker-map-cpu-us (when (some #(= :worker-map (first %)) owner-spans)
                                        (us (sum-in :worker-map owner-spans cpu)))
             :batch-eval-cpu-us (us (+ (sum-in :evaluate-batch owner-spans cpu)
                                        (sum-in :evaluate-batch worker-spans cpu)))))))

(defn count-by [f xs] (count (filter f xs)))

(defn summarize [capture]
  (let [rows (:rows capture)
        frame-wall #(- (:end-ns %) (:start-ns %))
        frame-gap #(- (frame-wall %) (:owner-cpu-ns %))
        over-25 (filterv #(> % 25000000) (map frame-wall rows))
        tail (sort-by (juxt (comp - frame-wall) :i) rows)
        slowest (mapv #(summarize-row % capture) (take 8 tail))
        covered (filter #(covered-by-jfr? % capture) rows)
        owner-park? #(some (fn [e] (and (= (:type e) "jdk.ThreadPark") (pos? (:overlap-lower-us e))))
                           (get-in % [:jfr :other]))
        stage-dists (when (seq (:owner-spans (first rows)))
                      (let [exclusive-rows (map (fn [row]
                                                  (exclusive (conj (:owner-spans row)
                                                                   [:tick-shell (:start-ns row) (:end-ns row) (:owner-cpu-ns row)]))) rows)]
                        (into (sorted-map)
                              (map (fn [stage]
                                     [stage {:wall-us (dist (map #(get-in % [stage :wall] 0) exclusive-rows))
                                             :cpu-us (dist (map #(get-in % [stage :cpu] 0) exclusive-rows))
                                             :gap-us (dist (map #(get-in % [stage :gap] 0) exclusive-rows))}]))
                              (into #{} (mapcat keys) exclusive-rows))))]
    {:mode (:mode capture) :recorded-at (:recorded-at capture)
     :parity (:parity capture) :timeline (:timeline capture)
     :wall-us (dist (map frame-wall rows))
     :owner-cpu-us (dist (map :owner-cpu-ns rows))
     :worker-cpu-us (dist (map :worker-cpu-ns rows))
     :owner-plus-worker-cpu-us (dist (map #(+ (:owner-cpu-ns %) (:worker-cpu-ns %)) rows))
     :off-owner-cpu-us (dist (map frame-gap rows))
     :owner-runqueue-us (dist (map :owner-runqueue-ns rows))
     :worker-runqueue-us (dist (map :worker-runqueue-ns rows))
     :owner-allocation-bytes-p50 (some->> (dist (keep #(some-> (:owner-allocation-bytes %) (* 1000)) rows)) :p50)
     :ticks-over-25ms (count over-25)
     :ticks-with-cgroup-throttle (count-by #(pos? (or (:cgroup-throttle-events %) 0)) rows)
     :cgroup-throttle-delta (when (:cgroup-start capture)
                              (select-keys (merge-with - (:cgroup-end capture) (:cgroup-start capture))
                                           [:nr_periods :nr_throttled :throttled_usec]))
     :gc-start (:gc-start capture)
     :gc-end (:gc-end capture)
     :gc-pause-receipts (select-keys (:gc-pauses capture) [:status :reason])
     :frames-covered-by-jfr (count covered)
     :frames-with-gc-pause (count-by #(some (fn [e] (pos? (:overlap-lower-us e))) (:gc (jfr-intervals % capture))) covered)
     :frames-with-owner-park (count-by #(owner-park? {:jfr (jfr-intervals % capture)}) covered)
     :stages-exclusive stage-dists
     :changed-frames (mapv #(summarize-row % capture) (filter :changes rows))
     :off-tick-compile-tasks (:off-tick-compile-tasks capture)
     :slowest slowest}))

(let [reports (mapv #(edn/read-string (slurp %)) *command-line-args*)]
  (doseq [{:keys [mode rows]} reports]
    (when-not (and (= (range 200 600) (map :i rows))
                   (every? (fn [{:keys [owner-spans]}]
                             (or (empty? owner-spans)
                                 (= 1 (count-by #(= :packet-encode (first %)) owner-spans))))
                           rows))
      (throw (ex-info "The frame or packet receipts are incomplete." {:mode mode}))))
  (when (and (seq reports) (not (apply = (map :parity reports))))
    (throw (ex-info "Capture model or ordered ArtDMX digests differ."
                    {:parity (mapv (juxt :mode :parity) reports)})))
  (pp/pprint (mapv summarize reports)))
