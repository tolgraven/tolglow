(require '[afterglow.render.frame :as frame]
         '[tolglow.bench-show :as bench]
         '[tolglow.perf.weighted-live :as live]
         '[tolglow.perf.weighted-live.producer-stages :as stages])
(import '[com.sun.management ThreadMXBean] '[java.lang.management ManagementFactory])
(def ^ThreadMXBean metrics (ManagementFactory/getThreadMXBean))
(def ^:dynamic *spans* nil)
(def rows (atom []))
(def options (atom nil))
(def group-counts (atom nil))
(def first-covered (atom nil))
(def names '[afterglow.render.frame/resolve-contributions
             afterglow.render.frame/prepare-contributions
             afterglow.render.frame/target-plan
             afterglow.render.frame/compose-layers
             afterglow.render.frame/resolve-partitioned
             afterglow.render.frame/resolve-general-contributions
             afterglow.render.coverage/plan
             afterglow.render.frame/general-targets
             afterglow.render.frame/merge-packed-column!
             afterglow.render.frame/merge-packed-batches!
             afterglow.render.frame/merge-packed-assignments!
             afterglow.render.frame/merge-general-assignments!
             afterglow.render.frame/merge-general-batch!
             afterglow.render.frame/pack-dense-state
             afterglow.render.frame/pack-general-state
             afterglow.render.fields/frame-evaluator])
(defn shape [blocks]
  (mapv (fn [{:keys [kind batch assignments] :as b}]
          (case kind
            :assignments [kind (count assignments) (frequencies (map :attribute assignments))]
            :batch [kind (count (:target-ids batch)) (:blend batch) (:opacity batch)
                    (into {} (map (fn [[k v]] [k (alength ^doubles (:values v))])) (:outputs batch))])) blocks))
(defn record [key call]
  (let [tid (.getId (Thread/currentThread))
        bytes (.getThreadAllocatedBytes metrics tid)
        cpu (.getCurrentThreadCpuTime metrics)
        wall (System/nanoTime)
        result (call)
        w (- (System/nanoTime) wall)
        c (- (.getCurrentThreadCpuTime metrics) cpu)
        b (- (.getThreadAllocatedBytes metrics tid) bytes)]
    (vswap! *spans* update key (fn [[ow oc ob n]] [(+ (or ow 0) w) (+ (or oc 0) c) (+ (or ob 0) b) (inc (or n 0))]))
    result))
(defn instrument [v]
  (let [f @v, k (keyword (name (:name (meta v))))]
    (if (= k :frame-evaluator)
      (fn [evaluate] (let [g (f evaluate)] (fn [blocks]
        (if *spans* (record :deferred-fields #(g blocks)) (g blocks)))))
      (fn [& args]
        (if *spans*
          (let [result (record k #(apply f args))]
            (when (= k :resolve-contributions)
              (when-not @options (reset! options (select-keys (nth args 2) [:include-values? :compact-values? :master :blackout? :hdr :typed-layers?])))
              (when-not @group-counts (reset! group-counts (shape (nth args 1)))))
            (when (and (= k :plan) (not @first-covered))
              (reset! first-covered
                      (mapv (fn [block]
                              [(:kind block) (count (get-in block [:compiled :target-ids]))
                               (if (get-in block [:compiled :target-indices]) :indexed :prefix)
                               (mapv (juxt :attribute :components :afterglow.render.coverage/validate-prefix)
                                     (get-in block [:compiled :columns]))]) result)))
            result)
          (apply f args))))))
(defn instrument-compute [v]
  (let [f @v]
    (fn [owner start]
      (let [g (f owner start)]
        (fn [patch blocks opts]
          (let [{:keys [producer read-wall]} @#'stages/*frame*]
            (if (identical? producer (Thread/currentThread))
              (binding [*spans* (volatile! {})]
                (let [start (read-wall)
                      result (record :compute #(g patch blocks opts))
                      end (read-wall)]
                  (swap! rows conj (assoc @*spans* :compute-owner? (boolean owner) :start-ns start :end-ns end))
                  result))
              (g patch blocks opts))))))))
(defn dist [stage samples]
  (let [vals (keep stage samples)]
    (when (seq vals)
      (into {} (map-indexed (fn [i k] [k (bench/distribution (map #(if (< i 2) (/ (nth % i) 1e6) (nth % i)) vals))])
                            [:wall-ms :cpu-ms :bytes :calls])))))
(try
  (let [vars (mapv requiring-resolve names)
        cv (requiring-resolve 'afterglow.render.compute/frame-renderer)
        hooks (assoc (into {} (map #(vector % (instrument %))) vars) cv (instrument-compute cv))
        output (first *command-line-args*)
        report (with-redefs-fn hooks #(live/capture {:pixels 2048 :warmup 160 :slots 240 :producer-stages? true}))
        outer (into [] (mapcat (fn [{:keys [frame spans]}]
                                (map #(assoc % :slot (:slot frame)) (filter (comp #{:resolve-frame} :stage) spans))))
                    (:frame-stage-receipts report))
        samples (mapv (fn [inner outer]
                        (when-not (<= (:start-ns outer) (:start-ns inner) (:end-ns inner) (:end-ns outer))
                          (throw (ex-info "Compute call misses its scheduled parent" {:inner inner :outer outer})))
                        (assoc inner :slot (:slot outer))) @rows outer)
        stage-keys (into #{} (mapcat keys) (map #(dissoc % :compute-owner? :start-ns :end-ns :slot) samples))
        result (into {} (keep #(when-let [d (dist % samples)] [% d])) stage-keys)]
    (when-not (= (count @rows) (count samples) (count outer) (get-in report [:summary :completed-renders]))
      (throw (ex-info "Capture has different counts for compute calls, parent spans and completed renders"
                      {:calls (count @rows) :parents (count outer) :renders (get-in report [:summary :completed-renders])})))
    (spit output (pr-str {:substage-samples samples :substage-summary result :summary (:summary report) :options @options
                          :first-blocks @group-counts :first-coverage @first-covered
                          :frame-stage-receipts (:frame-stage-receipts report) :rig (:rig report) :source-revisions (:source-revisions report)}))
    (prn :options @options :first-blocks @group-counts :coverage @first-covered :samples (count samples)
         :owner (frequencies (map :compute-owner? samples)))
    (doseq [[stage distribution] (sort-by (comp - :p50 :cpu-ms second) result)]
      (prn stage (update-vals distribution #(select-keys % [:p50 :p95 :p99])))))
  (finally (shutdown-agents)))
