(let [[capture-source] *command-line-args*]
  (System/setProperty "showcase.capture.library-only" "true")
  (load-file capture-source))

(set! *warn-on-reflection* true)

(defn drain-tasks! [^ArrayList tasks]
  (loop [i 0]
    (if (< i (.size tasks))
      (do ((.get tasks i)) (recur (inc i)))
      (do (.clear tasks) i))))

(defn compile-spans []
  (merge
   (stage-hooks)
   {#'tolglow.show.programs/request!
    (hook :request-programs @#'tolglow.show.programs/request!)
    #'tolglow.show.programs/compile-result
    (hook :compile-program @#'tolglow.show.programs/compile-result)
    #'tolglow.show.programs/compile!
    (hook :get-program @#'tolglow.show.programs/compile!)}))

(defn compile-probe [prewarm?]
  (let [tasks (ArrayList.)
        faults (atom [])
        sink (update (bench/capture-sink) :send! #(hook :packet-encode %))
        runtime (show/create-runtime (cond-> {:model (showcase/model) :workspace-options nil :workers 1
                                              :worker-timeout-ms 10000 :sink sink :effect-log! #(swap! faults conj %)}
                                       prewarm? (assoc :background-compile #(.add tasks %))))]
    (try
      (let [player (showcase/play! runtime)
            cgroup-start (cgroup-cpu)
            gc-start (bench/gc-snapshot)
            off-tick-tasks (volatile! [])
            report
            (with-redefs-fn
              (compile-spans)
              (fn []
                (letfn [(drain [i]
                          (let [start (System/nanoTime)
                                cpu (owner-cpu)
                                tasks-run (drain-tasks! tasks)]
                            (when (pos? tasks-run)
                              (vswap! off-tick-tasks conj {:after-tick i :tasks tasks-run
                                                          :cpu-ns (- (owner-cpu) cpu) :wall-ns (- (System/nanoTime) start)}))))
                        (tick [i]
                          (let [owner (ArrayList.)
                                worker (ArrayList.)
                                worker-id (first (worker-ids))
                                owner-sched #(second (proc-numbers "/proc/thread-self/schedstat"))
                                sched-before (owner-sched)
                                worker-before (when worker-id (thread-cpu worker-id))
                                cpu-before (owner-cpu)
                                _ (vreset! active [owner worker])
                                start (System/nanoTime)
                                _ (show/tick! runtime (* 25.0 i))
                                end (System/nanoTime)
                                _ (vreset! active nil)
                                cpu-after (owner-cpu)
                                worker-after (when worker-id (thread-cpu worker-id))
                                sched-after (owner-sched)
                                state @(:state runtime)
                                model (model-receipt (:model state))]
                            (when (or (not= (inc i) (:frame-number model))
                                      (some (:status state) [:error :output-error :reactive-error]))
                              (throw (ex-info "Failed compiler probe frame" {:i i :status (:status state)})))
                            (drain i)
                            {:i i :start-ns start :end-ns end
                             :owner-cpu-ns (- cpu-after cpu-before)
                             :worker-cpu-ns (if worker-id (- worker-after worker-before) 0)
                             :owner-runqueue-ns (when (and sched-before sched-after) (- sched-after sched-before))
                             :owner-spans (vec owner) :worker-spans (vec worker)
                             :packets @(:latest sink) :model model}))]
                  (dotimes [i warmup] (tick i))
                  (record-jfr #(hash-map :rows (mapv tick (range warmup (+ warmup samples))))))))
            status (showcase/status player)]
        (when (or (some #(= :effect/failed (:type %)) @faults)
                  (seq (:missed status)) (seq (:outcomes status)) (seq (:rejected status)))
          (throw (ex-info "Timeline or effects failed in compiler probe" {:status status})))
        (-> report
            (assoc :mode (if prewarm? :prewarmed :inline)
                   :recorded-at (str (Instant/now))
                   :off-tick-compile-tasks @off-tick-tasks
                   :cgroup-start cgroup-start :cgroup-end (cgroup-cpu)
                   :gc-start gc-start :gc-end (bench/gc-snapshot)
                   :parity (digest-rows (:rows report))
                   :timeline (select-keys status [:timeline :beat :bar :accepted :pending]))
            (update :rows changes)))
      (finally
        (vreset! active nil)
        (show/stop! runtime)))))

(let [[_ first-mode destination] *command-line-args*
      modes (case first-mode
              "inline" [false true]
              "prewarmed" [true false])]
  (doseq [[i prewarm?] (map-indexed vector modes)]
    (let [result (compile-probe prewarm?)]
      (spit (str destination "/" (name (:mode result)) "-" i ".edn") (str (pr-str result) "\n"))))
  (shutdown-agents))
