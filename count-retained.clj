(require '[tolglow.shared-fields-host-test] '[clojure.test :as t])
(in-ns 'tolglow.shared-fields-host-test)
(deftest eager-worker-review
  (let [evaluator reuse/evaluator
        map-work executor/map-work]
    (doseq [termination [:first-frame-release :stop]
            :let [previous-frame? false]]
      (testing (case termination
                 :first-frame-release "the launch's first frame misses its deadline"
                 :resumed-release "a paused frame previously used the program"
                 :stop "the show stops while the cancelled worker is still sampling")
        (let [clock (volatile! 0.0)
              started (CountDownLatch. 1)
              cancelled (CountDownLatch. 1)
              resume (CountDownLatch. 1)
              completed (CountDownLatch. 1)
              blocked-worker (atom nil)
              created (atom [])]
          (with-redefs [reuse/evaluator
                        (fn [declaration calculate]
                          (if (:shared-outputs? declaration)
                            (let [bound (evaluator declaration
                                                     (fn [inputs]
                                                       (when (compare-and-set! blocked-worker nil (Thread/currentThread))
                                                         (.countDown started)
                                                         (wait-through-cancellation! resume cancelled))
                                                       (calculate inputs)))]
                              (swap! created conj bound)
                              bound)
                            (evaluator declaration calculate)))
                        executor/map-work
                        (fn [pool work jobs]
                          (map-work pool (fn [job]
                                          (try (work job)
                                               (finally
                                                 (when (identical? @blocked-worker (Thread/currentThread))
                                                   (.countDown completed)))))
                                    jobs))]
            (let [runtime (show/create-runtime {:model (predictive-wave-model) :workspace-options nil
                                                :sink (bench/capture-sink) :workers 2 :worker-timeout-ms 2000
                                                :physical-now-ms #(deref clock)})
                  frame! (fn [time-ms command]
                           (vreset! clock (double time-ms))
                           (let [reply (show/submit! runtime :command command)]
                             (show/tick! runtime (double time-ms))
                             (let [ack (deref reply 5000 {:status :timeout})]
                               (is (= :accepted (:status ack)) (pr-str command))
                               ack)))
                  launch {:op :cue/launch :cue-id :wave-a}]
              (try
                (let [id (if previous-frame?
                           (do
                             (frame! 25 {:op :transport/set :transport {:playing? false}})
                             (let [id (:instance-id (frame! 50 launch))]
                               (is (empty? @created) "the paused program never sampled a keyframe")
                               (frame! 75 {:op :transport/set :transport {:playing? true}})
                               id))
                           (:instance-id (frame! 75 launch)))]
                  (is (.await started 2 TimeUnit/SECONDS))
                  (is (.await cancelled 2 TimeUnit/SECONDS))
                  (is (= ::executor/timeout (get-in @(:state runtime) [:status :error :details :type])))
                  (if (= :stop termination)
                    (show/stop! runtime)
                    (do
                      (frame! 100 {:op :instance/end :instance-id id})
                      (is (nil? (get-in @(:state runtime) [:status :error])))
                      (is (empty? (get-in @(:state runtime) [:model :instances])))))
                  (is (empty? @(:pure-bindings runtime)))
                  (is (= 1 (.getCount completed)) "the owner retired the program while the cancelled miss was blocked")
                  (.countDown resume)
                  (is (.await completed 5 TimeUnit/SECONDS))
                  (is (= 2 (count @created)))
                  (prn {:transition termination :created (count @created)
                        :in-owner (count @(:pure-bindings runtime))
                        :retained-after-worker (count (filter reuse/retains? @created))})
                  (is (not-any? reuse/retains? @created) "the late worker retains neither field")
                  (when (= :resumed-release termination)
                    (let [id (:instance-id (frame! 125 launch))]
                      (is (= (set @created) (set (show/retained-pure-bindings runtime))))
                      (frame! 150 {:op :instance/end :instance-id id})
                      (is (not-any? reuse/retains? @created)))))
                (finally
                  (.countDown resume)
                  (show/stop! runtime))))))))))

(let [counts (binding [clojure.test/*report-counters* (ref clojure.test/*initial-report-counters*)]
               (clojure.test/test-vars [#'eager-worker-review])
               @clojure.test/*report-counters*)]
  (prn counts)
  (shutdown-agents)
  (System/exit (if (clojure.test/successful? counts) 0 1)))
