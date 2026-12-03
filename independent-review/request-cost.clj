(require '[clojure.data.json :as json]
         '[tolglow.bench-show :as bench]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])
(import '[com.sun.management ThreadMXBean]
        '[java.lang.management ManagementFactory])

(defn measure [pixels movers]
  (let [model (-> (bench/corpus pixels movers) :model
                  (update-in [:rig :fixtures] #(mapv (fn [fixture] (dissoc fixture :groups)) %)))
        sends (atom 0)
        rt (show/create-runtime {:model model :workers 2 :workspace-options nil :recovery false
                                 :worker-timeout-ms 10000
                                 :sink {:send! (fn [_ _] (swap! sends inc))}})
        http (studio/handler rt)
        opts (fn [n] (mapv (fn [i] {:beats (/ i 4.0)}) (range 1 (inc n))))
        sample (fn [n] (http {:request-method :post :uri "/api/agent/observation/preview"
                              :headers {"host" "localhost" "content-type" "application/json"}
                              :body (java.io.StringReader. (json/write-str {:cue-id "gain" :params {:level 0.4} :offsets (opts n)}))}))
        ^ThreadMXBean counters (ManagementFactory/getThreadMXBean)
        caller (.threadId (Thread/currentThread))]
    (try
      (dotimes [i 2] (show/tick! rt (* 25 i)))
      (doseq [n [0 1 16] _ (range 3)] (sample n))
      (let [before @(:state rt)
            sent @sends
            results (mapv (fn [n]
                            (let [reads (vec (for [_ (range 8)]
                                               (let [a (.getThreadAllocatedBytes counters caller)
                                                     t (System/nanoTime)
                                                     result (sample n)
                                                     dt (/ (- (System/nanoTime) t) 1e6)
                                                     da (- (.getThreadAllocatedBytes counters caller) a)]
                                                 (assert (= 200 (:status result)))
                                                 (assert (= "ok" (get (json/read-str (:body result)) "status"))
                                                         (subs (:body result) 0 (min 200 (count (:body result)))))
                                                 {:ms dt :allocated da :body (count (:body result))})))]
                              {:ticks n :wall-ms (select-keys (bench/distribution (map :ms reads)) [:p50 :p95])
                               :allocated-bytes (select-keys (bench/distribution (map :allocated reads)) [:p50 :p95])
                               :encoded-bytes (:body (first reads))}))
                          [0 1 16])]
        (assert (identical? before @(:state rt)))
        (assert (= sent @sends))
        (prn {:pixels pixels :movers movers :results results}))
      (finally (show/stop! rt)))))

(measure 512 64)
(measure 2048 64)
(shutdown-agents)
