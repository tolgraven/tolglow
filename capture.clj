(require '[clojure.data.json :as json]
         '[tolglow.studio.query-stream :as query-stream])
(import '(java.util.concurrent ExecutorService Executors SynchronousQueue ThreadPoolExecutor TimeUnit))

(def bound-ms 10000)

(defn wait-until [pred]
  (let [deadline (+ (System/nanoTime) (.toNanos TimeUnit/MILLISECONDS bound-ms))]
    (loop []
      (when-not (pred)
        (assert (< (System/nanoTime) deadline))
        (Thread/sleep 1)
        (recur)))))

(defn probe [pool-name]
  (let [query [::surface]
        state {:model {:frame-number 0}}
        closes (atom 0)
        detaches (atom 0)
        entered-close (promise)
        leave-close (promise)
        release-pool (promise)
        start-retire (promise)
        sampler-ran (atom 0)
        store (query-stream/create (constantly nil) (fn [])
                                   {::surface (fn [_]
                                                {:sample! (fn [source] (swap! sampler-ran inc) source)
                                                 :observe! (fn [_] #(swap! detaches inc))
                                                 :close! (fn []
                                                           (swap! closes inc)
                                                           (deliver entered-close true)
                                                           (assert (deref leave-close bound-ms false)))})})
        leases (query-stream/reconcile! store state #{query})
        retirement (future
                     (assert (deref start-retire bound-ms false))
                     (query-stream/release-unused-leases! store (constantly #{}) [query])
                     true)
        ^ExecutorService pool (if (= pool-name "full")
                                (doto (ThreadPoolExecutor. 0 1 1 TimeUnit/SECONDS (SynchronousQueue.))
                                  (.execute ^Runnable #(deref release-pool bound-ms nil)))
                                (doto (Executors/newSingleThreadExecutor) (.shutdown)))
        rejecting-store (assoc store :sampler (reify clojure.lang.IDeref
                                                (deref [_]
                                                  (deliver start-retire true)
                                                  (wait-until #(contains? (query-stream/retiring-queries store) query))
                                                  pool)))
        snapshot (fn [phase]
                   (let [retiring (query-stream/retiring-queries store)
                         {:keys [closing totals]} (query-stream/sampling-status store)]
                     {:pool pool-name :phase phase :close-calls @closes :detach-calls @detaches
                      :retiring (count retiring) :closing (count closing)
                      :rejected-starts (:busy totals) :samples-run @sampler-ran
                      :old-wait-ready (= 1 @closes)
                      :old-empty-assertion (empty? retiring)
                      :fixed-wait-ready (true? (deref retirement 0 false))}))]
    (try
      (let [entry (get (query-stream/sample! rejecting-store leases {:model {:frame-number 1}}) query)]
        (assert (nil? (:flight entry)))
        (assert (deref entered-close bound-ms false))
        (let [held (snapshot "close-held")]
          (assert (= [1 1 1 0 1 0 true false false]
                     (mapv held [:close-calls :detach-calls :retiring :closing :rejected-starts :samples-run
                                 :old-wait-ready :old-empty-assertion :fixed-wait-ready])))
          (deliver leave-close true)
          (assert (true? (deref retirement bound-ms false)))
          (let [done (snapshot "task-returned")]
            (assert (= [1 1 0 0 1 0 true true true]
                       (mapv done [:close-calls :detach-calls :retiring :closing :rejected-starts :samples-run
                                   :old-wait-ready :old-empty-assertion :fixed-wait-ready])))
            [held done])))
      (finally
        (deliver start-retire false)
        (deliver leave-close true)
        (deliver release-pool true)
        (.shutdown pool)
        (query-stream/close! store false)))))

(let [[revision runtime-blob afterglow-revision destination] *command-line-args*
      result {:java (System/getProperty "java.version") :tolglow revision :runtime-blob runtime-blob
              :afterglow afterglow-revision
              :rows (into [] (mapcat probe) ["closed" "full"])}]
  (spit destination (str (json/write-str result) "\n"))
  (println (pr-str result)))

(shutdown-agents)
