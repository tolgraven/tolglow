(ns tolglow.qa.sampler-count-probe
  (:require [clojure.test :as test]
            [tolglow.studio.query-stream :as query])
  (:import [java.util.concurrent ThreadPoolExecutor TimeUnit]))

(def timeout-ms 4000)

(defn wait-for [label pred]
  (let [end (+ (System/nanoTime) (* 1000000 timeout-ms))]
    (loop []
      (or (pred)
          (if (< (System/nanoTime) end)
            (do (Thread/sleep 3) (recur))
            (throw (ex-info "Timed out" {:waiting-for label})))))))

(defn pass! [store source leases]
  (let [entries (query/sample! store leases source)
        served (atom nil)]
    (query/serve-when-sampled!
      store entries [[:probe (vec (keys entries))]]
      (fn [_] (reset! served (into {} (map (fn [[q entry]] [q (query/result entry)])) entries))))
    @served))

(defn controlled-handoff! []
  (let [stuck-count (atom 0)
        release-stuck (promise)
        pad-entered (promise)
        release-pad (promise)
        old-worker (atom nil)
        old-result-published (promise)
        let-worker-return (promise)
        frame #(get-in % [:model :frame-number])
        wake! (fn []
                (let [worker (Thread/currentThread)]
                  (when (and (identical? @old-worker worker)
                             (compare-and-set! old-worker worker nil))
                    (deliver old-result-published true)
                    (deref let-worker-return timeout-ms nil))))
        store (query/create (constantly nil) wake!
                            {::stuck (fn [_] {:sample! (fn [committed]
                                                        (swap! stuck-count inc)
                                                        (deref release-stuck timeout-ms nil)
                                                        {:frame (frame committed)})})
                             ::pad (fn [_] {:sample-group ::pads
                                             :sample! (fn [committed]
                                                        (deliver pad-entered true)
                                                        (deref release-pad timeout-ms nil)
                                                        {:frame (frame committed)})})
                             ::timeline (fn [_] {:sample! (fn [committed]
                                                           (when (zero? (frame committed))
                                                             (reset! old-worker (Thread/currentThread)))
                                                           {:frame (frame committed)})})}
                            {:sample-wait-ms 100})
        ^ThreadPoolExecutor pool @(:sampler store)
        source (fn [n] {:model {:frame-number n}})
        stuck (mapv #(vector ::stuck %) (range 6))
        pad [::pad]
        timeline [::timeline]
        all (into #{pad timeline} stuck)
        leases (query/reconcile! store (source 0) all)
        choose #(select-keys leases %)]
    (try
      (let [blocked (pass! store (source 0) (choose stuck))]
        (assert (= {:late 4 :busy 2} (frequencies (map #(get-in blocked [% :stale :reason]) stuck))))
        (assert (= 4 @stuck-count)))
      (assert (= {:value {:frame 0}} (get (pass! store (source 0) (choose [timeline])) timeline)))
      (assert (deref old-result-published timeout-ms false))
      (query/sample! store (choose [pad]) (source 1))
      (assert (deref pad-entered timeout-ms false))
      (let [before (:threads (query/sampling-status store))
            next-timeline (get (pass! store (source 1) (choose [timeline])) timeline)
            held (wait-for :seventh-idle-worker
                           #(let [{:keys [live active] :as threads} (:threads (query/sampling-status store))]
                              (when (= [7 6] [live active]) threads)))]
        (assert (= {:value {:frame 1}} next-timeline))
        (assert (= {:active 6 :live 6 :max 8} before))
        (prn :controlled {:before before :after held :timeline next-timeline
                          :stuck @stuck-count :previous-result-published? (realized? old-result-published)
                          :peak (.getLargestPoolSize pool)})
        (flush))
      (deliver release-stuck true)
      (deliver release-pad true)
      (deliver let-worker-return true)
      (wait-for :idle-pool-exited #(zero? (.getPoolSize pool)))
      (let [threads (:threads (query/sampling-status store))]
        (assert (= {:active 0 :live 0 :max 8} threads))
        (assert (not (.isShutdown pool)))
        (prn :idle-expired {:threads threads :store-open? (not (.isShutdown pool))})
        (flush))
      (finally
        (deliver release-stuck true)
        (deliver release-pad true)
        (deliver let-worker-return true)
        (query/close! store false)
        (let [terminated? (.awaitTermination pool 2 TimeUnit/SECONDS)]
          (prn :closed {:terminated? terminated? :threads (.getPoolSize pool)})
          (assert terminated?))
        (flush)))))

(defn summary [tests]
  (let [results (ref test/*initial-report-counters*)]
    (binding [test/*report-counters* results]
      (test/test-vars tests)
      @results)))

(defn repeated-hosted-case! [ns-sym iterations]
  (let [target (ns-resolve ns-sym 'grouped-and-capped-surfaces-leave-the-pool-to-the-others)
        original query/sampling-status
        seen (atom [])
        latest (volatile! nil)]
    (with-redefs [query/sampling-status
                  (fn [store]
                    (let [status (original store)]
                      (vreset! latest store)
                      (swap! seen conj (:threads status))
                      status))]
      (let [results (mapv (fn [_]
                            (let [result (summary [target])
                                  ^ThreadPoolExecutor pool @(:sampler @latest)]
                              (assert (.awaitTermination pool 2 TimeUnit/SECONDS))
                              result))
                          (range iterations))]
        (let [counter (apply merge-with + results)]
          (prn :candidate {:runs iterations :counter counter
                           :sampled-threads (frequencies @seen)})
          (assert (zero? (+ (:fail counter) (:error counter)))))
        (flush)))))

(prn :jdk (System/getProperty "java.version") :clojure (clojure-version))
(controlled-handoff!)
(require 'tolglow.studio.state-stream-test)
(let [ns-sym 'tolglow.studio.state-stream-test
      neighbors '[a-blocked-sampler-delays-only-the-clients-that-lease-its-query
                  blocked-samplers-hold-a-bounded-number-of-threads
                  a-refused-sample-start-never-loses-a-retirement
                  a-waiting-client-is-served-when-its-own-samples-finish
                  a-throwing-finish-never-wedges-a-sample-group
                  a-queued-grouped-sample-is-not-taken-after-its-lease-retires
                  shutdown-waits-for-a-retirement-already-claimed-by-a-socket]]
  (repeated-hosted-case! ns-sym 48)
  (let [result (summary (mapv #(ns-resolve ns-sym %) neighbors))]
    (prn :neighbor-tests result)
    (assert (zero? (+ (:fail result) (:error result)))))
  (let [target (ns-resolve ns-sym 'grouped-and-capped-surfaces-leave-the-pool-to-the-others)
        surface-limit (ns-resolve 'tolglow.studio.query-stream 'surface-threads)
        pool-limit (ns-resolve 'tolglow.studio.query-stream 'sampler-threads)
        submit-var (ns-resolve 'tolglow.studio.query-stream 'submit-sample!)
        submit @submit-var]
    (doseq [[label replacement]
            [[:five-threads-per-surface {surface-limit 5}]
             [:nine-threads-in-pool {pool-limit 9}]
             [:ignore-pad-group {submit-var (fn [store lease task]
                                              (submit store (dissoc lease :sample-group) task))}]]]
      (prn :intentional-policy-increase label)
      (let [result (with-redefs-fn replacement #(summary [target]))]
        (prn :mutation-result label result)
        (assert (pos? (:fail result)))))))
(shutdown-agents)
