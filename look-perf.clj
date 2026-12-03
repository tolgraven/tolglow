(require '[clojure.pprint :as pprint]
         '[tolglow.perf.mixed-rig :as mixed]
         '[tolglow.show :as show])
(import '[java.util.concurrent TimeUnit]
        '[java.util.concurrent.locks LockSupport])

(def opts {:dimmers 48 :pars 48 :movers 64 :layers 16})
(def corpus (mixed/corpus opts 2048))
(def period-ns 25000000)
(def frames 240)
(def warmup 96)

(defn ms [n] (/ n 1000000.0))

(defn stats [durations]
  (let [sorted (vec (sort durations))
        n (count sorted)
        percentile #(ms (nth sorted (min (dec n) (int (* n %)))))]
    (when (pos? n)
      {:n n :p50-ms (percentile 0.5) :p95-ms (percentile 0.95) :max-ms (ms (peek sorted))})))

(defn await-time [ns]
  (loop []
    (let [remaining (- ns (System/nanoTime))]
      (when (pos? remaining)
        (LockSupport/parkNanos remaining)
        (recur)))))

(defn run-sample [read?]
  (let [runtime (show/create-runtime {:model (assoc-in (:model corpus) [:settings :lighting-activity :enabled?] true) :recovery false :workspace-options nil
                                     :workers 2 :frame-rate 40 :sink {:send! (fn [_ _])}})
        reader-times (atom [])
        stop? (atom false)
        reader (Thread. (fn [] (loop [last-frame nil]
                                 (when-not @stop?
                                   (let [frame (get-in @(:state runtime) [:model :frame-number])]
                                     (if (not= frame last-frame)
                                       (let [before (System/nanoTime)
                                             look (show/look runtime)]
                                         (swap! reader-times conj (- (System/nanoTime) before))
                                         (recur (get look "frame")))
                                       (do (LockSupport/parkNanos 1000000)
                                           (recur last-frame)))))))
                        "look-profile-reader")]
    (try
      (doseq [i (range warmup)] (show/tick! runtime (* i 25.0)))
      (when read?
        ;; Prepare immutable patch metadata outside the recorded interval.
        (show/look runtime)
        (.setDaemon reader true)
        (.start reader))
      (let [origin (System/nanoTime)
            receipts (mapv (fn [i]
                             (let [target (+ origin (* i period-ns))]
                               (await-time target)
                               (let [before (System/nanoTime)
                                     _ (show/tick! runtime (* (+ i warmup) 25.0))
                                     finished (System/nanoTime)]
                                 {:cost (- finished before)
                                  :missed? (> finished (+ target period-ns))})))
                           (range frames))]
        (reset! stop? true)
        (.join reader 2000)
        (assert (not (.isAlive reader)))
        {:reader? read? :frame-owner (stats (mapv :cost receipts)) :reader (stats @reader-times)
         :deadline-ms (ms period-ns) :deadline-misses (count (filter :missed? receipts))
         :rendered-frame (get-in @(:state runtime) [:model :frame-number])})
      (finally (reset! stop? true) (show/stop! runtime)))))

;; Alternate the measurement order to make shared-host timing variance visible.
(pprint/pprint {:java (System/getProperty "java.runtime.version")
                :jvm (System/getProperty "java.vm.name")
                :counts (:counts corpus) :universes (:universes corpus)
                :cues (count (:definitions corpus))
                :workers 2 :warmup-frames-per-show warmup
                :runs (mapv run-sample [false true true false])
                :boundary "Scheduled virtual-clock owner ticks on the caller, one off-thread look read per new frame. In-memory sink. Excludes plan first compile, encoding, browser, and device IO."})
(shutdown-agents)
