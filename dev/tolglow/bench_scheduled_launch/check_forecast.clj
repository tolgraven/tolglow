(ns tolglow.bench-scheduled-launch.check-forecast
  "Verify the production forecast against the launch benchmark's fixture and measured calibration."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [tolglow.bench-scheduled-launch :as fixture]
            [tolglow.bench-show :as bench]
            [tolglow.show :as show])
  (:import [com.sun.management ThreadMXBean]
           [java.lang.management ManagementFactory]
           [java.time Instant]))

(defn- at! [runtime time-ms tool]
  (let [submit! show/submit!]
    (with-redefs [show/submit! (fn [rt type payload & [authority]]
                                (let [receipt (submit! rt type payload authority)]
                                  (show/tick! rt time-ms)
                                  receipt))]
      (tool))))

(defn- input-lines [cues]
  (mapv (fn [due-beat start n]
          (#'fixture/events-for (subvec cues start (+ start n)) due-beat))
        [1125 1126] [0 32] [5 13]))

(defn- lights [capture]
  (into {} (map (fn [[universe buffer]] [universe (vec buffer)])) (:universes @capture)))

(defn- expected-lines [unit-cost lines]
  (mapv (fn [[due-beat count]]
          {:due-beat (double due-beat) :launch-count count :unestimated-event-count 0
           :estimated-cost (* count (:value unit-cost))})
        lines))

(defn- verify-lines! [projection unit-cost lines]
  (assert (= (expected-lines unit-cost lines) (:beats projection)) projection)
  (assert (= unit-cost (:unit-cost projection)) projection)
  (select-keys projection [:revision :epoch :beats]))

(defn- time-query! [^ThreadMXBean threads query!]
  (let [cpu (.getCurrentThreadCpuTime threads)
        start (System/nanoTime)
        result (query!)
        wall-ns (- (System/nanoTime) start)
        cpu-ns (- (.getCurrentThreadCpuTime threads) cpu)]
    {:result result :wall-ns wall-ns :cpu-ns cpu-ns}))

(defn- verify!
  [forecast unit-cost product-revision]
  (let [{:keys [model cues]} (#'fixture/register-cues (bench/corpus 2048 64))
        {:keys [runtime capture]} (#'fixture/host model)
        lines (input-lines cues)
        events (vec (mapcat identity lines))
        post-time (#'fixture/ms-at 1124)
        ^ThreadMXBean threads (ManagementFactory/getThreadMXBean)]
    (try
      (.setThreadCpuTimeEnabled threads true)
      (let [receipt (#'fixture/tool-at! runtime post-time events "measured-forecast-verification")
            _ (assert (= :accepted (:status receipt)) receipt)
            _ (assert (= (mapv :id events) (:event-ids receipt)) receipt)
            state-before @(:state runtime)
            schedule-before (show/schedule runtime)
            frame-before @capture
            capture-bytes (lights capture)
            query! #(forecast runtime unit-cost)
            initial (query!)
            initial-lines (verify-lines! initial unit-cost [[1125 5] [1126 13]])
            _ (assert (= (select-keys (:model state-before) [:revision :epoch])
                         (select-keys initial [:revision :epoch])))
            _ (dotimes [_ 100] (assert (= initial (query!))))
            load-before (#'fixture/load-average)
            samples (mapv (fn [_] (time-query! threads query!)) (range 300))
            load-after (#'fixture/load-average)
            _ (assert (every? #(= initial (:result %)) samples))
            _ (assert (= schedule-before (show/schedule runtime)))
            _ (assert (identical? state-before @(:state runtime)))
            _ (assert (identical? frame-before @capture))
            _ (assert (= capture-bytes (lights capture)))
            move-id (get-in lines [0 0 :id])
            cancel-id (get-in lines [1 0 :id])
            move (show/submit! runtime {:op :schedule/move :event-id move-id :at {:beat 1127}
                                        :source {:adapter :repl :session-id "forecast-check-repl"}})
            _ (show/tick! runtime (+ post-time 25))
            _ (assert (= :accepted (:status (deref move 1000 nil))) @move)
            moved (verify-lines! (query!) unit-cost [[1125 4] [1126 13] [1127 1]])
            cancel (at! runtime (+ post-time 50)
                        #(show/dispatch-tool! runtime "cancel_scheduled" {:event-ids [cancel-id]}
                                              (assoc @#'fixture/owner-source :command-id "forecast-check-cancel")))
            _ (assert (= :accepted (:status cancel)) cancel)
            _ (assert (= [cancel-id] (:event-ids cancel)) cancel)
            cancelled (verify-lines! (query!) unit-cost [[1125 4] [1126 12] [1127 1]])]
        {:recorded-at (str (Instant/now))
         :product-revision product-revision
         :unit-cost unit-cost
         :checks {:schedule-post {:status (:status receipt) :due-beats (:due-beats receipt)}
                  :initial initial-lines :moved {:event-id move-id :forecast moved}
                  :cancelled {:event-id cancel-id :forecast cancelled}
                  :reads-preserved [:committed-model :schedule :last-capture-identity :last-capture-bytes]}
         :query {:warmup 100 :samples 300 :unit :microseconds
                 :wall (bench/distribution (map #(/ (:wall-ns %) 1e3) samples))
                 :caller-cpu (bench/distribution (map #(/ (:cpu-ns %) 1e3) samples))
                 :machine (#'fixture/machine) :system-load-average [load-before load-after]}
         :raw-query-ns {:columns [:wall :caller-cpu] :samples (mapv (juxt :wall-ns :cpu-ns) samples)}})
      (finally (show/stop! runtime)))))

(defn -main [calibration-file product-revision output]
  (let [calibration (edn/read-string (slurp calibration-file))
        forecast (requiring-resolve 'tolglow.show/launch-forecast)
        _ (assert forecast "Run this check with the production forecast on the classpath")
        receipt (verify! forecast (:unit-cost calibration) product-revision)]
    (with-open [writer (io/writer output)]
      (pprint/pprint receipt writer))))
