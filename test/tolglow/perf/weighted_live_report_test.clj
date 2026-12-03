(ns tolglow.perf.weighted-live-report-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.perf.weighted-live.report :as report]))

(deftest saved-capture-joins-by-target-and-by-delivered-source
  (let [delivery (fn [slot frame-id source-time-ms source]
                   {:slot slot :frame-id frame-id :deadline-ms (* 25 slot) :source-time-ms source-time-ms
                    :source source :sink-at-ms (inc (* 25 slot))})
        capture {:first-slot 2 :last-slot 7 :period-ms 25
                 :renders [{:slot 1 :deadline-ms 25 :started-at-ms 0 :ready-at-ms 90}
                           {:slot 2 :deadline-ms 50 :started-at-ms 16 :ready-at-ms 48 :wake-lag-ms 1 :cost-ms 7}
                           {:slot 5 :deadline-ms 125 :started-at-ms 82 :ready-at-ms 153 :wake-lag-ms 2 :cost-ms 3}
                           {:slot 7 :deadline-ms 175 :started-at-ms 155 :ready-at-ms nil :cost-ms 100}]
                 :outputs [(delivery 2 3 50 :current) (delivery 3 3 50 :held) (delivery 4 3 50 :held)
                           (delivery 5 3 50 :held) (delivery 6 3 50 :held) (delivery 7 3 50 :held)]
                 :missed-wakes [{:slot 3 :deadline-ms 75 :start-at-ms 45 :started-at-ms 80}]
                 :window-resources {:process-cpu-ms 73 :collector-time-ms 9}
                 :native-material-timing {:frames [{:slot 2 :spans [{:stage :native-await :start-ns 5000
                                                                   :end-ns 5005000 :outcome :returned}]}]}}
        {:keys [source-counts slowest] :as analysis} (report/analyze capture 3)
        [slow fast] slowest
        printed (with-out-str (report/print-analysis analysis))]
    (is (= {:current 1 :held 5} source-counts))
    (is (= [[5 71] [2 32]] (mapv (juxt :slot :wall-ms) slowest)))
    (is (= [3] (mapv :frame-id (:target-outputs slow))))
    (is (empty? (:source-deliveries slow)))
    (is (= [2 3 4 5 6 7] (mapv :slot (:source-deliveries fast))))
    (is (= [{:slot 3 :deadline-ms 75 :started-at-ms 80 :wake-lag-ms 35}] (:missed-wakes analysis)))
    (is (every? #(empty? (:missed-wakes %)) slowest))
    (is (= [{:stage :native-await :wall-ms 5.0 :thread-cpu-ms nil :outcome :returned}] (:stages fast)))
    (is (re-find #"82\.000 ms to 153\.000 ms.*71\.000 ms wall elapsed" printed))
    (is (re-find #"Per-render GC pause overlap unknown" printed))
    (is (re-find #"Per-render stage wall times and thread CPU unknown" printed))
    (is (re-find #"Whole-window process CPU 73\.000 ms and JVM collector time 9\.000 ms" printed))))
