(ns tolglow.perf.weighted-live-report-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.perf.weighted-live.report :as report])
  (:import [java.util Locale Locale$Category]))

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
                 :missed-wakes [{:slot 3 :deadline-ms 75 :start-at-ms 45 :started-at-ms 80}
                                {:slot 4 :deadline-ms 100 :start-at-ms 70 :started-at-ms 156}]
                 :window-resources {:process-cpu-ms 73 :collector-time-ms 9}
                 :native-material-timing {:frames [{:slot 2 :spans [{:stage :native-await :start-ns 5000
                                                                   :end-ns 5005000 :outcome :returned}]}]}}
        {:keys [source-counts slowest] :as analysis} (report/analyze capture 3)
        [slow fast] slowest
        previous-locale (Locale/getDefault Locale$Category/FORMAT)
        printed (try
                  (Locale/setDefault Locale$Category/FORMAT (Locale/forLanguageTag "sv-SE"))
                  (with-out-str (report/print-analysis analysis))
                  (finally (Locale/setDefault Locale$Category/FORMAT previous-locale)))
        unmatched (report/analyze (assoc capture :receipt-error {:message "Sink receipt did not match"}) 2)
        unmatched-printed (with-out-str (report/print-analysis unmatched))]
    (is (= {:current 1 :held 5} source-counts))
    (is (= [[5 71] [2 32]] (mapv (juxt :slot :wall-ms) slowest)))
    (is (= [3] (mapv :frame-id (:target-outputs slow))))
    (is (empty? (:source-deliveries slow)))
    (is (= [2 3 4 5 6 7] (mapv :slot (:source-deliveries fast))))
    (is (= [3 4] (mapv :slot (:missed-wakes analysis))))
    (is (= [{:slot 4 :deadline-ms 100 :started-at-ms 156 :wake-lag-ms 86}] (:missed-wakes slow)))
    (is (empty? (:missed-wakes fast)))
    (is (= [{:stage :native-await :wall-ms 5.0 :thread-cpu-ms nil :outcome :returned}] (:stages fast)))
    (is (nil? (:source-counts unmatched)))
    (is (every? (comp nil? :source-deliveries) (:slowest unmatched)))
    (is (re-find #"Publisher current/held counts unknown" unmatched-printed))
    (is (re-find #"Deliveries of this producer source — unknown" unmatched-printed))
    (is (re-find #"6 nominal slots \(0\.150 s\)" printed))
    (is (re-find #"82\.000 ms to 153\.000 ms.*71\.000 ms wall elapsed" printed))
    (is (re-find #"Per-render GC pause overlap unknown" printed))
    (is (re-find #"Per-render stage wall times and thread CPU unknown" printed))
    (is (re-find #"Whole-window process CPU 73\.000 ms and JVM collector time 9\.000 ms" printed))))
