(ns tolglow.perf.weighted-live-report-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.perf.weighted-live.gc-pauses :as gc]
            [tolglow.perf.weighted-live.report :as report])
  (:import [java.io IOException]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]
           [java.util Locale Locale$Category]))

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
                 :frame-stage-receipts [{:frame {:slot 2} :spans [{:stage :resolve-frame :thread-id 13
                                                                  :start-ns 1000 :end-ns 10001000
                                                                  :thread-cpu-ns 8000000 :outcome :returned}]}]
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
    (is (= [{:stage :resolve-frame :thread-id 13 :wall-ms 10.0 :thread-cpu-ms 8.0 :outcome :returned}
            {:stage :native-await :wall-ms 5.0 :thread-cpu-ms nil :outcome :returned}] (:stages fast)))
    (is (nil? (:source-counts unmatched)))
    (is (every? (comp nil? :source-deliveries) (:slowest unmatched)))
    (is (re-find #"Publisher current/held counts unknown" unmatched-printed))
    (is (re-find #"Deliveries of this producer source — unknown" unmatched-printed))
    (is (re-find #"6 nominal slots \(0\.150 s\)" printed))
    (is (re-find #"82\.000 ms to 153\.000 ms.*71\.000 ms wall elapsed" printed))
    (is (re-find #"Per-render GC pause overlap unknown" printed))
    (is (re-find #"Per-render stage wall times and thread CPU unknown" printed))
    (is (re-find #"Whole-window process CPU 73\.000 ms and JVM collector time 9\.000 ms" printed))))

(deftest saved-capture-bounds-and-unions-recorded-pauses
  (let [capture {:first-slot 1 :last-slot 3 :period-ms 25 :outputs []
                 :renders [{:slot 1 :started-at-ms 5 :ready-at-ms 17}
                           {:slot 2 :started-at-ms 25 :ready-at-ms 29}
                           {:slot 3 :started-at-ms 40 :ready-at-ms 41}]
                 :gc-pauses {:status :aligned :event-type "jdk.GCPhasePause"
                             :clock {:coverage-ns [0 40000000] :offset-ns [1000000 2000000]}
                             :pauses [{:start-ns 4000000 :end-ns 8000000}
                                      {:start-ns 7000000 :end-ns 10000000}
                                      {:start-ns 15250000 :end-ns 19000000}]}}
        {:keys [slowest] :as analysis} (report/analyze capture 3)
        unavailable (report/analyze (assoc capture :gc-pauses {:status :unavailable :reason :recording-data-loss}) 3)]
    (is (= [{:lower-ms 5.0 :upper-ms 7.75 :possible-pauses 3}
            {:lower-ms 0.0 :upper-ms 0.0 :possible-pauses 0}
            nil] (mapv :gc-overlap slowest)))
    (is (every? (comp nil? :gc-overlap) (:slowest unavailable)))
    (is (re-find #"\[5\.000 ms, 7\.750 ms\] from 3 possible JFR pause" (with-out-str (report/print-analysis analysis))))
    (is (re-find #"unknown \(outside-recording-coverage\)" (with-out-str (report/print-analysis analysis))))
    (is (re-find #"unknown \(recording-data-loss\)" (with-out-str (report/print-analysis unavailable))))))

(deftest clock-alignment-refuses-disjoint-brackets-and-data-loss
  (let [at #(java.time.Instant/ofEpochSecond 0 %)
        brackets [{:at (at 0) :before-ns 100 :after-ns 200}
                  {:at (at 1000) :before-ns 1300 :after-ns 1400}]
        align #'tolglow.perf.weighted-live.gc-pauses/align]
    (is (= :clock-alignment (:reason (align {:anchors brackets}))))
    (is (= :missing-clock-anchors (:reason (align {:anchors (take 1 brackets)}))))
    (is (= :recording-data-loss (:reason (align {:anchors brackets :data-loss? true}))))))

(deftest recorder-setup-failure-cleans-the-temp-file-before-running-the-capture
  (let [path (Files/createTempFile "test-weighted-gc" ".jfr" (make-array FileAttribute 0))
        calls (atom 0)
        no-links (make-array LinkOption 0)]
    (try
      (let [capture (fn []
                      (swap! calls inc)
                      (is (not (Files/exists path no-links)))
                      {:renders [:original]})
            reported (with-redefs-fn {#'gc/unavailable-reason (constantly nil)
                                      #'gc/temporary-path (constantly path)
                                      #'gc/anchor-factory #(throw (IOException. "Injected factory failure"))}
                       #(gc/observe (constantly 0) capture))]
        (is (= 1 @calls))
        (is (= {:renders [:original] :gc-pauses {:status :unavailable :reason :recording-setup-failed}} reported)))
      (finally (Files/deleteIfExists path)))))

(deftest recorder-finalization-or-cleanup-failure-preserves-the-capture
  (let [path (Files/createTempFile "test-weighted-gc" ".jfr" (make-array FileAttribute 0))
        calls (atom 0)
        no-links (make-array LinkOption 0)
        captured {:renders [:original]}
        failure (IOException. "Injected recorder failure")
        producer-failure (ex-info "Injected producer failure" {})
        capture (fn [] (swap! calls inc) captured)
        open (fn [owned _] (vswap! owned assoc :path path))]
    (try
      (with-redefs-fn {#'gc/unavailable-reason (constantly nil)
                      #'gc/open-recording! open
                      #'gc/finish-recording! (fn [& _] (throw failure))}
        (fn []
          (is (= (assoc captured :gc-pauses {:status :unavailable :reason :recording-finalization-failed})
                 (gc/observe (constantly 0) capture)))
          (is (= 1 @calls))
          (is (not (Files/exists path no-links)))))
      (with-redefs-fn {#'gc/unavailable-reason (constantly nil)
                      #'gc/open-recording! open
                      #'gc/finish-recording! (constantly {:status :aligned})
                      #'gc/delete-file! (fn [_] (throw failure))}
        (fn []
          (is (= (assoc captured :gc-pauses {:status :unavailable :reason :recording-cleanup-failed})
                 (gc/observe (constantly 0) capture)))
          (let [thrown (try
                         (gc/observe (constantly 0) (fn [] (swap! calls inc) (throw producer-failure)))
                         (catch Exception error error))]
            (is (identical? producer-failure thrown))
            (is (= 3 @calls)))))
      (finally (Files/deleteIfExists path)))))
