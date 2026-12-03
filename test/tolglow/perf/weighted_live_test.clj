(ns tolglow.perf.weighted-live-test
  (:require [afterglow.render.chain :as chain]
            [afterglow.render.compute :as compute]
            [afterglow.render.fields :as fields]
            [afterglow.render.frame :as frame]
            [afterglow.render.ir :as ir]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [tolglow.perf.native-timing :as native-timing]
            [tolglow.perf.weighted-live :as live]
            [tolglow.perf.weighted-live.producer-stages :as stages]
            [tolglow.perf.weighted-live.transport :as transport]
            [tolglow.show :as show])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent Callable CancellationException ExecutionException Future FutureTask TimeUnit TimeoutException]))

(deftest a-delayed-render-never-builds-a-queue-of-move-batches
  (let [issued (atom []) send (fn [] (let [r (vec (repeatedly 4 promise))] (swap! issued conj r) r))
        start {:pending [] :accepted 0 :rejected 0 :batches 0 :coalesced-ticks 0 :max-batch-size 0}
        one (live/advance-controls start send)]
    (doseq [p (take 3 (:pending one))] (deliver p {:status :accepted}))
    (let [held (nth (iterate #(live/advance-controls % send) one) 20)]
      (is (= 1 (count @issued)))
      (is (= 20 (:coalesced-ticks held)))
      (deliver (last (:pending one)) {:status :rejected})
      (is (= {:batches 2 :accepted 3 :rejected 1 :max-batch-size 4}
             (select-keys (live/advance-controls held send) [:batches :accepted :rejected :max-batch-size]))))))

(deftest artdmx-witnesses-use-relative-channel-offsets-and-signed-wire-bytes
  (let [rows (atom []) sink (transport/sink 128 (constantly 10.0) rows)
        pixel (byte-array 512) mover (byte-array 512)
        write! (fn [id] ((:send! sink) {1 pixel 2 mover} id))]
    (write! 1)
    (aset-byte pixel 511 (unchecked-byte 190))
    (aset-byte mover 5 (unchecked-byte 255))
    (aset-byte mover 6 (unchecked-byte 164))
    (write! 2)
    (let [[before after] @rows]
      (is (nil? (:lit-pixel before)))
      (is (= {:universe 1 :channel 512 :byte 190} (:lit-pixel after)))
      (is (= [255 164 0 0] (get-in after [:aim :first-head-bytes])))
      (is (not= (get-in before [:aim :crc32]) (get-in after [:aim :crc32]))))))

(deftest repeated-older-current-and-late-datagrams-have-distinct-outcomes
  (let [out (fn [slot id source]
              {:slot slot :deadline-ms (* 25 slot) :started-at-ms (* 25 slot) :finished-at-ms (+ 30 (* 25 slot)) :frame-id id :source-time-ms source
               :sent-at-ms (* 25 slot) :sent-by-ms (+ 24 (* 25 slot))})
        outputs [(out 1 0 nil) (out 2 3 50) (out 3 3 50)
                 {:slot 4 :deadline-ms 100 :started-at-ms 100 :finished-at-ms 101 :expired-before-send? true}
                 (out 5 4 100) (assoc (out 6 5 150) :sent-by-ms 178)]
        wire (mapv (fn [id t] {:id id :at-ms t}) [0 3 3 4 5] [25.5 52 76 126 177])
        joined (live/measured-outputs outputs wire)]
    (is (= [:idle :current :held nil :older :late-delivery] (mapv :source joined)))
    (is (= [nil 26.5 24 nil 50 51] (mapv :sink-gap-ms joined)))
    (is (nil? (:transport (nth joined 3))))
    (is (= 1 (:late-sink-entries (live/summarize [] joined 1 6))))))

(deftest a-lit-and-moving-partial-show-cannot-pass-universe-coverage
  (let [rows (atom []) t (atom 24.0) sink (transport/sink 256 #(swap! t + 0.1) rows)
        pixel (byte-array 512) movers (byte-array 512) last-universe (byte-array 256)
        packets {1 pixel 3 movers 4 last-universe}
        send! (:send! sink)]
    (aset-byte pixel 1 (unchecked-byte 192))
    (send! {} 0)
    (send! packets 1)
    (aset-byte movers 5 (unchecked-byte 128))
    (send! packets 2)
    (let [[idle a b] @rows]
      (is (nil? (:incomplete-universes idle)))
      (is (= [2] (get-in a [:incomplete-universes :missing])))
      (is (seq (:lit-pixel a)))
      (is (not= (:aim a) (:aim b)))
      (let [pack (fn [slot delivery]
                   {:slot slot :deadline-ms (* 25 slot) :started-at-ms (* 25 slot)
                    :finished-at-ms (* 25 slot) :frame-id (:id delivery) :source :current
                    :sink-at-ms (* 25 slot) :transport delivery})
            ready (fn [i]
                    {:slot i :deadline-ms (* 25 i) :ready-at-ms (* 25 i) :cost-ms 1
                     :volume-positions (vec (repeat 4 [0 i 0]))})
            summary (live/summarize (map ready [1 2]) [(pack 1 a) (pack 2 b)] 1 2)]
        (is (= [2 2 2 2] (:distinct-volume-poses summary)))
        (is (= 2 (:distinct-delivered-aim-states summary) (:incomplete-packets summary)))
        (is (false? (:show-output-exercised? summary)))))
    (send! (assoc packets 2 (byte-array 32) 5 (byte-array 4)) 3)
    (is (= [5] (get-in (last @rows) [:incomplete-universes :unexpected])))
    (is (= {:minimum 512 :actual 32} (get-in (last @rows) [:incomplete-universes :short-payloads 2])))
    (send! (assoc packets 2 (byte-array 512)) 4)
    (is (nil? (:incomplete-universes (last @rows))))))

(deftest an-unqualified-capture-is-saved-before-the-command-fails
  (let [file (Files/createTempFile "weighted-capture" ".edn" (make-array FileAttribute 0))
        report {:summary {:show-output-exercised? false :incomplete-packets 1}}]
    (try
      (with-redefs [live/capture (constantly report)]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"complete lit and moving output"
                             (live/-main (str file))))
        (is (= report (edn/read-string (slurp (.toFile file))))))
      (finally (Files/deleteIfExists file)))))

(deftest failed-receipt-matching-saves-the-unmatched-observations
  (let [file (Files/createTempFile "weighted-receipts" ".edn" (make-array FileAttribute 0))
        output {:slot 2 :frame-id 3 :sent-at-ms 50 :sent-by-ms 52}
        wire-row {:id 3 :at-ms 51}
        observations {:renders [{:slot 2 :ready-at-ms 49}]
                      :outputs [output] :missed-wakes [{:slot 1}]
                      :first-slot 1 :last-slot 2}
        cases [[[] "Sink receipt does not match its admission" {:output output :sink nil}]
               [[(assoc wire-row :id 7)] "Sink receipt does not match its admission"
                {:output output :sink (assoc wire-row :id 7)}]
               [[wire-row wire-row] "Unexpected capture-sink call" {:entry wire-row}]]]
    (try
      (doseq [[wire message data] cases]
        (with-redefs [live/capture (fn [_] (live/with-measured-outputs observations wire))]
          (let [failure (try (live/-main (str file))
                             (catch clojure.lang.ExceptionInfo e e))
                error {:message message :data data}]
            (is (= message (ex-message failure)))
            (is (= {:report (str file) :receipt-error error} (ex-data failure)))
            (is (= (assoc observations :wire wire :receipt-error error
                                       :summary {:show-output-exercised? false})
                   (edn/read-string (slurp (.toFile file))))))))
      (finally (Files/deleteIfExists file)))))

(defn- submit-fixture!
  ([dispatch group env] (submit-fixture! dispatch group env :expanded))
  ([dispatch group env layout] (dispatch group env layout)))

(defn- fixture-task [f]
  (FutureTask. ^Callable (reify Callable (call [_] (f)))))

(defn- thrown-by [f]
  (try (f) nil (catch Throwable error error)))

(defn- nested-in? [outer inner]
  (<= (:start-ns outer) (:start-ns inner) (:end-ns inner) (:end-ns outer)))

(deftest producer-stages-belong-to-the-measured-sink-slot-and-calling-thread
  (let [sink (Object.) worker-sink (Object.)
        window {:sink sink :first-slot 2 :last-slot 3}
        ticks (atom 0)
        patch (frame/compile-patch [{:id :pixel :universe 1 :address 1 :channels {:dimmer 1}}])
        fail (IllegalStateException. "producer failed")
        render-slot! (fn [_ {:keys [render]}] (render))
        original-factory compute/frame-renderer
        report
        (with-redefs [show/render-slot! render-slot!]
          (stages/observe window #(swap! ticks inc)
            (fn []
              (let [render (compute/frame-renderer nil (System/nanoTime))
                    resolve! #(vec (get-in (render patch [] {}) [:universes 1]))
                    submit! (fn [selected-sink slot f] (show/render-slot! {:sink selected-sink} {:slot slot :render f}))]
                (submit! sink 1 resolve!)
                (submit! worker-sink 2 resolve!)
                {:output (submit! sink 2
                           #(let [worker (fixture-task (bound-fn [] (resolve!)))]
                              (doto (Thread. worker) (.start))
                              (is (= (resolve!) (.get worker 2 TimeUnit/SECONDS)))
                              :rendered))
                 :failure (thrown-by #(submit! sink 3 (fn [] (throw fail))))}))))
        [completed failed] (:frame-stage-receipts report)
        [resolve-span producer-span] (:spans completed)]
    (is (= :rendered (:output report)))
    (is (identical? fail (:failure report)))
    (is (identical? original-factory compute/frame-renderer))
    (is (= [2 3] (mapv #(get-in % [:frame :slot]) (:frame-stage-receipts report))))
    (is (= [:resolve-frame :producer] (mapv :stage (:spans completed))))
    (is (nested-in? producer-span resolve-span))
    (is (= (.getId (Thread/currentThread)) (:thread-id producer-span) (:thread-id resolve-span)))
    (is (= [[:producer :threw]] (mapv (juxt :stage :outcome) (:spans failed))))))

(deftest unavailable-producer-cpu-keeps-wall-and-does-not-mask-a-producer-error
  (let [sink (Object.) window {:sink sink :first-slot 1 :last-slot 1}
        original-factory compute/frame-renderer
        error (IllegalStateException. "producer failed")
        render! (fn [_ ticket] ((:step ticket)))
        run! (fn [step]
               (stages/observe window (constantly 10)
                 #(do (show/render-slot! {:sink sink} {:slot 1 :step step}) {})))]
    (with-redefs-fn {#'show/render-slot! render!
                     #'stages/with-cpu-clock (fn [capture!] (capture! (constantly -1)))}
      (fn []
        (let [span (-> (run! (constantly nil)) :frame-stage-receipts first :spans first)]
          (is (= {:stage :producer :start-ns 10 :end-ns 10 :outcome :returned}
                 (dissoc span :thread-id)))
          (is (identical? error (thrown-by #(run! (fn [] (throw error))))))
          (is (identical? original-factory compute/frame-renderer))
          (is (identical? render! show/render-slot!)))))))

(deftest selected-slot-measures-native-submit-and-both-future-overloads-once
  (let [sink (Object.)
        foreign-sink (Object.)
        value (Object.)
        marker (IllegalStateException. "worker error")
        success (doto (fixture-task (constantly value)) (.run))
        pending (fixture-task #(throw (AssertionError. "cancelled task ran")))
        failed (doto (fixture-task #(throw marker)) (.run))
        spawned (atom [])
        dispatch (fn [job env layout]
                   (swap! spawned conj [job env layout])
                   job)
        original submit-fixture!
        base {:capture :preserved}
        report
        (with-redefs [show/render-slot! (fn [runtime _] ((:step runtime)))]
          (native-timing/observe {:sink sink :first-slot 2 :last-slot 3 :submit-var #'submit-fixture!}
            (fn []
              (let [untraced (fn [] (is (identical? success (submit-fixture! dispatch success {}))))
                    traced (fields/frame-evaluator
                            (fn [_ _]
                              (let [^Future ok (submit-fixture! dispatch success {:beat 1})
                                    ^Future slow (submit-fixture! dispatch pending {} :fixture-frame)
                                    ^Future bad (submit-fixture! dispatch failed {} :fixture-frame)]
                                (is (.isDone ok))
                                (is (identical? value (.get ok)))
                                (is (identical? value (.get ok 0 TimeUnit/NANOSECONDS)))
                                (is (instance? TimeoutException (thrown-by #(.get slow 0 TimeUnit/NANOSECONDS))))
                                (is (false? (.isDone slow)))
                                (is (.cancel slow false))
                                (is (.isCancelled slow))
                                (is (.isDone slow))
                                (is (instance? CancellationException (thrown-by #(.get slow))))
                                (let [error (thrown-by #(.get bad 0 TimeUnit/NANOSECONDS))]
                                  (is (instance? ExecutionException error))
                                  (is (identical? marker (ex-cause error))))
                                {:count 1 :outputs {:dimmer {:type :scalar :components 1 :values (double-array [0.5])}}})))
                    blocks [{:kind :batch :batch {:target-ids [:pixel] :field-request {:group :fixture :env {}}}}]]
                (show/render-slot! {:sink sink :step untraced} {:slot 1})
                (show/render-slot! {:sink foreign-sink :step untraced} {:slot 2})
                (show/render-slot! {:sink sink :step #(traced blocks)} {:slot 3})
                (show/render-slot! {:sink sink :step untraced} {:slot 4})
                base))))
        [{:keys [slot spans]}] (get-in report [:native-material-timing :frames])
        by-stage (group-by :stage spans)
        [material] (:deferred-materials by-stage)
        [host] (:render-slot by-stage)]
    (is (identical? original submit-fixture!))
    (is (= base (dissoc report :native-material-timing)))
    (is (= :monotonic-nanos (get-in report [:native-material-timing :clock])))
    (is (= [3] (mapv :slot (get-in report [:native-material-timing :frames]))))
    (is (= 3 slot))
    (is (= [:expanded :expanded :expanded :fixture-frame :fixture-frame :expanded]
           (mapv peek @spawned)))
    (is (= [1 2 3] (mapv :job (:native-submit by-stage))))
    (is (= [1 1 2 2 3] (mapv :job (:native-await by-stage))))
    (is (= [:returned :returned :timeout :cancelled :failed] (mapv :outcome (:native-await by-stage))))
    (is (nested-in? host material))
    (is (every? #(nested-in? material %) (concat (:native-submit by-stage) (:native-await by-stage))))))

(deftest observed-native-result-and-fallback-pack-the-normal-dmx-values
  (let [sink (Object.)
        ticks (atom 0)
        read-wall #(swap! ticks inc)
        window {:sink sink :first-slot 1 :last-slot 3 :capture-clock-ns read-wall}
        patch (frame/compile-patch [{:id :pixel :universe 1 :address 1 :channels {:dimmer 1}}])
        cpu (ir/compile-batch {:dimmer {:op :const :value 0.2}})
        gpu (ir/compile-batch {:dimmer {:op :const :value 0.6}})
        xyz (double-array [0 0 0])
        batch (fn [result] [{:kind :batch :batch {:target-ids [:pixel]
                                                  :field-request {:group {:shader :fixture :cpu-plan cpu :positions xyz}
                                                                  :env {:result result}}}}])
        dispatch (fn [_ {:keys [result]} layout]
                   (is (= :fixture-frame layout))
                   (if (= result :timeout)
                     (reify Future
                       (get [_] (throw (AssertionError. "Expected timed get")))
                       (get [_ _ _] (throw (TimeoutException. "injected timeout")))
                       (cancel [_ interrupt?] (is (false? interrupt?)) true)
                       (isCancelled [_] false)
                       (isDone [_] false))
                     (doto (fixture-task #(if (= result :failed)
                                            (throw (IllegalStateException. "injected failure"))
                                            (ir/evaluate-batch gpu {} xyz)))
                       (.run))))
        status (atom {:active :native-gpu :native-dispatches 0 :cpu-fallbacks 0 :deadline-fallbacks 0})
        owner {:session dispatch :state status :chains (chain/create-cache) :budget-ns 5000000000}
        report
        (with-redefs-fn {#'compute/native (delay {:submit! #'submit-fixture! :status (constantly {})})
                         #'show/render-slot!
                         (fn [_ {:keys [result]}]
                           (let [render (compute/frame-renderer owner (System/nanoTime))
                                 output (render patch (batch result) {})]
                             (bit-and 255 (aget ^bytes (get-in output [:universes 1]) 0))))}
          #(native-timing/observe (assoc window :submit-var #'submit-fixture!)
             (fn []
               (stages/observe window read-wall
                 (fn []
                   {:dmx (mapv (fn [slot result] (show/render-slot! {:sink sink} {:slot slot :result result}))
                               [1 2 3] [:success :timeout :failed])})))))
        frames (get-in report [:native-material-timing :frames])
        producer-frames (:frame-stage-receipts report)]
    (is (= [153 51 51] (:dmx report)))
    (is (= [1 2 3] (mapv :slot frames)))
    (is (= 3 (count producer-frames)))
    (is (= :capture-monotonic-nanos (get-in report [:native-material-timing :clock])))
    (is (= {:active :native-gpu :native-dispatches 1 :cpu-fallbacks 2 :deadline-fallbacks 1}
           (dissoc @status :last-fallback)))
    (is (= [:returned :timeout :failed]
           (mapv (fn [f] (:outcome (first (filter #(= :native-await (:stage %)) (:spans f))))) frames)))
    (doseq [[native producer] (map vector frames producer-frames)]
      (let [native-stages (group-by :stage (:spans native))
            producer-stages (group-by :stage (:spans producer))
            wait-span (first (:native-await native-stages))
            pass-span (first (:deferred-materials native-stages))
            resolve-span (first (:resolve-frame producer-stages))]
        (is (= (:slot native) (get-in producer [:frame :slot])))
        (is (nested-in? (first (:producer producer-stages)) (first (:render-slot native-stages))))
        (is (nested-in? resolve-span pass-span))
        (is (nested-in? pass-span wait-span))
        (is (<= 1 (:start-ns wait-span) (:end-ns wait-span) @ticks))))))

(deftest native-timing-failure-saves-the-capture-and-leaves-the-default-command-alone
  (let [file (Files/createTempFile "weighted-native-timing" ".edn" (make-array FileAttribute 0))
        path (str file)
        seen (atom [])
        base {:summary {:show-output-exercised? true}}
        frames [{:slot 161 :spans [{:stage :native-await :outcome :returned}]}]
        partial (assoc base :native-material-timing {:frames frames}
                            :native-material-session {:session {:draws 1}}
                            :renders [{:slot 162 :ready-at-ms 4050}])
        matched (update partial :renders conj {:slot 161 :ready-at-ms 4025})
        run-native! #(live/-main path "20000" "160" "240" "--native-material-timing-ms" "60000")]
    (try
      (with-redefs [live/capture (fn [opts] (swap! seen conj opts) (if (seq opts) partial base))]
        (live/-main path)
        (is (= [{}] @seen))
        (is (= base (edn/read-string (slurp path))))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No ready render recorded a returned native material wait"
                             (run-native!)))
        (is (= {:pixels 20000 :warmup 160 :slots 240 :native-material-budget-ms 60000} (peek @seen)))
        (is (= partial (edn/read-string (slurp path)))))
      (with-redefs [live/capture (constantly matched)]
        (is (nil? (run-native!)))
        (is (= matched (edn/read-string (slurp path)))))
      (finally (Files/deleteIfExists file)))))

(deftest optional-timing-modes-can-be-combined
  (let [file (Files/createTempFile "weighted-gc-pauses" ".edn" (make-array FileAttribute 0))
        path (str file)
        captured (atom [])
        report {:summary {:show-output-exercised? true} :first-slot 1 :last-slot 2
                :gc-pauses {:status :unavailable :reason :unverified-monotonic-clock}
                :native-material-timing {:frames [{:slot 2 :spans [{:stage :native-await :outcome :returned}]}]}
                :native-material-session {:session {:draws 1}}
                :frame-stage-receipts [{:frame {:slot 2}
                                        :spans (mapv (fn [stage] {:stage stage :outcome :returned})
                                                     [:producer :render-frame :spatial :engine :resolve-frame :complete])}]
                :renders [{:slot 2 :ready-at-ms 49}]}]
    (try
      (with-redefs [live/capture (fn [options] (swap! captured conj options) report)]
        (live/-main path "--gc-pauses")
        (live/-main path "4000" "50" "120" "--gc-pauses" "--producer-stages" "--native-material-timing-ms" "250")
        (is (= [{:gc-pauses? true}
                {:pixels 4000 :warmup 50 :slots 120 :gc-pauses? true :producer-stages? true :native-material-budget-ms 250}]
               @captured))
        (is (= report (edn/read-string (slurp path)))))
      (finally (Files/deleteIfExists file)))))

(deftest an-incomplete-producer-stage-capture-is-saved-before-the-command-fails
  (let [file (Files/createTempFile "weighted-producer-stages" ".edn" (make-array FileAttribute 0))
        path (str file)
        report {:summary {:show-output-exercised? true} :first-slot 2 :last-slot 4
                :renders [{:slot 1 :ready-at-ms 25} {:slot 3} {:slot 4 :ready-at-ms 98}]
                :frame-stage-receipts [{:frame {:slot 4} :spans [{:stage :producer :outcome :returned}]}]}]
    (try
      (with-redefs [live/capture (constantly report)]
        (let [error (thrown-by #(live/-main path "--producer-stages"))]
          (is (= "Ready renders lack complete producer stage receipts" (ex-message error)))
          (is (= {:report path :slots [4]} (ex-data error)))
          (is (= report (edn/read-string (slurp path))))))
      (finally (Files/deleteIfExists file)))))
