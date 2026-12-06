(ns tolglow.audio.device-clock-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.audio-lfo :as lfo]
            [tolglow.audio.capture :as capture]
            [tolglow.audio.fixtures :as fixtures]))

(defn- run-source [config source-clock total-frames pcm delay window-specs & {:keys [origin] :or {origin 0.0}}]
  (let [now (volatile! origin)
        frames (volatile! 0)
        reads (volatile! [])
        opened (volatile! nil)
        blocks (volatile! [])
        events (volatile! [])
        windows (atom [])
        rate (:sample-rate config)
        clock (fn [] {:time-ms @now :beat (/ (- @now origin) 500.0) :bpm 120.0
                      :meter {:beats-per-bar 4} :playing? true :source :manual})
        manager (capture/create-manager
                 {:now-ms #(deref now)
                  :open-source! (fn [settings]
                                  (vreset! opened settings)
                                  {:started-at-ms origin :sample-clock source-clock
                                   :read! (fn [^bytes out offset length]
                                            (let [start @frames
                                                  n (min (quot length 2) (- total-frames start))]
                                              (if (pos? n)
                                                (do
                                                  (when pcm
                                                    (System/arraycopy ^bytes pcm (int (mod (* start 2) (alength ^bytes pcm)))
                                                                      out offset (* n 2)))
                                                  (vswap! reads conj (quot length 2))
                                                  (vswap! frames + n)
                                                  (vreset! now (+ origin (* 1000.0 (/ @frames rate)) (delay (count @reads))))
                                                  (* n 2))
                                                -1)))
                                   :close! (fn [])})})
        observe (fn [_]
                  (let [{:keys [waveform timing-valid?]} (capture/status manager)]
                    (vswap! blocks conj [(:generation waveform) timing-valid?])))]
    (try
      (let [started (capture/start! manager config {:events! #(vswap! events into %) :clock! clock :features! observe
                                                     :shape-specs! (constantly window-specs)
                                                     :shapes! #(swap! windows conj (:cycle %))})
            result (deref (:result started) 20000 {:status :timeout})]
        {:result result :status (capture/status manager) :opened @opened
         :reads @reads :blocks @blocks :events @events :windows @windows})
      (finally (capture/close! manager)))))

(deftest existing-configured-block-sizes-still-start-and-complete
  (doseq [[rate limit] [[8000.0 400] [48000.0 1024]]
          requested [1 480 1024 16384] source-clock [:device :host]]
    (testing (str source-clock " with " requested " frames requested at " rate " Hz")
      (let [config {:default? true :sample-rate rate :channels 1 :block-frames requested}
            effective (if (= :device source-clock) (min requested limit) requested)
            frames (+ requested 37)
            {:keys [status result opened reads]} (run-source config source-clock frames nil (constantly 0.05) nil)]
        (is (= :completed (:status result)))
        (is (= requested (:block-frames opened) (get-in status [:config :block-frames])))
        (is (= frames (:sample-counter status) (get-in status [:metrics :frames])))
        (is (= effective (first reads)))
        (is (every? #(<= % effective) reads))
        (when (= :device source-clock)
          (is (= effective (get-in status [:metrics :clock-drift :block-frames]))))))))

(deftest a-clock-clamp-cannot-stop-the-capture-or-shape-an-interrupted-window
  (let [rate 48000.0
        config {:default? true :sample-rate rate :channels 1 :block-frames 480}
        pcm (fixtures/pcm16-bytes (fixtures/passage :dry-sine {:bpm 120.0 :bars 1}))
        specs (lfo/extractor-specs (lfo/configure {:transport {:beat 0.0 :bpm 120.0 :playing? true}}
                                                  {:lfo-id :cycle :config {:extract :cycle :band :full}}))
        {:keys [result status blocks windows]}
        (run-source config :device (* 1100 480) pcm #(if (= 638 %) 0.05 4.0) specs)
        by-index (into {} (map (juxt #(get-in % [:window :index]) identity)) windows)]
    (is (= :completed (:status result)))
    (is (= [[1 true] [2 false] [2 true]] (subvec blocks 636 639)))
    (is (= 1 (get-in status [:metrics :clock-drift :clamps])))
    (is (nil? (get by-index 3)) "the interrupted window was discarded")
    (is (= :ok (get-in by-index [4 :status])) "the next whole window was shaped")))

(deftest device-drift-is-independent-of-the-absolute-host-clock-origin
  (let [config {:default? true :sample-rate 48000.0 :channels 1 :block-frames 480}
        frames (* 1200 480)
        delay (fn [read-count]
                (if (= read-count 203) 13.0 (+ 14.0 (* 0.1 (mod read-count 7)))))
        run #(run-source config :device frames nil delay nil :origin %)
        [relative shifted] (mapv run [0.0 1.0e9])
        [a b] (mapv #(get-in % [:status :metrics :clock-drift]) [relative shifted])]
    (is (= [:completed :completed] (mapv #(get-in % [:result :status]) [relative shifted])))
    (is (= frames (get-in relative [:status :sample-counter]) (get-in shifted [:status :sample-counter])))
    (is (= :locked (:state a) (:state b)))
    (is (< (abs (- (:ppm a) (:ppm b))) 0.001))
    (is (< (abs (- (:correction-ms a) (:correction-ms b))) 1.0e-5))))

(deftest device-clock-correction-reaches-features-and-named-stem-onsets
  (let [rate 48000.0 block-frames 240 frames 480000
        config {:default? true :sample-rate rate :channels 1 :block-frames block-frames
                :stems [{:id :kick :channel 1 :preset :kick}]}
        pcm (fixtures/pcm16-bytes
             (double-array (for [i (range 24000)]
                             (if (< i 2880) (* 0.75 (Math/sin (/ (* 2.0 Math/PI 70.0 i) rate))) 0.0))))
        run (fn [source-clock drift-ppm]
              (let [scale (/ 1.0 (+ 1.0 (* drift-ppm 1.0e-6)))]
                (run-source config source-clock frames pcm
                            (fn [read-count] (+ 5.0 (* read-count 5.0 (- scale 1.0)))) nil)))
        last-onset (fn [events] (last (filter #(= :audio/onset (:type %)) events)))
        host-time (:time-ms (last-onset (:events (run :host 0.0))))]
    (is (= 9500.0 host-time))
    (doseq [ppm [-200.0 200.0]]
      (testing (str ppm " ppm with capture blocks shorter than analysis hops")
        (let [{:keys [result status events]} (run :device ppm)
              features (:features status)
              drift (get-in status [:metrics :clock-drift])
              end-time (+ (:time-ms features) (/ (:window-latency-ms features) 2.0))
              onset (last-onset events)
              expected-onset (/ host-time (+ 1.0 (* ppm 1.0e-6)))]
          (is (= :completed (:status result)))
          (is (= :locked (:state drift)))
          (is (< (Math/abs (- ppm (:ppm drift))) 0.1))
          (is (> (Math/abs (:correction-ms drift)) 1.9))
          (is (< (Math/abs (- (:block-end-ms status) end-time)) 1.0e-8))
          (is (< (Math/abs (- 5.0 (:input-age-ms features))) 0.02))
          (is (= :kick (:stem onset)))
          (is (< (Math/abs (- expected-onset (:time-ms onset))) 0.02)))))))

(deftest eof-retains-the-last-blocks-invalid-timing-verdict
  (let [config {:default? true :sample-rate 48000.0 :channels 1 :block-frames 480}
        delay (fn [read-count] (if (= 638 read-count) 0.05 4.0))]
    (doseq [frames [(* 638 480) (dec (* 638 480))]]
      (let [{:keys [result status]} (run-source config :device frames nil delay nil)]
        (is (= :completed (:status result)))
        (is (= frames (:sample-counter status)))
        (is (= 1 (get-in status [:metrics :clock-drift :clamps])))
        (is (false? (get-in status [:waveform :timing-valid?])))
        (is (false? (:timing-valid? status)))))))

(deftest a-known-gap-resets-analysis-even-when-corrected-timestamps-touch
  (let [rate 48000.0
        config {:default? true :sample-rate rate :channels 1 :block-frames 240
                :stems [{:id :kick :channel 1 :preset :kick}]}
        now (volatile! 0.0) read-index (volatile! 0) features (atom [])
        arrivals [7.0 10.1 (+ 17.0 (/ 1000.0 rate))]
        manager (capture/create-manager
                 {:now-ms #(deref now)
                  :open-source! (fn [_]
                                  {:started-at-ms 0.0 :sample-clock :device
                                   :read! (fn [^bytes buffer offset length]
                                            (let [index @read-index]
                                              (if-let [arrived (get arrivals index)]
                                                (do (vswap! read-index inc)
                                                    (vreset! now arrived)
                                                    (java.util.Arrays/fill buffer (int offset) (int (+ offset length))
                                                                           (byte (if (zero? index) 70 0)))
                                                    {:bytes length :dropped-frames (if (= index 1) 1 0)})
                                                -1)))
                                   :close! (fn [])})})]
    (try
      (let [handle (capture/start! manager config {:events! identity :features! #(swap! features conj %)})
            result (deref (:result handle) 10000 {:status :timeout})
            status (capture/status manager)
            waveform (:waveform status)]
        (is (= :completed (:status result)))
        (is (= 1 (get-in status [:metrics :clock-drift :clamps])))
        (is (= 1 (get-in status [:metrics :dropped-input-frames])))
        (is (= 720 (get-in status [:metrics :frames])))
        (is (= 721 (:sample-counter status)))
        (is (= 2 (:generation waveform)))
        (is (= 480 (:sample-end waveform)))
        (is (< (Math/abs (- 5.0 (:start-time-ms waveform))) 1.0e-7)
            "the clamp hides the known gap from timestamp-based detection")
        (is (true? (:timing-valid? status)) "exact frame accounting preserves timing validity")
        (is (= [721] (mapv #(get-in % [:capture :sample-counter]) @features))
            "the first completed general hop contains only post-gap frames")
        (is (= 0.0 (:audio/energy (last @features))))
        (is (= 0.0 (get-in (last @features) [:stems :kick :envelope]))
            "the stem detector has no pre-gap energy"))
      (finally (capture/close! manager)))))

(deftest uncertain-overflow-with-no-final-pcm-invalidates-the-last-timing-verdict
  (doseq [sample-clock [:device :host]]
    (let [now (volatile! 0.0)
          calls (volatile! 0)
          manager (capture/create-manager
                   {:now-ms #(deref now)
                    :open-source! (fn [_]
                                    {:started-at-ms 0.0 :sample-clock sample-clock
                                     :read! (fn [_buffer _offset length]
                                              (case (vswap! calls inc)
                                                1 (do (vreset! now 8.0) length)
                                                2 {:bytes 0 :possible-overflow? true}
                                                -1))
                                     :close! (fn [])})})]
      (try
        (let [request (capture/start! manager {:default? true :sample-rate 48000.0
                                               :channels 1 :block-frames 240} {:events! identity})
              result (deref (:result request) 3000 {:status :timeout})
              status (capture/status manager)]
          (is (= :completed (:status result)))
          (is (= 1 (get-in status [:metrics :possible-overflows])))
          (is (= 240 (get-in status [:metrics :frames])))
          (is (false? (:timing-valid? status)))
          (is (nil? (get-in result [:analyzer-state :sample-rate]))))
        (finally (capture/close! manager))))))
