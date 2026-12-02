(require '[tolglow.audio.capture :as capture]
         '[tolglow.audio.stems :as stems])

(defn run! [sample-rate requested total ppm named-stems?]
  (let [origin 1000.0
        now (volatile! origin)
        frames (volatile! 0)
        read-count (volatile! 0)
        read-sizes (atom #{})
        final-feature (volatile! nil)
        final-stems (volatile! nil)
        onset (volatile! nil)
        actual-rate (* sample-rate (+ 1.0 (* ppm 1.0e-6)))
        stem-analyze stems/analyze
        manager (capture/create-manager
                 {:now-ms #(deref now)
                  :open-source!
                  (fn [_]
                    {:started-at-ms origin :sample-clock :device
                     :read! (fn [^bytes output offset length]
                              (let [start @frames
                                    n (min (quot length 2) (- total start))]
                                (if (zero? n)
                                  -1
                                  (do
                                    (vswap! read-count inc)
                                    (swap! read-sizes conj n)
                                    (dotimes [i n]
                                      (let [index (+ start i)
                                            burst? (< (mod index (long (/ sample-rate 2))) (* sample-rate 0.06))
                                            sample (if burst? (int (* 24000 (Math/sin (/ (* 2 Math/PI 70 i) sample-rate)))) 0)
                                            at (+ offset (* i 2))]
                                        (aset-byte output at (unchecked-byte sample))
                                        (aset-byte output (inc at) (unchecked-byte (bit-shift-right sample 8)))))
                                    (vswap! frames + n)
                                    (vreset! now (+ origin 2.0 (* 1000.0 (/ @frames actual-rate))))
                                    (* n 2)))))
                     :close! (constantly nil)})})
        config (cond-> {:default? true :sample-rate sample-rate :channels 1 :block-frames requested}
                 named-stems? (assoc :stems [{:id :kick :channel 1 :preset :kick}]))
        started (System/nanoTime)]
    (try
      (with-redefs [stems/analyze
                    (fn [state input]
                      (let [result (stem-analyze state input)
                            s (:state result)
                            nominal-stem-end (+ (:origin-ms s) (* 1000.0 (/ (:sample-index s) sample-rate)))]
                        (vreset! final-stems {:nominal-stem-end nominal-stem-end :actual-stem-end (:last-end-ms s)
                                              :stem-origin (:origin-ms s) :discontinuity? (:discontinuity? result)})
                        result))]
        (let [result (deref (:result (capture/start! manager config
                                      {:events! (fn [events]
                                                  (when-let [event (last (filter #(= :audio/onset (:type %)) events))]
                                                    (vreset! onset (select-keys event [:stem :time-ms :beat :observed-at-ms])))
                                                  true)
                                       :clock! (fn [] {:time-ms @now :beat (/ (- @now origin) 500.0)
                                                       :bpm 120.0 :source :manual :playing? true})
                                       :features! #(vreset! final-feature (select-keys % [:time-ms :window-latency-ms :input-age-ms]))}))
                            60000 {:status :timed-out})
              status (capture/status manager)]
          (assert (= :completed (:status result)) (pr-str (select-keys result [:status :error])))
          {:result (:status result) :sample-rate sample-rate :requested requested
           :sample-counter (:sample-counter status) :read-blocks @read-count :read-sizes @read-sizes
           :correction (get-in status [:metrics :clock-drift])
           :block-end (:block-end-ms status) :last-feature @final-feature :stem @final-stems :onset @onset
           :elapsed-ms (/ (- (System/nanoTime) started) 1.0e6)}))
      (finally (capture/close! manager)))))

(try
  (let [result (run! 48000.0 480 (* 30 48000) -200.0 true)
        {:keys [block-end last-feature stem correction]} result
        feature-end (+ (:time-ms last-feature) (/ (:window-latency-ms last-feature) 2.0))]
    (prn :gradual-drift (assoc result :feature-end feature-end :feature-end-lag (- block-end feature-end)
                                    :stem-end-lag (- (:actual-stem-end stem) (:nominal-stem-end stem))))
    (assert (> (:correction-ms correction) 4.0))
    (assert (< (Math/abs (- (:correction-ms correction) (- block-end feature-end))) 0.01))
    (assert (< (Math/abs (- (:correction-ms correction)
                             (- (:actual-stem-end stem) (:nominal-stem-end stem)))) 0.01)))
  (prn :bounded-large-block (run! 8000.0 16384 32768 0.0 true))
  (finally (shutdown-agents)))
