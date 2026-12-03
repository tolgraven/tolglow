(ns audio-timing.worker-fixture
  (:require [tolglow.audio-lfo :as lfo]
            [tolglow.audio.capture :as capture]))

(defn- passage-at
  "Linear interpolation of a looped passage at a fractional sample index."
  ^double [^doubles passage ^double index]
  (let [n (alength passage)
        i (long (Math/floor index))
        f (- index i)
        a (aget passage (int (mod i n)))
        b (aget passage (int (mod (inc i) n)))]
    (+ a (* f (- b a)))))

(defn simulated-input
  "A capture source, host clock and transport on simulated time, for running
  the real capture worker and shape worker without a device or a wall clock
  (#912). The passage (mono, at :sample-rate, looped) plays in time with the
  transport, which starts at beat 0 when the first sample is captured. Options:

  - :ppm how fast the device's sample clock runs against the host clock
    (positive: more samples per host second);
  - :latency-ms and :jitter-ms, the delivery delay after a block's last sample
    (the jitter is uniform and seeded by :seed);
  - :clock-offset-ms how late the reported transport runs against the audio;
  - :backlog {:from-s :to-s :ms}: reads in that span arrive ms late and report
    those ms as :buffered-frames, like a line that fell behind;
  - :seconds of audio, :start-ms the host time of the first sample,
    :sample-clock (:device by default, so capture tracks drift).

  Returns {:now-ms :open-source! :clock! :real-ms}. :real-ms gives the host time
  at which a sample index was really captured; :clock! reports the transport
  at the current simulated time. Reads never sleep: each read moves the
  simulated clock to its block's arrival."
  [^doubles passage {:keys [bpm sample-rate ppm latency-ms jitter-ms clock-offset-ms seconds start-ms seed sample-clock backlog]
                     :or {sample-rate 48000.0 ppm 0.0 latency-ms 4.0 jitter-ms 0.0 clock-offset-ms 0.0
                          start-ms 1000.0 seed 912 sample-clock :device}}]
  (let [sample-rate (double sample-rate) bpm (double bpm)
        device-rate (* sample-rate (+ 1.0 (* 1.0e-6 (double ppm))))
        real-ms (fn [index] (+ (double start-ms) (* 1000.0 (/ (double index) device-rate))))
        total (long (* (double seconds) device-rate))
        per-beat (* sample-rate (/ 60.0 bpm))
        now (atom (double start-ms))
        random (java.util.Random. (long seed))
        transport-beat (fn [at-ms] (* (- (double at-ms) (double start-ms)) (/ bpm 60000.0)))]
    {:real-ms real-ms
     :now-ms (fn [] @now)
     :clock! (fn [] (let [at @now]
                      {:time-ms at :beat (transport-beat (- at (double clock-offset-ms))) :bpm bpm :playing? true
                       :meter {:beats-per-bar 4} :source :manual}))
     :open-source! (fn [_config]
                     (let [frames (atom 0)]
                       {:started-at-ms (double start-ms) :sample-clock sample-clock
                        :description {:name "Simulated device" :format :signed-16-pcm}
                        :read! (fn [^bytes out offset length]
                                 (let [start @frames
                                       count (min (quot length 2) (- total start))]
                                   (if (<= count 0)
                                     -1
                                     (do (dotimes [i count]
                                           (let [index (+ start i)
                                                 beat (transport-beat (real-ms index))
                                                 value (passage-at passage (* beat per-beat))
                                                 pcm (long (* 32767.0 (max -1.0 (min 1.0 value))))
                                                 at (+ offset (* 2 i))]
                                             (aset-byte out at (unchecked-byte (bit-and pcm 255)))
                                             (aset-byte out (inc at) (unchecked-byte (bit-shift-right pcm 8)))))
                                         (swap! frames + count)
                                         (let [end-ms (real-ms (+ start count))
                                               behind (if (and backlog (< (* 1000.0 (:from-s backlog)) (- end-ms (double start-ms))
                                                                          (* 1000.0 (:to-s backlog))))
                                                        (double (:ms backlog)) 0.0)
                                               arrival (+ end-ms (double latency-ms) behind
                                                          (* (double jitter-ms) (.nextDouble random)))]
                                           (swap! now max arrival)
                                           {:bytes (* 2 count)
                                            :buffered-frames (long (Math/floor (* behind (/ sample-rate 1000.0))))})))))
                        :close! (fn [])}))}))

(defn capture-run
  "Run a simulated input through a real capture manager and shape worker for
  one audio LFO config. Returns every published extraction, the capture
  status at the end, and the largest error between a block's end timestamp
  and its real capture time, over all blocks and after `:settle-s` seconds."
  [passage {:keys [config sample-rate block-frames settle-s] :or {sample-rate 48000.0 block-frames 480 settle-s 20.0}
            :as options}]
  (let [{:keys [now-ms open-source! clock! real-ms]} (simulated-input passage (assoc options :sample-rate sample-rate))
        model (lfo/configure {:transport {:beat 0.0 :bpm (:bpm options) :playing? true :meter {:beats-per-bar 4}}}
                             {:lfo-id :sim :config config})
        specs (lfo/extractor-specs model)
        extractions (atom [])
        errors (atom {:max 0.0 :settled 0.0 :blocks 0})
        manager (capture/create-manager {:now-ms now-ms :open-source! open-source!})
        observe! (fn [_]
                   (let [{:keys [block-end-ms sample-counter]} (capture/status manager)]
                     (when (and block-end-ms sample-counter)
                       (let [error (Math/abs (- (double block-end-ms) (double (real-ms sample-counter))))
                             settled? (>= (/ sample-counter sample-rate) settle-s)]
                         (swap! errors #(cond-> (-> % (update :max max error) (update :blocks inc))
                                          settled? (update :settled max error)))))))]
    (try
      (let [{:keys [result]} (capture/start! manager {:default? true :sample-rate sample-rate :channels 1 :block-frames block-frames}
                                             {:events! (constantly true) :clock! clock! :features! observe!
                                              :shape-specs! (constantly specs)
                                              :shapes! (fn [shapes] (swap! extractions conj (:sim shapes)))})
            outcome (deref result 600000 {:status :timeout})]
        {:result (select-keys outcome [:status :error]) :extractions @extractions :timestamp-error-ms @errors
         :status (dissoc (capture/status manager) :waveform :features :config)})
      (finally (capture/close! manager)))))
