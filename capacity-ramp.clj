(require '[clojure.pprint :as pprint]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.audio.capture :as capture]
         '[tolglow.audio.fixtures :as fixtures])
(import '[java.util Random])

(def sample-rate 8000.0)
(def block-frames (Integer/parseInt (or (nth *command-line-args* 2 nil) "400")))
(def bpm 120.0)
(def start-ms 1000.0)
(def total-frames 4800000)

(defn real-elapsed-ms
  "Physical elapsed time for a frame from the device's increasing sample counter.
   The rate defined on nominal elapsed time is flat for 40 s, ramps to ppm
   over 420 s, and then holds. Integrate the reciprocal of that rate."
  [ppm frame]
  (let [nominal-seconds (/ (double frame) sample-rate)
        ramp-seconds (min 420.0 (max 0.0 (- nominal-seconds 40.0)))
        relative-rate (* 1.0e-6 ppm)
        rate-slope (/ relative-rate 420.0)
        warm-seconds (if (zero? rate-slope) ramp-seconds
                         (/ (Math/log1p (* rate-slope ramp-seconds)) rate-slope))
        settled-seconds (/ (max 0.0 (- nominal-seconds 460.0)) (+ 1.0 relative-rate))]
    (* 1000.0 (+ (min nominal-seconds 40.0) warm-seconds settled-seconds))))

(defn read-passage! [^doubles passage real-ms ^bytes out offset start frames]
  (let [length (alength passage)]
    (dotimes [i frames]
      (let [position (* (/ sample-rate 1000.0) (- (double (real-ms (+ start i))) start-ms))
            index (long (Math/floor position))
            fraction (- position index)
            a (aget passage (int (mod index length)))
            b (aget passage (int (mod (inc index) length)))
            value (long (* 32767.0 (+ a (* fraction (- b a)))))
            at (+ offset (* 2 i))]
        (aset-byte out at (unchecked-byte (bit-and value 255)))
        (aset-byte out (inc at) (unchecked-byte (bit-shift-right value 8)))))))

(defn source [ppm clock-kind]
  (let [passage (fixtures/passage :delay-synth {:bpm bpm :bars 16 :sample-rate sample-rate})
        real-ms #(+ start-ms (real-elapsed-ms ppm %))
        now (volatile! start-ms)
        random (Random. 912)
        clock (fn [] (let [at @now]
                       {:time-ms at :beat (* (- at start-ms) (/ bpm 60000.0))
                        :bpm bpm :playing? true :meter {:beats-per-bar 4} :source :manual}))]
    {:real-ms real-ms
     :clock! clock
     :now-ms #(deref now)
     :open-source!
     (fn [_]
       (let [frames (volatile! 0)]
         {:sample-clock clock-kind
          :started-at-ms start-ms
          :description {:name "Injected delay synth with stamped sample clock" :format :signed-16-pcm}
          :read! (fn [out offset length]
                   (let [start @frames
                         n (min (quot length 2) (- total-frames start))]
                     (if (pos? n)
                       (do
                         (read-passage! passage real-ms out offset start n)
                         (vswap! frames + n)
                         (vreset! now (max @now (+ (real-ms @frames) 4.0 (* 3.0 (.nextDouble random)))))
                         {:bytes (* 2 n) :buffered-frames 0})
                       -1)))
          :close! (fn [])}))}))

(defn slope-ppm [rows x y]
  (when (< 1 (count rows))
    (let [n (double (count rows))
          mx (/ (reduce + (map x rows)) n)
          my (/ (reduce + (map y rows)) n)
          variance (reduce + (map (fn [row] (let [d (- (x row) mx)] (* d d))) rows))
          covariance (reduce + (map (fn [row] (* (- (x row) mx) (- (y row) my))) rows))]
      (* 1.0e6 (/ covariance variance)))))

(defn run-drift [ppm clock-kind]
  (let [{:keys [real-ms clock! now-ms open-source!]} (source ppm clock-kind)
        config {:extract :cycle :band :full}
        model (lfo/configure {:transport (clock!)} {:lfo-id :synth :config config})
        specs (lfo/extractor-specs model)
        blocks (volatile! [])
        windows (atom [])
        manager (capture/create-manager {:now-ms now-ms :open-source! open-source!})
        observe! (fn [_]
                   (let [{:keys [sample-counter waveform metrics timing-valid?]} (capture/status manager)
                         t (real-ms sample-counter)
                         nominal (+ start-ms (* 1000.0 (/ sample-counter sample-rate)))
                         estimated (:end-time-ms waveform)
                         drift (:clock-drift metrics)]
                     (vswap! blocks conj {:nominal-ms nominal :true-ms t :nominal-error-ms (- nominal t)
                                          :timestamp-error-ms (- estimated t)
                                          :future? (> estimated (now-ms))
                                          :generation (:generation waveform)
                                          :state (:state drift) :timing-valid? timing-valid?
                                          :estimated-ppm (:ppm drift)})))]
    (try
      (let [started (capture/start! manager {:default? true :sample-rate sample-rate :channels 1 :block-frames block-frames}
                                    {:events! (constantly true) :clock! clock! :features! observe!
                                     :shape-specs! (constantly specs) :shapes! #(swap! windows conj (:synth %))})
            outcome (deref (:result started) 300000 {:status :timeout})
            settled (filterv #(<= 21000.0 (:nominal-ms %)) @blocks)
            steady (filterv #(<= 481000.0 (:nominal-ms %)) @blocks)
            ok (filter #(= :ok (:status %)) @windows)
            final-offset (- (+ start-ms (* 1000.0 (/ total-frames sample-rate))) (real-ms total-frames))]
        {:end-ppm ppm :source-clock clock-kind :nominal-seconds 600
         :capture-result (select-keys outcome [:status :error :phase])
         :future-timestamps (count (filter :future? @blocks))
         :final-drift (get-in (capture/status manager) [:metrics :clock-drift])
         :blocks (count @blocks) :waveform-generations (frequencies (map :generation @blocks))
         :capture-timing-valid (frequencies (map :timing-valid? @blocks))
         :clock-states (frequencies (map :state @blocks))
         :raw-error-at-600-ms final-offset
         :last-block (peek @blocks)
         :max-settled-error-ms (reduce max 0.0 (map #(Math/abs ^double (:timestamp-error-ms %)) settled))
         :nominal-error-slope-ppm (slope-ppm steady :nominal-ms :nominal-error-ms)
         :residual-error-slope-ppm (slope-ppm steady :nominal-ms :timestamp-error-ms)
         :capture-points (mapv #(first (drop-while (fn [row] (< (:nominal-ms row) (* 1000.0 %))) @blocks))
                               [100 200 300 400 470 590])
         :window-statuses (frequencies (map :status @windows))
         :bad-window-index (some #(when (not= :ok (:status %)) (get-in % [:window :index])) @windows)
         :lowest-confidence (when (seq ok) (reduce min (map :confidence ok)))
         :pitch-range-hz (when (seq ok) ((juxt #(apply min %) #(apply max %)) (map :frequency-hz ok)))})
      (finally (capture/close! manager)))))

(let [[label output] *command-line-args*
      kinds (if (= label "archive") [:device :host] [:device])
      rows (vec (for [kind kinds ppm [-100.0 100.0]]
                  (let [row (run-drift ppm kind)]
                    (spit (str output "." (long ppm)) (with-out-str (pprint/pprint row)))
                    row)))]
  (spit output (with-out-str (pprint/pprint {:label label :sample-rate sample-rate
                                            :block-frames block-frames :bpm bpm
                                            :ramp-start-nominal-s 40.0 :ramp-end-nominal-s 460.0
                                            :latency-ms 4.0 :jitter-ms 3.0 :jitter-seed 912
                                            :rows rows})))
  (when (contains? #{"archive" "integration"} label)
    (doseq [row (filter #(= :device (:source-clock %)) rows)]
      (assert (= :completed (get-in row [:capture-result :status])) row)
      (assert (< (:max-settled-error-ms row) 1.0) row)
      (assert (< (Math/abs (double (- (:end-ppm row) (:ppm (:final-drift row))))) 15.0) row)
      (assert (every? #(= :ok %) (keys (:window-statuses row))) row)
      (assert (> (get-in row [:window-statuses :ok] 0) 250) row)
      (assert (zero? (:future-timestamps row)) row)))
  (shutdown-agents))
