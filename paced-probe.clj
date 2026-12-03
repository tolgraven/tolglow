(require '[tolglow.audio-lfo :as lfo]
         '[tolglow.audio.capture :as capture]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.qa.audio-lfo-studio :as studio])
(import '[java.util Arrays])

(def sample-rate 48000.0)
(def bpm 120.0)
(def reference {:beat 3.0 :time-ms 5000.0 :bpm bpm :playing? true
                :meter {:beats-per-bar 4} :source :manual})
(def config {:default? true :sample-rate sample-rate :channels 1 :block-frames 480})

(defn quantized-frame [^doubles passage index]
  (long (* 32767.0 (max -1.0 (min 1.0 (aget passage index))))))

(defn signed-frame [^bytes pcm index]
  (let [offset (* 2 index)]
    (bit-or (bit-and 255 (aget pcm offset))
            (bit-shift-left (aget pcm (inc offset)) 8))))

(defn pcm-offset [^doubles passage started-at-ms ^bytes first-block]
  (let [reference-beat (+ (:beat reference)
                          (* (- started-at-ms (:time-ms reference)) (/ bpm 60000.0)))
        reference-index (long (Math/floor (* reference-beat sample-rate (/ 60.0 bpm))))
        received (mapv #(signed-frame first-block %) (range (quot (alength first-block) 2)))]
    (->> (range -480 481)
         (filterv (fn [offset]
                    (every? (fn [[i sample]]
                              (= sample (quantized-frame passage (+ reference-index offset i))))
                            (map-indexed vector received)))))))

(defn fundamental-phase [shape]
  (when (seq shape)
    (let [[sin cos] (reduce (fn [[sin cos] [i value]]
                              (let [angle (/ (* 2.0 Math/PI i) (count shape))]
                                [(+ sin (* value (Math/sin angle)))
                                 (+ cos (* value (Math/cos angle)))]))
                            [0.0 0.0]
                            (map-indexed vector shape))]
      (/ (Math/atan2 cos sin) (* 2.0 Math/PI)))))

(defn extraction-receipt [{:keys [shape] :as extraction}]
  (assoc (select-keys extraction [:status :confidence :frequency-hz :periods :window])
         :shape-points (count shape)
         :fundamental-phase-cycles (fundamental-phase shape)))

(defn capture-case [lead-ms]
  (let [passage (fixtures/passage :delay-synth {:bpm bpm :bars 4 :sample-rate sample-rate})
        specs (lfo/extractor-specs
                (lfo/configure {:transport reference}
                               {:lfo-id :synth-cycle
                                :config {:extract :cycle :band :full
                                         :morph {:bars 2} :smoothing 0.25}}))
        origin (System/nanoTime)
        now-ms #(+ (:time-ms reference) (/ (- (System/nanoTime) origin) 1.0e6))
        input-transport (update reference :beat + (* lead-ms (/ bpm 60000.0)))
        paced (studio/paced-source now-ms (constantly input-transport) passage bpm (constantly false))
        started-at (promise)
        first-block (promise)
        read-frames (volatile! 0)
        frame-limit 326400
        bounded-source (fn [settings]
                         (let [{:keys [started-at-ms read!] :as source} (paced settings)]
                           (deliver started-at started-at-ms)
                           (assoc source :read!
                                  (fn [^bytes out offset length]
                                    (if (>= @read-frames frame-limit)
                                      -1
                                      (let [bytes-read (read! out offset length)]
                                        (when (pos? bytes-read)
                                          (when (zero? @read-frames)
                                            (deliver first-block
                                                     (Arrays/copyOfRange out (int offset)
                                                                         (int (+ offset bytes-read)))))
                                          (vswap! read-frames + (quot bytes-read 2)))
                                        bytes-read))))))
        extractions (atom [])
        manager (capture/create-manager {:now-ms now-ms :open-source! bounded-source})]
    (try
      (let [run (capture/start! manager config
                                {:events! (constantly true)
                                 :clock! (constantly reference)
                                 :shape-specs! (constantly specs)
                                 :shapes! #(swap! extractions conj (extraction-receipt (:synth-cycle %)))})
            result (deref (:result run) 15000 {:status :timeout})
            status (capture/status manager)]
        {:source-phase-lead-ms lead-ms
         :capture-started-at-ms (deref started-at 0 nil)
         :observed-pcm-lead-samples (when (and (realized? started-at) (realized? first-block))
                                      (pcm-offset passage @started-at @first-block))
         :expected-frames frame-limit
         :result (select-keys result [:status :error :close-error])
         :capture (select-keys status [:state :source :sample-counter :timing-valid? :metrics])
         :windows @extractions})
      (finally (capture/close! manager)))))

(defn verify-receipt [{:keys [result capture windows observed-pcm-lead-samples expected-frames
                             source-phase-lead-ms] :as receipt}]
  (assert (= {:status :completed} result) (pr-str receipt))
  (assert (and (:timing-valid? capture)
               (= expected-frames (:sample-counter capture) (get-in capture [:metrics :frames]))
               (every? #(zero? (get-in capture [:metrics %]))
                       [:dropped-input-frames :discarded-input-frames :possible-overflows
                        :dropped-events :callback-errors :subscriber-errors]))
          (pr-str capture))
  (assert (= [1 2 3] (mapv #(get-in % [:window :index]) windows)) (pr-str windows))
  (assert (= [(long (* source-phase-lead-ms (/ sample-rate 1000.0)))] observed-pcm-lead-samples)
          (pr-str observed-pcm-lead-samples))
  (doseq [{:keys [status confidence frequency-hz shape-points fundamental-phase-cycles] :as window} windows]
    (if (zero? source-phase-lead-ms)
      (assert (and (= :ok status)
                   (<= 0.8 confidence)
                   (< (Math/abs (- 82.5 frequency-hz)) 1.0)
                   (= 32 shape-points)
                   (< (Math/abs fundamental-phase-cycles) 0.02))
              (pr-str window))
      (assert (and (= :low-confidence status)
                   (< confidence 0.8)
                   (= 0 shape-points))
              (pr-str window)))))

(let [cases (mapv capture-case [0.0 6.375])
      report {:reference-clock reference :sample-rate-hz sample-rate
              :block-frames (:block-frames config) :fixture :delay-synth
              :default-confidence-gate 0.8 :cases cases}]
  (spit (first *command-line-args*) (str (pr-str report) "\n"))
  (doseq [receipt cases] (verify-receipt receipt))
  (prn :passed))
(shutdown-agents)
