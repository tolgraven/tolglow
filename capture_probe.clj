(require '[clojure.java.io :as io]
         '[tolglow.audio.capture :as audio])

(defn pcm-csv! [file blocks]
  (with-open [writer (io/writer file)]
    (.write writer "frame,sample\n")
    (doseq [{:keys [start-frame samples]} blocks
            [offset sample] (map-indexed vector samples)]
      (.write writer (str (+ start-frame offset) "," sample "\n")))))

(let [[mode head out] *command-line-args*
      sample-rate 48000.0
      reads (atom 0)
      injected (atom [])
      captured (atom [])
      open-source! (fn [_]
                     {:started-at-ms 0.0
                      :sample-clock :device
                      :read! (fn [^bytes buffer offset length]
                               (let [n (min 480 length)
                                     read-index (swap! reads inc)]
                                 (if (> read-index 2)
                                   -1
                                   (let [value (if (= read-index 1) (byte 70) (byte 0))]
                                     (java.util.Arrays/fill buffer (int offset) (+ (int offset) n) value)
                                     (swap! injected conj
                                            {:start-frame (* (dec read-index) 240)
                                             :samples (vec (audio/decode-pcm16 (java.util.Arrays/copyOfRange buffer (int offset) (+ (int offset) n))
                                                                              0 n 1 false nil))})
                                     (if (= read-index 1)
                                       n
                                       {:bytes n :possible-overflow? true})))))
                      :close! (fn [])})
      manager (audio/create-manager {:now-ms (constantly 16.0) :open-source! open-source!})
      advance-shapes audio/advance-shapes
      output-file #(io/file out (str mode "-" %))]
  (try
    ;; Copy each real decoded capture block at the analysis handoff. The
    ;; production extractor still receives the original block and code path.
    (with-redefs [audio/advance-shapes (fn [bank specs block]
                                        (swap! captured conj {:start-frame (Math/round (double (* (/ sample-rate 1000.0) (:started-at-ms block))))
                                                              :samples (vec (:samples block))})
                                        (advance-shapes bank specs block))]
      (let [handle (audio/start! manager {:default? true :sample-rate sample-rate :channels 1 :block-frames 480}
                                 {:events! identity})
            result (deref (:result handle) 5000 ::timeout)
            {:keys [metrics waveform sample-counter timing-valid?]} (audio/status manager)
            frames (if (= mode "before") 480 240)
            dropped (if (= mode "before") 0 240)]
        (assert (= :completed (:status result)) (pr-str result))
        (assert (= 480 sample-counter))
        (assert (false? timing-valid?))
        (assert (= frames (count (:samples (first @captured))) (:frames metrics)))
        (assert (= 1 (count @captured)))
        (assert (= 0 (:dropped-input-frames metrics)))
        (assert (= dropped (:discarded-input-frames metrics)))
        (assert (= (if (= mode "before") 0 240) (:start-frame (first @captured))))
        (assert (= 1 (:possible-overflows metrics)))
        (when (= mode "after") (assert (every? zero? (:samples (first @captured)))))
        (pcm-csv! (output-file "injected.csv") @injected)
        (pcm-csv! (output-file "captured.csv") @captured)
        (spit (output-file "receipt.edn")
              (pr-str {:head head :afterglow "7cb560a92686aab8e034f15b3aa77c69efe76ddf"
                       :sample-rate sample-rate :warning-at-frame 240 :metrics metrics :sample-counter sample-counter
                       :timing-valid? timing-valid? :waveform (dissoc waveform :source-id)}))
        (println mode head (select-keys metrics [:frames :discarded-input-frames :dropped-input-frames :possible-overflows]))))
    (finally (audio/close! manager))))
(shutdown-agents)
