(require '[tolglow.audio.fixtures :as fixtures])
(load-file (first *command-line-args*))
(let [pcm (fixtures/passage :delay-synth {:bpm 120.0 :bars 16 :sample-rate 8000.0})]
  (doseq [[ppm seconds] [[-100.0 600.0] [100.0 600.0] [-1000.0 60.0]]]
    (let [r (audio-timing.worker-fixture/capture-run pcm
              {:bpm 120.0 :sample-rate 8000.0 :block-frames 400 :seconds seconds
               :ppm ppm :sample-clock :device :latency-ms 4.0 :jitter-ms 3.0
               :config {:extract :cycle :band :full}})
          status (:status r) metrics (:metrics status)
          drift (:clock-drift metrics) xs (:extractions r)
          data {:ppm ppm :seconds seconds :result (:result r) :timing-valid? (:timing-valid? status)
                :drift drift :errors-ms (:timestamp-error-ms r) :count (count xs)
                :statuses (frequencies (map :status xs))
                :min-confidence (some->> (seq (keep :confidence xs)) (reduce min))
                :max-pitch-error-hz (some->> (seq (keep :frequency-hz xs)) (map #(Math/abs (- 82.5 %))) (reduce max))}]
      (prn data)
      (flush)
      (assert (= {:status :completed} (:result r)))
      (if (< (Math/abs ppm) 200.0)
        (do (assert (= :locked (:state drift)))
            (assert (< (Math/abs (- ppm (:ppm drift))) 15.0))
            (assert (true? (:timing-valid? status)))
            (assert (< (get-in r [:timestamp-error-ms :settled]) 1.0))
            (assert (< (Math/abs (- (* -1.0e-6 ppm seconds 1000.0) (:correction-ms drift))) 1.0))
            (assert (> (count xs) 250))
            (assert (every? #(= :ok (:status %)) xs))
            (assert (<= 0.8 (:min-confidence data)))
            (assert (< (:max-pitch-error-hz data) 1.0)))
        (do (assert (= :out-of-bound (:state drift)))
            (assert (false? (:timing-valid? status)))
            (assert (< (count xs) 5)))))))
(shutdown-agents)
