(require '[afterglow.render.frame :as frame]
         '[afterglow.runtime.replay :as replay]
         '[clojure.data.json :as json]
         '[clojure.test :as test]
         '[tolglow.automation.prediction-test]
         '[tolglow.show :as show])

(let [run (ns-resolve 'tolglow.automation.prediction-test 'one-bar-run)
      predict show/hypothetical-frame
      all-forecasts (atom nil)
      output-path (first *command-line-args*)
      counters (ref test/*initial-report-counters*)
      inspected
      (binding [test/*report-counters* counters]
        (with-redefs [show/hypothetical-frame
                      (fn [runtime cues {:keys [offsets] :as opts}]
                        (let [output (predict runtime cues opts)]
                          (when (and (nil? @all-forecasts) (= 16 (count offsets)))
                            (reset! all-forecasts
                                    (mapv (fn [tick]
                                            (get-in (frame/portable-frame
                                                      (predict runtime cues {:offsets (subvec offsets 0 tick)}))
                                                    [:universes 1]))
                                          (range 17))))
                          output))]
          (:samples (run :inspect))))
      untouched (:samples (run :untouched))
      launched (binding [test/*report-counters* counters] (:samples (run :launch)))
      rows (mapv (fn [index without preview actual]
                   {:beat_offset (/ index 4.0) :time_ms (+ 125 (* 125 index))
                    :without_launch (:packet without) :forecast preview :real_launch (:packet actual)
                    :packet_digest (replay/digest (:packet actual))
                    :model_digest_without_launch (:digest without)
                    :model_digest_after_inspection (:digest (nth inspected index))
                    :seed (:seed (:rng actual)) :waveform_value (:lfo actual) :effect_phase (:phase actual)})
                 (range) untouched @all-forecasts launched)]
  (assert (and (zero? (:fail @counters)) (zero? (:error @counters))))
  (assert (= 17 (count rows)))
  (assert (= inspected untouched))
  (assert (= (mapv :real_launch rows) (mapv :forecast rows)))
  (spit output-path
        (json/write-str {:tolglow "f6aea8b253be8fcd00cfed843b3897f51cfe5efa"
                         :afterglow "b191f62a1a4f48bf97af9c85d461fa2254aa32e6"
                         :java (System/getProperty "java.version") :bpm 120 :rows rows
                         :inspection_matches_untouched true :full_packets_match true}))
  (println "Captured and compared" (count rows) "complete universe packets at each side of the replay."))
(shutdown-agents)
