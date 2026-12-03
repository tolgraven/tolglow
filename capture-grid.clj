(require '[clojure.data.json :as json]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.signal-tracks :as tracks])

(load-file "test/tolglow/recorded_signal_grid_test.clj")

(let [fixture #(deref (ns-resolve 'tolglow.recorded-signal-grid-test %))
      source (fixture 'source)
      notes (fixture 'notes)
      record (fixture 'record-kick)
      run-grid (fixture 'run-grid)
      lit-onsets (fixture 'lit-onsets)
      single-bar (fixture 'single-bar)
      kick-model (fixture 'kick-model)
      bundle (record notes)
      target-tempos [70.0 124.0 180.0]
      takes (mapv #(run-grid bundle % {}) target-tempos)
      straight (run-grid bundle 124.0 {:groove? false})
      original (mapv first (filter (comp pos? second) notes))
      onsets (mapv (comp lit-onsets :frames) takes)
      errors (mapv (fn [hits] (mapv #(abs (- %1 %2)) hits original)) onsets)
      packets (mapv #(mapv :dmx-hash (:frames %)) takes)
      loop-options {:model (kick-model 124.0) :max-frames 768 :frame-ms (/ 60000.0 124.0 96.0)
                    :signal-tracks bundle :signal-grid {:track-id source :from 0.0 :to 4.0 :loop? true}}
      looped (rehearsal/run-take (assoc-in (single-bar 124.0) [:sections 0 :bars] 2) loop-options)
      paused (rehearsal/run-take (assoc (single-bar 124.0) :stops [{:beat (/ 61.0 96.0) :hold-ms 150}]) loop-options)
      hold (filterv (comp false? :playing?) (:frames paused))
      report {:source-notes notes
              :source-recording (:id (:recording bundle))
              :rows-in-recording (count (:rows (tracks/track bundle source)))
              :grid (get-in (first takes) [:signal-replay :grid])
              :normal-takes (mapv (fn [tempo take hits offsets]
                                    {:bpm tempo :onsets hits :error-beats offsets
                                     :frames (mapv (juxt :beat :brightness :dmx-hash) (:frames take))})
                                  target-tempos takes onsets errors)
              :no-groove (lit-onsets (:frames straight))
              :equal-packet-vectors? (apply = packets)
              :loop-packets-match? (apply = (mapv vec (partition 384 (map :dmx-hash (:frames looped)))))
              :paused-frames (count hold)
              :paused-beats (vec (distinct (map :beat hold)))
              :paused-packets (vec (distinct (map :dmx-hash hold)))}]
  (assert (:equal-packet-vectors? report))
  (assert (:loop-packets-match? report))
  (assert (and (>= (count hold) 20) (= 1 (count (:paused-packets report)))))
  (assert (every? #(< % (/ 1.0 96.0)) (mapcat identity errors)))
  (spit (first *command-line-args*) (json/write-str report))
  (println "Captured" (mapv (comp count :frames) takes) "packets at" target-tempos "BPM")
  (println "Grid" (select-keys (:grid report) [:division :step-beats :max-error-beats]))
  (println "Max applied timing error" (apply max (mapcat identity errors)) "beat")
  (println "Loop packets match. The paused transport held" (count hold) "frames.")
  (shutdown-agents))
