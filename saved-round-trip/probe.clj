(require '[clojure.java.io :as io]
         '[clojure.test :as test :refer [deftest is testing]]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.routing :as routing]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])

(def source "audio/kick-rms")
(def notes [[0.0 0.0] [0.64 1.0] [0.94 0.0] [1.64 0.8] [1.94 0.0]
            [2.64 0.95] [2.94 0.0] [3.64 0.72] [3.94 0.0]])
(def capture-start 5000.0)
(def capture-change 6000.0)
(def capture-end 6800.0)
(def target-frame-ms 2.5)
(def origin {:adapter :repl :session-id "saved-grid-probe"})

(defn input-model [bpm]
  (let [patch {:version 1 :id :saved-grid-probe :revision 1
               :sources {source {:kind :audio :range [0.0 1.0] :timeout {:beats 16}}}
               :destinations {:wash {:cue-id :chorus-wash :param :level :range [0.0 1.0] :base 0.0 :combine :max}}
               :routes [{:id :saved-kick-to-level :source source :destination :wash}]}]
    (-> (passage/model bpm)
        (routing/save patch 0.0)
        (routing/set-enabled true 0.0))))

(defn command! [rt time-ms payload]
  (let [reply (show/submit! rt :command (assoc payload :source origin))]
    (show/tick! rt time-ms)
    (let [ack (deref reply 5000 nil)]
      (is (= :accepted (:status ack)) (pr-str [payload ack]))
      ack)))

(defn source-time [beat]
  (if (< beat 2.0)
    (+ capture-start (* beat 500.0))
    (+ capture-change (* (- beat 2.0) 400.0))))

(defn capture-and-restore [backup]
  (let [source-model (-> (input-model 120.0)
                         (assoc :time-ms capture-start)
                         (update :transport assoc :time-ms capture-start))
        rt (show/create-runtime {:model source-model :workers 1 :workspace-options nil
                                 :live-runs {:record-id "saved-grid"}})
        restored (show/create-runtime {:workers 1 :workspace-options nil})
        features! (:features! (show/audio-callbacks rt))]
    (try
      (let [writer (recorder/attach-run! rt {:id "swung-live-grid" :launch-command-id "grid-launch"})
            _ (features! {:time-ms capture-start :kick-rms 0.0})
            launch (command! rt capture-start {:op :cue/launch :command-id "grid-launch" :cue-id :chorus-wash
                                               :launch {:mode :persistent :params {:level 0.0}}})
            capture! (fn [[beat value]]
                       (let [at (source-time beat)]
                         (features! {:time-ms at :kick-rms value})
                         (show/tick! rt at)))]
        (doseq [sample (take-while #(< (first %) 2.0) (rest notes))] (capture! sample))
        (command! rt capture-change {:op :transport/set :transport {:bpm 150.0}})
        (doseq [sample (drop-while #(< (first %) 2.0) notes)] (capture! sample))
        (command! rt capture-end {:op :instance/end :instance-id (:instance-id launch) :force? true})
        (features! {:time-ms 6900.0 :kick-rms 0.99})
        (show/tick! rt 6900.0)
        (let [bundle (recorder/finish! writer)
              recording (:recording bundle)
              rows (:rows (tracks/track bundle source))
              stored (recorder/store! rt bundle)]
          (show/tick! rt 6950.0)
          (is (= :accepted (:status (deref stored 10000 nil))))
          (is (= [120.0 150.0] (mapv :bpm (:tempo recording))))
          (is (= (count notes) (count rows)))
          (is (= (mapv second notes) (mapv #(nth % 2) rows)))
          (is (every? #(< % 1e-8) (map #(abs (- (first %1) (first %2))) notes rows)))
          (is (= ["saved-grid.1" "0:1"] ((juxt :take-id :instance-id) (:attached-to recording))))
          (is (false? (:truncated? recording)))
          (spit backup (show/export-show-source rt))
          (let [import (show/submit! restored :import {:source (slurp backup)})]
            (show/tick! restored 0.0)
            (is (= :accepted (:status (deref import 5000 nil))))
            (let [loaded (recorder/bundle restored "swung-live-grid")]
              (is (= bundle loaded))
              {:fresh bundle :restored (tracks/validate-bundle loaded)
               :capture {:rows rows :tempo (:tempo recording) :take (:attached-to recording)
                         :track-hash (get-in recording [:tracks source]) :backup-bytes (.length backup)}}))))
      (finally (show/stop! restored) (show/stop! rt)))))

(defn target-passage []
  (let [launch {:beat 0.0 :label "Launch the saved kick wash"
                :command {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent :params {:level 0.0}}}}
        faster {:beat 0.62 :label "Faster before first kick"
                :command {:op :transport/set :transport {:bpm 180.0}}}
        slower {:beat 2.62 :label "Slower before third kick"
                :command {:op :transport/set :transport {:bpm 70.0}}}]
    (assoc (passage/concert 885 :b {:sections [(assoc (first passage/concert-sections) :bars 1)] :agent-lag-beats 32})
           :bpm 124.0 :routes {} :onsets [] :levels []
           :gestures [launch faster slower]
           :stops [{:beat 0.82 :hold-ms 45.0} {:beat 2.82 :hold-ms 60.0}])))

(defn run-grid [bundle]
  (rehearsal/run-take (target-passage)
                      {:model (input-model 124.0) :max-frames 1600 :frame-ms target-frame-ms
                       :signal-tracks bundle
                       :signal-grid {:track-id source :from 0.0 :to 4.0 :interpolation :hold}}))

(defn onsets [frames]
  (into [] (keep (fn [[prior next]]
                   (when (and (empty? (:lit prior)) (seq (:lit next))) (:beat next))))
        (partition 2 1 (cons {} frames))))

(defn clock-rate [frames at]
  (let [[one two] (take 2 (drop-while #(< (:beat %) at) frames))]
    (/ (* (- (:beat two) (:beat one)) 60000.0) target-frame-ms)))

(defn expected-lit [beat]
  (boolean (some (fn [from] (and (<= from (+ beat 1e-8)) (< (+ beat 1e-8) (inc (long from)))))
                 (map first (filter (comp pos? second) notes)))))

(def output-directory (io/file (first *command-line-args*)))

(deftest saved-cue-take-retains-the-grid-under-a-different-tempo-map
  (let [{:keys [fresh restored capture]} (capture-and-restore (io/file output-directory "saved-show.transit"))
        original (run-grid fresh)
        replay (run-grid restored)
        frames (:frames replay)
        grid (get-in replay [:signal-replay :grid])
        played (onsets frames)
        expected (mapv first (filter (comp pos? second) notes))
        errors (mapv #(abs (- %1 %2)) expected played)
        tempo-rates (mapv #(clock-rate frames %) [0.3 1.2 3.1])
        holds (->> frames (partition-by :playing?) (filter (comp false? :playing? first)))
        hold-packets (mapv #(count (set (map (juxt :beat :dmx-hash) %))) holds)
        mismatches (into [] (filter #(not= (expected-lit (:beat %)) (boolean (seq (:lit %))))) frames)
        packets (mapv :dmx-hash frames)
        report {:capture capture :grid grid :onsets played :errors errors :rates tempo-rates
                :frames (count frames) :packet-vector packets :hold-frames (mapv count holds)
                :hold-packets hold-packets :oracle-mismatches (mapv :beat mismatches)
                :same-digests (= packets (mapv :dmx-hash (:frames original)))}]
    (spit (io/file output-directory "replay.edn") (pr-str report))
    (prn (dissoc report :packet-vector :grid :oracle-mismatches))
    (is (= (get-in original [:signal-replay :grid]) grid))
    (is (= 12 (:division grid)))
    (is (= (count expected) (count played)))
    (is (every? #(< % (/ 1.0 96.0)) errors))
    (is (every? #(< % 1e-7) (map #(abs (- %1 %2)) tempo-rates [124.0 180.0 70.0])))
    (is (= {:stop 2 :play 2} (frequencies (map :op (:transport replay)))))
    (is (= [:accepted :accepted] (mapv :status (filter #(= :transport/set (:op %)) (:gestures replay)))))
    (is (every? #(= :accepted (:status %)) (:transport replay)))
    (is (= [1 1] hold-packets))
    (is (every? #(seq (:lit (first %))) holds))
    (is (= [] (mapv #(select-keys % [:beat :playing? :lit]) (take 12 mismatches))))
    (is (:same-digests report))))

(let [result (test/run-tests 'user)]
  (shutdown-agents)
  (System/exit (if (test/successful? result) 0 1)))
