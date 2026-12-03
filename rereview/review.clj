(require '[clojure.java.io :as io]
         '[clojure.test :as test]
         '[tolglow.demo :as demo]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.routing :as routing]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.grid :as grid]
         '[tolglow.signal-tracks.recorder :as recorder]
         '[tolglow.transit :as wire])

(def source-id "audio/kick-rms")

(defn input-model [bpm]
  (-> (passage/model bpm)
      (routing/save {:version 1 :id :review-routing :revision 1
                     :sources {source-id {:kind :audio :range [0.0 1.0] :timeout {:beats 16}}}
                     :destinations {:wash {:cue-id :chorus-wash :param :level :range [0.0 1.0] :base 0.0 :combine :max}}
                     :routes [{:id :kick-to-wash :source source-id :destination :wash}]} 0.0)
      (routing/set-enabled true 0.0)))

(defn record-input [samples]
  (let [rt (show/create-runtime {:model (input-model 124.0) :workers 1 :workspace-options nil})]
    (try
      (let [features! (:features! (show/audio-callbacks rt))
            capture (recorder/attach! rt {:id "review-seam" :attached-to {:kind :rehearsal-take}})]
        (doseq [[beat level] samples]
          (let [at (* beat (/ 60000.0 124.0))]
            (features! {:time-ms at :kick-rms level})
            (show/tick! rt at)))
        (recorder/finish! capture))
      (finally (show/stop! rt)))))

(defn review-passage [bpm bars cue]
  (let [section (assoc (first passage/concert-sections) :bars bars)]
    (assoc (passage/concert 1729 :b {:sections [section] :agent-lag-beats 32})
           :bpm bpm :routes {} :onsets [] :levels [] :stops []
           :gestures [{:beat 0.0 :label "Launch the review wash"
                       :command {:op :cue/launch :cue-id cue :launch {:mode :persistent :params {:level 0.0}}}}])))

(defn run-grid [p bundle options]
  (rehearsal/run-take p {:model (input-model (:bpm p)) :max-frames 1600
                         :frame-ms (/ 60000.0 124.0 96.0) :signal-tracks bundle
                         :signal-grid (merge {:track-id source-id :from 0.0 :to 4.0 :loop? true} options)}))

(defn report [check value] (prn {:check check :result value}) (flush))

(let [now [[0.0 0.0] [0.5 1.0] [1.0 0.0] [1.5 0.8] [2.0 0.0] [2.5 0.0] [3.0 1.0] [3.5 0.0]]
      bundle (record-input now)
      p (-> (review-passage 124.0 2 :chorus-wash)
            (assoc :stops [{:beat 0.49 :hold-ms 150.0} {:beat 2.98 :hold-ms 120.0}])
            (update :gestures into [{:beat 0.32 :label "Faster" :command {:op :transport/set :transport {:bpm 180.0}}}
                                    {:beat 2.22 :label "Slower" :command {:op :transport/set :transport {:bpm 70.0}}}]))
      take (run-grid p bundle {})
      expected (fn [beat] (let [beat (mod (+ beat 1e-8) 4.0)]
                           (or (<= 0.5 beat 0.999999999) (<= 1.5 beat 1.999999999) (<= 3.0 beat 3.499999999))))
      mismatches (into [] (filter (fn [frame] (not= (boolean (seq (:lit frame))) (boolean (expected (:beat frame)))))) (:frames take))
      stopped (partition-by :playing? (:frames take))
      stopped (filter (comp false? :playing? first) stopped)]
  (report :tempo-and-pauses {:frames (count (:frames take)) :mismatches (mapv #(select-keys % [:t :beat :lit :playing?]) (clojure.core/take 8 mismatches))
                            :mismatch-count (count mismatches)
                            :hold-counts (mapv count stopped)
                            :hold-packets (mapv #(count (set (map (juxt :beat :dmx-hash) %))) stopped)
                            :tempo-receipts (filterv #(= :transport/set (:op %)) (:gestures take))
                            :pause-receipts (:transport take)})
  (report :ordinary-loop-seam (into [] (comp (filter #(< 3.96 (:beat %) 4.06))
                                             (map #(select-keys % [:beat :lit :dmx-hash]))) (:frames take))))

(let [samples [[0.0 0.0] [3.875 0.0] [3.98 1.0] [4.1 0.0]]
      bundle (record-input samples)
      options {:track-id source-id :from 0.0 :to 4.0 :loop? true}
      late-edge (try
                  {:status :accepted :grid (grid/receipt (grid/prepare bundle options))}
                  (catch clojure.lang.ExceptionInfo error
                    {:status :rejected :message (ex-message error) :details (ex-data error)}))
      real-path (try
                  (let [take (run-grid (review-passage 124.0 2 :chorus-wash) bundle {})]
                    (let [frames (:frames take)
                          at-frame (into {} (map (fn [{:keys [beat lit]}] [(Math/round (* 96.0 beat)) (boolean (seq lit))])) frames)
                          early (filterv #(and (< (:beat %) 3.97) (seq (:lit %))) frames)]
                      {:status :accepted :frames (count frames)
                       :unexpected-early-packets (count early)
                       :first-early (some-> early first :beat)
                       :pickup-and-downbeat (mapv at-frame [1 47 48 200 382 383 384 385])}))
                  (catch clojure.lang.ExceptionInfo error
                    {:status :rejected :message (ex-message error) :details (ex-data error)}))]
  (report :late-loop-edge {:captured-beats (mapv first (:rows (tracks/track bundle source-id)))
                          :distance-to-equivalent-grid-beat (- 4.0 3.98)
                          :distance-to-last-32nd-anchor (- 3.98 3.875)
                          :grid late-edge :actual-rehearsal real-path}))

(let [bundle (record-input [[0.0 0.1] [0.5 0.0] [2.0 0.0] [3.98 1.0] [4.1 0.0]])
      options {:track-id source-id :from 0.0 :to 4.0 :loop? true}
      lane (grid/prepare bundle options)
      straight (grid/prepare bundle (assoc options :groove? false))
      value-at (fn [lane at] (nth (:row (grid/replay-row lane at 0.0)) 2))
      beats [0.0 0.25 0.5 3.97 3.98 4.0 4.5 7.97 7.98]]
  (report :nonzero-cold-entry {:beats beats :groove (mapv #(value-at lane %) beats)
                               :straight (mapv #(value-at straight %) beats)}))

(defn legacy-fixture [mode]
  (wire/decode (slurp (io/resource (str "tolglow/signal_tracks/version-one-" (name mode) ".transit.json")))))

(defn raw-replays []
  (into {}
        (for [mode [:ordered :beat]
              :let [bundle (legacy-fixture mode)
                    initial-tempo (first (get-in bundle [:recording :tempo]))
                    model (update (demo/model) :transport merge (select-keys initial-tempo [:bpm :beat :playing? :time-ms]))
                    p (review-passage (get-in model [:transport :bpm]) 1 :ember)
                    take (rehearsal/run-take p {:model model :signal-tracks bundle :frame-ms 25.0 :max-frames 160})]]
          [mode {:packets (mapv :dmx-hash (:frames take))
                 :receipt (:signal-replay take) :gestures (mapv #(select-keys % [:op :status :value :accepted-beat]) (:gestures take))}])))

(let [candidate (raw-replays)]
  (load-file (System/getenv "TOLGLOW_1067_BASE_REHEARSAL"))
  (let [base (raw-replays)]
    (report :old-raw-replays (into {} (for [mode [:ordered :beat]
                                          :let [{:keys [packets receipt gestures]} (candidate mode)]]
                                      [mode {:same (= (base mode) (candidate mode)) :packets (count packets)
                                             :delivered (count (:delivered receipt)) :undelivered (:undelivered receipt)
                                             :accepted (count (filter #(= :accepted (:status %)) gestures))}])))))
(shutdown-agents)
