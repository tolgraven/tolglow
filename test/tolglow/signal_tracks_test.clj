(ns tolglow.signal-tracks-test
  "Signal tracks (#885) through the real show owner with captured output:
  a #670 rehearsal take records its stems and Push writes and replays from
  them alone, a transport stop records and replays without catching up, the
  writer never delays a frame, tracks are bounded, and full backups and
  sharing packages keep or leave them out."
  (:require [afterglow.runtime.executor :as executor]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.demo :as demo]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.integrations.live-devices :as live-devices]
            [tolglow.persistence :as persistence]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.repl.sessions :as repl-sessions]
            [tolglow.routing :as routing]
            [tolglow.show :as show]
            [tolglow.show.recovery :as recovery]
            [tolglow.signal-tracks :as signal-tracks]
            [tolglow.signal-tracks.gesture-curve :as gesture-curve]
            [tolglow.signal-tracks.recorder :as recorder]
            [tolglow.stems :as stems]
            [tolglow.transit :as wire])
  (:import (java.util.concurrent CountDownLatch)))

(def frame-ms 125.0)

(def recorded-take
  (delay (rehearsal/run-take (passage/concert 670 :b) {:record-signals? true})))

(defn- digests [take] (mapv :dmx-hash (:frames take)))

(defn- frames [take] (mapv #(dissoc % :t) (:frames take)))

(defn- control-passage [param values]
  (let [section (assoc (first passage/concert-sections) :bars 1)
        launch {:beat 0.0 :label "Launch chorus wash"
                :command {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent}}}
        writes (map (fn [beat value]
                      {:beat beat :label "Set chorus wash parameter"
                       :command {:op :param/set :param param :value value}
                       :select {:cue-id :chorus-wash}})
                    [0.375 0.5] values)]
    (assoc (passage/concert 670 :b {:sections [section] :agent-lag-beats 8})
           :routes {} :onsets [] :levels [] :gestures (into [launch] writes))))

(deftest a-rehearsal-take-with-stems-and-push-gestures-writes-signal-tracks
  (let [{:keys [recording] :as bundle} (:signal-tracks @recorded-take)]
    (is (= #{"event/stem/kick/onset" "event/stem/snare/onset" "stem/bass/level" "stem/bass/onset"
             "control/push-3/chorus-wash/level@push-3-rehearsal" "control/push-3/sweep/span@push-3-rehearsal"}
           (set (keys (:tracks recording)))))
    (is (= {:kind :rehearsal-take :passage :concert :take :b :seed 670} (:attached-to recording)))
    (is (= [{:beat 0.0 :time-ms 0.0 :bpm 120.0 :playing? true :epoch 0}] (:tempo recording)) "one tempo segment at 120 BPM")
    (is (false? (:truncated? recording)))
    (is (= bundle (signal-tracks/validate-bundle bundle)) "every track matches its content hash")
    (testing "each source keeps its kind, unit, range and rows of beat, time, value and confidence"
      (let [kick (signal-tracks/track bundle "event/stem/kick/onset")
            bass (signal-tracks/track bundle "stem/bass/level")
            grab (signal-tracks/track bundle "control/push-3/chorus-wash/level@push-3-rehearsal")
            onsets (filter #(= :kick (:stem %)) (:onsets (passage/concert 670 :b)))]
        (is (= [:audio-event :event [0.0 1.0]] ((juxt :kind :unit :range) kick)))
        (is (= (mapv :beat onsets) (mapv #(nth % 4) (:rows kick))) "every kick onset once, at its own beat")
        (is (every? (fn [[resolved _ _ _ onset]] (= resolved (+ onset 0.25))) (:rows kick))
            "resolved by the frame after the capture block that carried it")
        (is (= [:audio :normalized [0.0 1.0] {:signal :stem/level :stem :bass :transport :audio}]
               ((juxt :kind :unit :range :address) bass)))
        (is (= (count (:levels (passage/concert 670 :b))) (count (:rows bass))))
        (is (= [{:beat 42.25 :time-ms 21125.0 :value 0.35 :confidence 1.0
                 :instance-id (:target (first (filter #(= :param/set (:op %)) (:gestures @recorded-take))))}]
               (mapv #(signal-tracks/row-map grab %) (:rows grab)))
            "the Push grab of the chorus level, on the frame that applied it, with the instance it addressed")))))

(deftest replaying-a-take-with-its-tracks-as-the-only-signal-input-reproduces-its-output
  (let [bundle (:signal-tracks @recorded-take)
        replay (rehearsal/run-take (passage/concert 670 :b) {:signal-tracks bundle})
        without (rehearsal/run-take (rehearsal/signal-input-passage (passage/concert 670 :b)))]
    (is (= (digests @recorded-take) (digests replay)) "every frame's output digest")
    (is (= (frames @recorded-take) (frames replay)) "every frame's instances, parameters, light and beat")
    (is (not= (digests @recorded-take) (digests without)) "without the tracks the take is not reproduced")
    (is (zero? (get-in replay [:signal-replay :undelivered])))
    (is (= (reduce + (map (comp count :rows) (vals (:tracks bundle)))) (count (get-in replay [:signal-replay :delivered]))))
    (is (every? (fn [[_ recorded replayed]] (< (Math/abs (- recorded replayed)) 1e-9)) (get-in replay [:signal-replay :delivered]))
        "each row is resolved by the frame whose beat it was recorded at")
    (is (= [:accepted :accepted] (keep #(when (re-find #"^Signal track" (:label %)) (:status %)) (:gestures replay))))))

(deftest unpaced-takes-evaluate-effects-without-the-live-worker-deadline
  (let [p (control-passage :level [0.7 0.35])
        timed-mappings (atom 0)]
    (with-redefs [executor/map-work (fn [_ _ jobs]
                                     (when (seq jobs)
                                       (swap! timed-mappings inc)
                                       (throw (ex-info "Timed worker unavailable" {:type ::executor/timeout})))
                                     [])]
      (let [take (rehearsal/run-take p {:record-signals? true})
            replay (rehearsal/run-take p {:signal-tracks (:signal-tracks take)})]
        (is (zero? @timed-mappings))
        (is (some (comp seq :lit) (:frames take)))
        (is (= {} (:status take) (:status replay)))
        (is (= (digests take) (digests replay)))))))

(defn- run-with-rehearsal-worker-deadline [at-ms run]
  (let [tick! show/tick!
        map-work executor/map-work
        fault-tick? (volatile! false)
        injected? (volatile! false)
        committed (volatile! nil)
        take (with-redefs [executor/map-work
                           (fn [pool f jobs]
                             (if (and @fault-tick? (not @injected?) (seq jobs))
                               (let [blocked (CountDownLatch. 1)]
                                 (vreset! injected? true)
                                 (try
                                   (map-work (assoc pool :timeout-ms 500) (fn [job] (.await blocked) (f job)) jobs)
                                   (finally (.countDown blocked))))
                               (map-work pool f jobs)))
                           show/tick!
                           (fn [runtime t & [slot]]
                             (vreset! fault-tick? (= at-ms t))
                             (let [result (tick! runtime t slot)]
                               (when @fault-tick?
                                 (vreset! committed @(:state runtime)))
                               result))]
               (run))]
    [take @committed]))

(deftest a-render-deadline-preserves-the-following-signal-replay-rows
  (let [p (control-passage :level [0.7 0.35])
        bundle (:signal-tracks (rehearsal/run-take p {:record-signals? true}))
        [replay {:keys [model status]}]
        (run-with-rehearsal-worker-deadline 250.0 #(rehearsal/run-take p {:signal-tracks bundle :worker-timeout-ms 500}))
        {:keys [delivered undelivered]} (:signal-replay replay)
        track "control/push-3/chorus-wash/level@push-3-rehearsal"]
    (is (= ::executor/timeout (get-in status [:error :details :type])))
    (is (= 125.0 (:time-ms model)))
    (is (= [0.5 250.0] ((juxt :beat :time-ms) (:transport model))))
    (is (= [[track 0.75 0.75] [track 0.75 0.75]] delivered))
    (is (zero? undelivered))
    (is (= [:accepted :accepted]
           (mapv :status (filter #(= (str "Signal track " track) (:label %)) (:gestures replay)))))))

(deftest a-render-deadline-preserves-recording-positions-and-input-timestamps
  (let [p (assoc (control-passage :level [0.7 0.35])
                 :onsets [{:beat 0.125 :stem :kick}]
                 :levels [{:beat 0.125 :stem :bass :level 0.45}])
        [{bundle :signal-tracks} {:keys [model status]}]
        (run-with-rehearsal-worker-deadline 250.0 #(rehearsal/run-take p {:record-signals? true :worker-timeout-ms 500}))
        track #(signal-tracks/track bundle %)
        onset (track "event/stem/kick/onset")
        level (track "stem/bass/level")
        writes (track "control/push-3/chorus-wash/level@push-3-rehearsal")
        beat-times (fn [track] (mapv #(subvec % 0 2) (:rows track)))
        positions (fn [track] (mapv #(subvec % 1) (:row-order track)))]
    (is (= ::executor/timeout (get-in status [:error :details :type])))
    (is (= 125.0 (:time-ms model)))
    (is (= [0.5 250.0] ((juxt :beat :time-ms) (:transport model))))
    (is (= 1 (count (get-in bundle [:recording :tempo]))))
    (is (= [[0.5 125.0]] (beat-times onset) (beat-times level)))
    (is (= [[0.75 375.0] [0.75 375.0]] (beat-times writes)))
    (is (= [[0 0.5]] (positions onset) (positions level)))
    (is (= [[0 0.75] [0 0.75]] (positions writes)))))

(deftest replay-applies-distinct-writes-on-one-track-at-the-same-beat
  (let [passage (control-passage :level [0.7 0.35])
        take (rehearsal/run-take passage {:record-signals? true})
        bundle (:signal-tracks take)
        id (get-in bundle [:recording :id])
        track-id "control/push-3/chorus-wash/level@push-3-rehearsal"
        rt (show/create-runtime {:workers 1 :workspace-options nil})
        restored (show/create-runtime {:workers 1 :workspace-options nil})]
    (try
      (let [put (recorder/store! rt bundle)]
        (show/tick! rt 0.0)
        (is (= :accepted (:status (deref put 5000 nil)))))
      (let [restore (show/submit! restored :import {:source (show/export-show-source rt)})]
        (show/tick! restored 0.0)
        (is (= :accepted (:status (deref restore 5000 nil)))))
      (let [parsed (recorder/bundle restored id)
            rows (:rows (signal-tracks/track parsed track-id))
            replay (rehearsal/run-take passage {:signal-tracks parsed})
            receipts (filter #(= (str "Signal track " track-id) (:label %)) (:gestures replay))]
        (is (= bundle parsed))
        (is (= [0.75 0.75] (mapv first rows)))
        (is (= [[0.7 :accepted] [0.35 :accepted]] (mapv (juxt :value :status) receipts)))
        (is (= (frames take) (frames replay))))
      (finally (show/stop! restored) (show/stop! rt)))))

(deftest replay-preserves-an-integer-parameter-write
  (let [effects (mapv (fn [effect]
                        (if (= :chorus-wash (:id effect))
                          (-> effect
                              (assoc-in [:params :level-step] {:type :integer :default 1 :bounds [0 1]})
                              (update-in [:outputs :dimmer]
                                         (fn [level] {:op :multiply :args [level {:op :param :key :level-step}]})))
                          effect))
                      passage/rehearsal-effects)
        passage (control-passage :level-step [0])
        track-id "control/push-3/chorus-wash/level-step@push-3-rehearsal"]
    (with-redefs [passage/rehearsal-effects effects]
      (let [take (rehearsal/run-take passage {:record-signals? true})
            bundle (:signal-tracks take)
            replay (rehearsal/run-take passage {:signal-tracks bundle})
            track (signal-tracks/track bundle track-id)
            rows (:rows track)
            receipts (fn [take] (filter #(= (str "Signal track " track-id) (:label %)) (:gestures take)))
            with-track (fn [hash track]
                         {:recording (-> (:recording bundle)
                                         (assoc :signal-tracks/version 1)
                                         (dissoc :max-rows)
                                         (assoc-in [:tracks track-id] hash))
                          :tracks {hash track}})
            ;; The archived producer used the Double row below for this same
            ;; accepted command. Keep the digest emitted by that producer.
            archived-track (assoc-in (dissoc track :row-order) [:rows 0 2] 0.0)
            archived (with-track "sha256:7dc3ab582a005e29b50c899070f11ede4ad87ccc3bff4a00578519821805b926"
                                 archived-track)
            archived-replay (rehearsal/run-take passage {:signal-tracks archived})
            rejected-track (assoc archived-track :rows [(assoc (first rows) 2 0.25)
                                                        (assoc (first rows) 2 9007199254740992.0)])
            rejected-replay (rehearsal/run-take passage
                                               {:signal-tracks (with-track (signal-tracks/content-hash rejected-track)
                                                                            rejected-track)})]
        (is (= [0] (mapv #(nth % 2) rows)))
        (is (= [[:accepted 0]] (mapv (juxt :status :value) (receipts replay))))
        (is (= [[:accepted 0]] (mapv (juxt :status :value) (receipts archived-replay))))
        (is (= (digests take) (digests replay) (digests archived-replay)))
        (is (= [[:rejected 0.25] [:rejected 9007199254740992.0]]
               (mapv (juxt :status :value) (receipts rejected-replay))))))))

(deftest across-a-transport-stop-tracks-gain-no-beats-and-the-replay-holds-and-resumes
  (let [stopped (assoc (passage/concert 670 :b) :stops [{:beat 66.0 :hold-ms 2000.0}])
        take (rehearsal/run-take stopped {:record-signals? true})
        {:keys [recording] :as bundle} (:signal-tracks take)
        [play stop resume] (:tempo recording)
        rows (mapcat :rows (vals (:tracks bundle)))
        replay (rehearsal/run-take stopped {:signal-tracks bundle})
        stopped-frames (filter #(false? (:playing? %)) (:frames take))]
    (is (= [true false true] (mapv :playing? [play stop resume])) "the stop is a tempo segment")
    (is (= (:beat stop) (:beat resume)) "beats stand still across it")
    (is (< 8 (count stopped-frames)) "two seconds of stopped frames")
    (is (= 2000.0 (- (:time-ms resume) (:time-ms stop))))
    (testing "the stop adds no row: every track has the beats it has without the stop"
      (let [plain (:signal-tracks @recorded-take)]
        (doseq [id (keys (:tracks recording))
                :let [stopped-rows (:rows (signal-tracks/track bundle id))
                      plain-rows (:rows (signal-tracks/track plain id))]]
          (is (= (mapv first plain-rows) (mapv first stopped-rows)) id)
          (is (every? (fn [[[beat t] [_ plain-t]]] (= t (if (> beat (:beat stop)) (+ plain-t 2000.0) plain-t)))
                      (map vector stopped-rows plain-rows))
              (str id ": capture times after the stop carry the hold, beats do not")))))
    (is (= (signal-tracks/beat->time-ms recording (+ (:beat stop) 1.0)) (+ (:time-ms resume) 500.0))
        "after the stop a beat maps to time from where play resumed")
    (is (= (digests take) (digests replay)))
    (let [beats (map :beat (:frames replay))
          steps (map - (rest beats) beats)]
      (is (every? #(<= -1e-9 % (+ 0.25 1e-9)) steps) "no frame catches up after the stop"))
    (is (= (count (filter #(= (:beat stop) (first %)) rows))
           (count (filter (fn [[_ _ replayed]] (= replayed (:beat stop))) (get-in replay [:signal-replay :delivered]))))
        "rows of the stop's frame are delivered once, not again on each stopped frame")))

;; ---------------------------------------------------------------------------
;; A small show with a counting stem source

(defn- harness []
  (let [rt (show/create-runtime {:model (passage/model 120) :sink {:send! (fn [_ _])} :workspace-options nil})]
    (show/tick! rt 0.0)
    (let [{:keys [saved enabled]} (stems/route-level! rt :bass :verse-wash :level)
          {:keys [receipt]} (stems/route-onset! rt :kick :kick-hit)]
      (show/tick! rt 0.0)
      (is (= [:accepted :accepted :accepted]
             (mapv #(:status (deref % 1000 nil)) [saved enabled receipt]))))
    rt))

(defn- counting-source
  "A stem level source that counts how often it is read; each read is a new value."
  []
  (let [reads (atom 0)]
    {:reads reads :read! #(/ (swap! reads inc) 1024.0)}))

(defn- play-frames!
  "Read the source once per frame and deliver it as capture would, then tick."
  [rt {:keys [read!]} from n]
  (let [callbacks (show/audio-callbacks rt)]
    (doseq [i (range from (+ from n))
            :let [t (* frame-ms (inc i))]]
      ((:features! callbacks) {:time-ms (* frame-ms i) :capture {:run-id "count"} :stems {:bass {:level (read!) :onset-count 0}}})
      (show/tick! rt t))))

(defn- counted-run [record?]
  (let [rt (harness) source (counting-source) samples (atom 0) sample parameter-sources/sample]
    (try
      (let [signals (when record? (recorder/attach! rt {:id "count" :attached-to {:kind :run-take :take-id "count"}}))]
        (with-redefs [parameter-sources/sample (fn [& args] (swap! samples inc) (apply sample args))]
          (play-frames! rt source 0 32))
        {:reads @(:reads source) :samples @samples :bundle (some-> signals recorder/finish!)})
      (finally (show/stop! rt)))))

(deftest a-counting-source-is-sampled-once-per-frame-with-recording-on-and-off
  (let [off (counted-run false) on (counted-run true)
        rows (:rows (signal-tracks/track (:bundle on) "stem/bass/level"))]
    (is (= 32 (:reads off) (:reads on)) "the source is read once per frame either way")
    (is (pos? (:samples off)))
    (is (= (:samples off) (:samples on)) "the frame's waveform sampler runs as often with recording on")
    (is (= (mapv #(/ % 1024.0) (range 1 33)) (mapv #(nth % 2) rows))
        "each value the frame resolved is recorded once, in order")))

(deftest past-its-bound-a-track-counts-what-it-dropped-and-is-truncated
  (let [rt (harness)]
    (try
      (let [signals (recorder/attach! rt {:id "bounded" :attached-to {:kind :run-take :take-id "b"} :max-rows 8})
            _ (play-frames! rt (counting-source) 0 20)
            {:keys [recording] :as bundle} (recorder/finish! signals)
            level (signal-tracks/track bundle "stem/bass/level")]
        (is (= [8 12 true] [(count (:rows level)) (:dropped level) (:truncated? level)]))
        (is (= (mapv #(/ % 1024.0) (range 1 9)) (mapv #(nth % 2) (:rows level))) "the first rows are kept")
        (is (true? (:truncated? recording))))
      (finally (show/stop! rt)))))

(deftest duplicate-attachments-and-stale-finishes-preserve-the-active-recorder
  (let [rt (harness)
        options {:id "reused" :attached-to {:kind :run-take :take-id "reused"}}
        start (promise)
        track-id "stem/bass/level"]
    (try
      (let [attachments (mapv (fn [_]
                                (future
                                  (deref start 5000 :timeout)
                                  (try
                                    (recorder/attach! rt options)
                                    (catch clojure.lang.ExceptionInfo error
                                      (:signal-tracks/error (ex-data error))))))
                              (range 2))
            _ (deliver start true)
            results (mapv #(deref % 5000 :timeout) attachments)]
        (is (= [:already-recording] (filterv keyword? results)))
        (when-let [first-recorder (first (filter map? results))]
          (play-frames! rt (counting-source) 0 2)
          (let [first-bundle (recorder/finish! first-recorder)
                next-recorder (recorder/attach! rt options)
                stale-finishes (mapv (fn [_] (future (recorder/finish! first-recorder))) (range 2))]
            (is (= [first-bundle first-bundle] (mapv #(deref % 12000 :timeout) stale-finishes)))
            (play-frames! rt (counting-source) 2 3)
            (let [next-bundle (recorder/finish! next-recorder)]
              (is (= [2 3] (mapv #(count (:rows (signal-tracks/track % track-id)))
                                 [first-bundle next-bundle])))
              (is (= next-bundle (recorder/finish! next-recorder)))))))
      (finally (show/stop! rt)))))

(deftest a-blocked-track-writer-does-not-delay-committed-frames
  (let [rt (harness) gate (java.util.concurrent.CountDownLatch. 1) entered (promise)]
    (try
      (let [signals (recorder/attach! rt {:id "blocked" :attached-to {:kind :run-take :take-id "blocked"}
                                          :queue-capacity 4
                                          :before-fold (fn [] (deliver entered true) (.await gate))})
            source (counting-source)
            ticks (future (play-frames! rt source 0 40) (show/snapshot rt) :done)]
        (is (= :done (deref ticks 20000 :blocked)) "40 frames commit while the writer is stalled")
        (is (true? (deref entered 1000 false)))
        (is (= 1 (.getCount gate)) "the writer was still stalled throughout")
        (let [{:keys [offered refused]} (recorder/progress signals)]
          (is (= 40 (+ offered refused)))
          (is (<= 35 refused) "frames the full queue refused are counted, not waited for"))
        (.countDown gate)
        (let [{:keys [recording]} (recorder/finish! signals)]
          (is (= (:refused (recorder/progress signals)) (:frames-dropped recording)))
          (is (= (:offered (recorder/progress signals)) (:frames recording)))
          (is (true? (:truncated? recording)))))
      (finally (.countDown gate) (show/stop! rt)))))

(deftest a-full-backup-keeps-the-tracks-and-a-sharing-export-only-when-selected
  (let [file (java.io.File/createTempFile "signal-tracks" ".tolglow")
        bundle (:bundle (counted-run true))
        id (get-in bundle [:recording :id])]
    (try
      (let [rt (harness)]
        (try
          (let [receipt (recorder/store! rt bundle)]
            (show/tick! rt 5000.0)
            (is (= {:status :accepted :id id :tracks 2} (deref receipt 1000 nil))))
          (is (= bundle (recorder/bundle rt id)))
          (is (= [{:id "stem/bass/level" :rows 32 :kind :audio :hash (get-in bundle [:recording :tracks "stem/bass/level"])}]
                 (mapv #(select-keys (first (filter (comp #{"stem/bass/level"} :id) (:tracks %))) [:id :rows :kind :hash])
                       (recorder/recordings rt)))
              "the REPL lists what is stored")
          (show/save-show! rt (str file))
          (testing "a sharing export names its tracks explicitly"
            (let [model (:model @(:state rt))
                  bare (signal-tracks/export-package model id)
                  chosen (signal-tracks/export-package model id {:tracks ["stem/bass/level"]})
                  hash (get-in bundle [:recording :tracks "stem/bass/level"])]
              (is (= {} (:tracks bare) (get-in bare [:recording :tracks])))
              (is (= ["stem/bass/level" "stem/bass/onset"] (get-in bare [:recording :omitted])))
              (is (= {hash (signal-tracks/track bundle "stem/bass/level")} (:tracks chosen)))
              (is (= hash (signal-tracks/content-hash (get (:tracks chosen) hash))))
              (is (= [{:track "stem/bass/level" :identifies-music? true}] (:privacy chosen))
                  "an audio-derived track can identify the music")))
          (finally (show/stop! rt))))
      (let [rt (harness)]
        (try
          (show/tick! rt 50.0)
          (is (nil? (recorder/bundle rt id)))
          (let [reply (show/load-show! rt (str file))]
            (show/tick! rt 60.0)
            (is (= :accepted (:status (deref reply 1000 ::missing)))))
          (is (= bundle (recorder/bundle rt id)) "the restored show holds the same tracks")
          (let [reply (recorder/store! rt bundle)]
            (show/tick! rt 65.0)
            (is (= :accepted (:status (deref reply 1000 nil))) "the restore prepared the byte index for further edits"))
          (let [receipt (recorder/remove! rt id)]
            (show/tick! rt 70.0)
            (is (= :accepted (:status (deref receipt 1000 nil)))))
          (is (= {:recordings {} :tracks {}} (signal-tracks/stored (:model @(:state rt)))))
          (finally (show/stop! rt))))
      (finally (io/delete-file file true)))))

;; ---------------------------------------------------------------------------
;; Pure parts

(deftest a-tampered-or-incomplete-bundle-is-refused
  (let [bundle (:bundle (counted-run true))
        [hash track] (first (:tracks bundle))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"content hash"
          (signal-tracks/validate-bundle (assoc-in bundle [:tracks hash] (update-in track [:rows 0 2] + 0.01)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"does not hold"
          (signal-tracks/validate-bundle (update bundle :tracks dissoc hash))))))

(defn- example-bundle [recording-id track-id row-count]
  (let [recording {:signal-tracks/version 1 :id recording-id :attached-to {:kind :rehearsal-take}
                   :tempo [] :show nil :frames 0 :frames-dropped 0 :tempo-dropped 0 :sources-dropped 0
                   :truncated? false}
        track {:id track-id :source :port :kind :audio :unit :normalized :range [0.0 1.0]
               :address {:signal :rms :transport :audio} :dropped 0 :truncated? false
               :rows (mapv (fn [n] [(/ n 4.0) (* n 125.0) (/ n row-count 1.0) 1.0]) (range row-count))}
        hash (signal-tracks/content-hash track)]
    {:recording (assoc recording :tracks {track-id hash}) :tracks {hash track}}))

(deftest bundle-shape-is-checked-before-content-hashes
  (let [bundle (example-bundle "example" "audio/rms" 2)
        hash (get-in bundle [:recording :tracks "audio/rms"])
        extra (:tracks (example-bundle "extra" "audio/other" 1))
        malformed [(assoc-in bundle [:recording :tempo] [{:beat 0 :time-ms 0 :bpm 0 :playing? true}])
                   (assoc-in bundle [:recording :tempo] (vec (repeat 1025 {:beat 0 :time-ms 0 :bpm 120 :playing? true})))
                   (update bundle :tracks merge extra)
                   (assoc-in bundle [:tracks hash :rows] (vec (repeat 65537 [0 0 0 1])))
                   (assoc-in bundle [:tracks hash :range] 1)]]
    (with-redefs [signal-tracks/content-hash (fn [_] (is false "Malformed data must be refused before hashing"))]
      (doseq [candidate malformed]
        (is (thrown? clojure.lang.ExceptionInfo (signal-tracks/validate-bundle candidate)))))))

(deftest version-one-digests-ignore-repl-print-settings
  (let [legacy {:id "unreferenced" :source :port :range [0 1] :rows [] :dropped 0 :truncated? false}
        track (assoc (signal-tracks/track (example-bundle "example" "audio/rms" 2) "audio/rms")
                     :metadata #:source{:name "test" :value 0})
        expected (signal-tracks/content-hash track)]
    (is (= "sha256:70b9af7e53af9786ec00310ff248190895d63c980d1b8a92b211e41be286279b"
           (signal-tracks/content-hash legacy)))
    (is (= expected
           (binding [*print-level* 1 *print-length* 1 *print-meta* true *print-dup* true
                     *print-readably* false *print-namespace-maps* false]
             (signal-tracks/content-hash (with-meta track {:origin :repl})))))))

(deftest an-archived-version-one-digest-and-portable-metadata-survive-full-restore
  ;; Digest emitted by signal-tracks/finish at 3f7f61ee using the default
  ;; printer, including the namespaced map nested inside the event template.
  (let [track-id "event/stem/kick/onset"
        hash "sha256:f7e7c637f25a0931288e9ad9db8b84eb884c313d7bbf24fc5fbe18f567aa8567"
        track {:id track-id :source :event :kind :audio-event :unit :event :range [0.0 1.0]
               :template {:type :audio/onset :source {:type :stem-analysis :id :stem/kick}
                          :capture #:archive{:clock :manual :ordinal 17}}
               :rows [[0.25 0.0 1.0 1.0 0.0]] :dropped 0 :truncated? false}
        recording {:signal-tracks/version 1 :id "archived"
                   :attached-to {:kind :rehearsal-take :take :b :captured-at #inst "2026-11-28T15:04:05.000Z"
                                 :cue-order (into clojure.lang.PersistentQueue/EMPTY [:blue :amber])}
                   :show {:show-id :main :epoch 0} :frames 1 :frames-dropped 0 :sources-dropped 0 :tempo-dropped 0
                   :tempo [{:beat 0.25 :time-ms 125.0 :bpm 120.0 :playing? true}]
                   :tracks {track-id hash} :truncated? false}
        bundle {:recording recording :tracks {hash track}}
        rt (harness)]
    (try
      (is (= bundle (signal-tracks/validate-bundle bundle)))
      (let [source (-> (show/export-show-source rt) wire/decode
                       (assoc-in [:model :extensions signal-tracks/state-key]
                                 {:recordings {"archived" recording} :tracks {hash track}})
                       wire/encode)
            reply (show/submit! rt :import {:source source})]
        (show/tick! rt 125.0)
        (is (= :accepted (:status (deref reply 5000 nil))))
        (let [restored (recorder/bundle rt "archived")]
          (is (= bundle restored))
          (is (instance? clojure.lang.PersistentQueue (get-in restored [:recording :attached-to :cue-order])))
          (let [put (recorder/store! rt restored)]
            ;; The caller can change its Date after off-owner preparation.
            (.setTime ^java.util.Date (get-in restored [:recording :attached-to :captured-at]) 0)
            (show/tick! rt 250.0)
            (is (= :accepted (:status (deref put 5000 nil))))
            (is (= bundle (recorder/bundle rt "archived"))))
          (let [summary (first (recorder/recordings rt))]
            (.setTime ^java.util.Date (get-in summary [:attached-to :captured-at]) 1)
            (is (= bundle (recorder/bundle rt "archived"))))))
      (finally (show/stop! rt)))))

(defn- version-one-fixture [layout]
  (wire/decode (slurp (io/resource (str "tolglow/signal_tracks/version-one-" (name layout) ".transit.json")))))

(defn- owner-commands! [rt t commands]
  (let [replies (mapv #(show/submit! rt :command %) commands)]
    (show/tick! rt t)
    (mapv #(deref % 5000 nil) replies)))

(defn- ember! [rt]
  (:instance-id (first (owner-commands! rt 0.0 [{:op :cue/launch :cue-id :ember}]))))

(defn- controller-write [instance-id session-id value]
  {:op :param/set :param :level :value value :instance-id instance-id
   :source {:adapter :push-3 :session-id session-id}})

(deftest operator-gesture-traces-record-each-commit-even-when-another-write-wins-the-frame
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil :recovery false})
        authority {:operator-id "push-3/trace"}
        options {:attached-to {:kind :rehearsal-take} :sources #{:control}}]
    (try
      (let [id (ember! runtime)
            ordinary (recorder/attach! runtime (assoc options :id "ordinary"))
            capture (recorder/attach! runtime (assoc options :id "gesture" :record-gestures? true))
            gesture {:instance-id id :param :level :control-id :encoder :gesture-id "accent"
                     :source {:adapter :push-3 :session-id "trace"}}
            sample (fn [sequence value] {:op :gesture/sample :sequence sequence :value value
                                          :command-id (str "accent-" sequence)})
            run! (fn [time submissions]
                   (let [replies (mapv (fn [[command trusted?]]
                                         (show/submit! runtime :command command (when trusted? authority))) submissions)]
                     (show/tick! runtime time)
                     (mapv #(deref % 5000 nil) replies)))
            overwrite {:op :param/set :instance-id id :param :level :value 0.4 :source {:adapter :automation}}
            second-gesture (assoc gesture :gesture-id "superseded")]
        (is (= [:accepted :accepted :accepted :accepted :accepted :accepted :accepted :rejected]
               (mapv :status
                     (run! 125.0 [[(merge gesture {:op :gesture/begin :temporary? true}) true]
                                  [(merge gesture (sample 1 0.25)) true]
                                  [(merge gesture (sample 2 0.25)) true]
                                  [(merge gesture (sample 3 0.55)) true]
                                  [(merge gesture (sample 3 0.55)) true]
                                  [(assoc gesture :op :gesture/cancel) true]
                                  [overwrite false]
                                  [(merge gesture (sample 4 0.35)) false]]))))
        (is (= [:accepted :accepted :accepted :accepted]
               (mapv :status
                     (run! 250.0 [[(merge second-gesture {:op :gesture/begin :temporary? true}) true]
                                  [(merge second-gesture (assoc (sample 1 0.3) :command-id "second-sample")) true]
                                  [(assoc overwrite :value 0.9) false]
                                  [(assoc second-gesture :op :gesture/cancel) true]]))))
        (doseq [[index source] [[1 {:adapter :automation}]
                                [2 {:adapter :push-3 :session-id "trace" :origin :live-playback}]]]
          (let [non-human (assoc gesture :source source :gesture-id (str "non-human-" index))]
            (is (= [:accepted :accepted :accepted]
                   (mapv :status
                         (run! (+ 250.0 (* 125.0 index))
                               [[(assoc non-human :op :gesture/begin :temporary? true) true]
                                [(assoc non-human :op :gesture/sample :sequence 1 :value 0.35) true]
                                [(assoc non-human :op :gesture/cancel) true]]))))))
        (is (= 0.9 (get-in @(:state runtime) [:model :instances id :params :level])))
        (let [bundle (wire/decode (wire/encode (recorder/finish! capture)))
              track (signal-tracks/track bundle "control/push-3/ember/level@trace")]
          (is (= bundle (signal-tracks/validate-bundle bundle)))
          (is (= #{"control/push-3/ember/level@trace"} (set (keys (get-in bundle [:recording :tracks])))))
          (is (empty? (:tracks (recorder/finish! ordinary))))
          (is (= [0.25 0.55 0.7 0.3] (mapv #(nth % 2) (:rows track))))
          (is (= [125.0 125.0 125.0 250.0] (mapv second (:rows track))))
          (is (= [0 1 2 3] (mapv first (:row-order track))))
          (is (= [:gesture/sample :gesture/sample :gesture/cancel :gesture/sample]
                 (mapv #(get-in track [:gesture-rows % 3]) (range 4))))
          (is (= track (gesture-curve/expand (gesture-curve/compact track 0.1))))))
      (finally (show/stop! runtime)))))

(deftest a-bounded-continuous-curve-replays-in-the-raw-operation-order-and-keeps-integer-steps
  (let [model (assoc-in (demo/model) [:registry :effects :ember :params :steps]
                        {:type :integer :default 0 :bounds [0 8]})
        new-runtime #(show/create-runtime {:model model :workers 1 :workspace-options nil :recovery false})
        capture-runtime (new-runtime)
        authority {:operator-id "push-3/curve"}
        times (mapv #(* 25.0 %) (range 1 65))]
    (try
      (let [id (ember! capture-runtime)
            capture (recorder/attach! capture-runtime {:id "curve" :sources #{:control} :record-gestures? true
                                                       :attached-to {:kind :rehearsal-take}})
            continuous {:instance-id id :param :level :control-id :encoder :gesture-id "curve"
                        :source {:adapter :push-3 :session-id "curve"}}
            discrete (assoc continuous :param :steps :control-id :click :gesture-id "steps")
            queue! (fn [gesture command] (show/submit! capture-runtime :command (merge gesture command) authority))
            begin (mapv #(queue! % {:op :gesture/begin}) [continuous discrete])]
        (doseq [[index time-ms] (map-indexed vector times)]
          (let [sample (queue! continuous {:op :gesture/sample :sequence (inc index)
                                           :value (+ 0.15 (* 0.009 index) (* 0.001 (Math/sin (double index))))})
                step (when (= index 10)
                       (mapv (fn [sequence value] (queue! discrete {:op :gesture/sample :sequence sequence :value value}))
                             [1 2 3] [3 7 2]))]
            (show/tick! capture-runtime time-ms)
            (is (= :accepted (:status (deref sample 5000 nil))))
            (is (every? #(= :accepted (:status (deref % 5000 nil))) step))))
        (is (every? #(= :accepted (:status (deref % 5000 nil))) begin))
        (let [raw (recorder/finish! capture)
              track (signal-tracks/track raw "control/push-3/ember/level@curve")
              steps (signal-tracks/track raw "control/push-3/ember/steps@curve")
              ratios (update track :rows #(mapv (fn [row index] (assoc row 2 (/ (inc index) 65))) % (range)))
              curve (gesture-curve/compact track 0.003)
              packed (wire/decode (wire/encode curve))
              bounded (gesture-curve/replay-bundle raw packed)
              replay! (fn [bundle]
                        (let [runtime (new-runtime)]
                          (try
                            (let [id (ember! runtime)
                                  cursor (signal-tracks/replay-start (signal-tracks/replay-cursor bundle)
                                                                     (:model @(:state runtime)))]
                              (loop [cursor cursor, times times, values [], writes []]
                                (if-let [t (first times)]
                                  (let [[entries cursor] (signal-tracks/due cursor t)
                                        commands (mapv signal-tracks/replay-command entries)
                                        result (owner-commands! runtime t commands)]
                                    (is (every? #(= :accepted (:status %)) result))
                                    (recur cursor (next times)
                                           (conj values (get-in @(:state runtime) [:model :instances id :params :level]))
                                           (into writes (map (juxt :param :value)) commands)))
                                  {:values values :writes writes :delivered (:delivered cursor)})))
                            (finally (show/stop! runtime)))))
              replayed (replay! raw)
              approximated (replay! bounded)
              errors (map #(Math/abs (double (- %1 %2))) (:values replayed) (:values approximated))]
          (is (= 67 (:delivered replayed) (:delivered approximated)))
          (is (= (mapv first (:writes replayed)) (mapv first (:writes approximated))))
          (is (= [[:steps 3] [:steps 7] [:steps 2]] (filterv #(= :steps (first %)) (:writes approximated))))
          (is (= steps (gesture-curve/expand (gesture-curve/compact steps 10))))
          (is (= ratios (gesture-curve/expand (gesture-curve/compact ratios 10))))
          (is (= (:row-order track) (:row-order (gesture-curve/expand packed))))
          (is (<= (reduce max errors) (:max-error curve) 0.003))
          (is (< (count (:knots (:track curve))) 10))
          (is (< (count (wire/encode curve)) (count (wire/encode track))))))
      (finally (show/stop! capture-runtime)))))

(deftest crossed-controller-writes-survive-transit-and-full-restore-in-committed-order
  ;; Raw bundles captured by the two different version one writers in #885.
  (let [rt (show/create-runtime {:workers 1 :workspace-options nil})
        restored (show/create-runtime {:workers 1 :workspace-options nil})]
    (try
      (let [instance (ember! rt)
            capture (recorder/attach! rt {:id "current" :attached-to {:kind :rehearsal-take}})
            writes (mapv #(controller-write instance %1 %2) ["z" "a"] [0.7 0.35])
            receipts (owner-commands! rt 125.0 writes)
            live-value #(get-in @(:state %1) [:model :instances %2 :params :level])
            current (wire/decode (wire/encode (recorder/finish! capture)))
            ordered (assoc-in (version-one-fixture :ordered) [:recording :id] "version-one-ordered")
            beat (assoc-in (version-one-fixture :beat) [:recording :id] "version-one-beat")]
        (is (= [:accepted :accepted] (mapv :status receipts)))
        (is (= 0.35 (live-value rt instance)))
        (is (= 2 (get-in current [:recording :signal-tracks/version])))
        (doseq [[i bundle] (map-indexed vector [current ordered beat])]
          (is (= bundle (signal-tracks/validate-bundle bundle)))
          (let [reply (recorder/store! rt bundle)]
            (show/tick! rt (+ 250.0 (* 125.0 i)))
            (is (= :accepted (:status (deref reply 5000 nil))))))
        (let [reply (show/submit! restored :import {:source (show/export-show-source rt)})]
          (show/tick! restored 0.0)
          (is (= :accepted (:status (deref reply 5000 nil)))))
        (doseq [[bundle next-position expected-sessions expected-value]
                [[current 125.0 ["z" "a"] (live-value rt instance)]
                 [ordered 125.0 ["z" "a"] (live-value rt instance)]
                 [beat 0.25 ["a" "z"] 0.7]]]
          (let [replay (show/create-runtime {:workers 1 :workspace-options nil})]
            (try
              (let [id (get-in bundle [:recording :id])
                    bundle' (recorder/bundle restored id)
                    instance' (ember! replay)
                    cursor (-> (signal-tracks/replay-cursor bundle')
                               (signal-tracks/replay-start (:model @(:state replay))))
                    [rows cursor] (signal-tracks/due cursor next-position)
                    commands (mapv signal-tracks/replay-command rows)
                    receipts (owner-commands! replay 125.0 commands)]
                (is (= bundle bundle') "The raw rows and their content hashes survive restore")
                (is (= expected-sessions (mapv #(get-in % [:source :session-id]) commands)))
                (is (= [:accepted :accepted] (mapv :status receipts)))
                (is (empty? (:pending cursor)))
                (is (= expected-value (live-value replay instance'))))
              (finally (show/stop! replay))))))
      (finally (show/stop! restored) (show/stop! rt)))))

(defn- pitch-route-model [bpm]
  (let [source "audio/bass-pitch-hz"
        patch {:version 1 :id :pitch :revision 1
               :sources {source {:kind :audio :range [20 180] :timeout {:beats 16}}}
               :destinations {:wash {:cue-id :chorus-wash :param :level :range [0.0 1.0] :base 0.0 :combine :max}}
               :routes [{:id :pitch-to-wash :source source :destination :wash}]}]
    (-> (passage/model bpm) (routing/save patch 0.0) (routing/set-enabled true 0.0))))

(deftest a-rehearsal-recording-replays-pitch-loss-and-reopening
  (let [source "audio/bass-pitch-hz"
        p (assoc (control-passage :level []) :levels
                 (mapv (fn [beat] {:beat beat :stem :bass :level 0.2}) [0.25 0.5 0.75 1.0]))
        model (pitch-route-model (:bpm p))
        pitch-at {125.0 {:bass-pitch-hz 60.0 :bass-pitch-confidence 0.76}
                  250.0 {:bass-pitch-hz nil :bass-pitch-confidence 0.21}
                  375.0 {:bass-pitch-hz 72.0 :bass-pitch-confidence 0.82}
                  500.0 {:bass-pitch-hz nil :bass-pitch-confidence 0.19}}
        callbacks show/audio-callbacks
        record-take (fn [model pitch-at options]
                      (with-redefs [show/audio-callbacks
                                    (fn [runtime]
                                      (update (callbacks runtime) :features!
                                              (fn [publish!]
                                                (fn [features]
                                                  (publish! (merge features (get pitch-at (:time-ms features))))))))]
                        (rehearsal/run-take p (assoc options :model model :record-signals? true))))
        take (record-take model pitch-at {})
        bundle (:signal-tracks take)
        pitch (signal-tracks/track bundle source)
        restored (wire/decode (wire/encode bundle))
        playback (rehearsal/run-take p {:model model :signal-tracks restored})
        level (fn [frame]
                (some (fn [instance] (when (= :chorus-wash (:cue-id instance)) (get-in instance [:params :level])))
                      (vals (:instances frame))))]
    (is (= [[60.0 0.76] [60.0 0.21] [72.0 0.82] [72.0 0.19]] (mapv #(subvec % 2 4) (:rows pitch))))
    (is (= #{1 3} (:closed-pitch-rows pitch)))
    (is (= 4 (count (:rows (signal-tracks/track bundle "stem/bass/level")))))
    (is (= bundle restored))
    (is (signal-tracks/valid-track? (dissoc pitch :closed-pitch-rows)))
    (is (not (signal-tracks/valid-track? (assoc pitch :closed-pitch-rows #{4}))))
    (is (= [0.25 0.0 0.325 0.0] (mapv level (subvec (:frames take) 1 5))))
    (is (= [0.25 0.0 0.325 0.0] (mapv level (subvec (:frames playback) 1 5))))
    (is (= (digests take) (digests playback)))
    (is (zero? (get-in playback [:signal-replay :undelivered])))
    (let [bounded (signal-tracks/track (:signal-tracks (record-take model pitch-at {:max-rows 1})) source)]
      (is (= 1 (count (:rows bounded))))
      (is (= 3 (:dropped bounded)))
      (is (:truncated? bounded))
      (is (empty? (:closed-pitch-rows bounded))))
    (let [model (routing/admit-audio model {:time-ms 0.0 :bass-pitch-hz 60.0 :bass-pitch-confidence 0.76})
          pitch-at (assoc pitch-at 125.0 {:bass-pitch-hz nil :bass-pitch-confidence 0.21})
          take (record-take model pitch-at {})
          bundle (:signal-tracks take)
          pitch (signal-tracks/track bundle source)
          playback (rehearsal/run-take p {:model model :signal-tracks bundle})]
      (is (= #{0 2} (:closed-pitch-rows pitch)) "the recording begins with a release of an already open gate")
      (is (= (digests take) (digests playback))))))

(deftest a-selected-live-run-keeps-its-actual-take-identity-and-replays-its-signals
  (let [start-time 5000.0
        start-beat 2.0
        p (update (control-passage :level []) :gestures
                  #(conj (mapv (fn [gesture] (update gesture :beat + start-beat)) %)
                         {:beat 3.0 :label "End chorus wash" :select {:cue-id :chorus-wash}
                          :command {:op :instance/end :force? true}}))
        model (-> (pitch-route-model (:bpm p))
                  (assoc :time-ms start-time)
                  (update :transport assoc :beat start-beat :time-ms start-time))
        outputs (atom {})
        captured (atom nil)
        rt (show/create-runtime {:model model :sink {:send! (fn [universes _] (reset! captured (update-vals universes vec)))}
                                 :live-runs {:record-id "selected"} :workers 1 :workspace-options nil})
        restored (show/create-runtime {:workers 1 :workspace-options nil})
        tick! (fn [t]
                (show/tick! rt (+ start-time t))
                (swap! outputs assoc t (hash (into (sorted-map) @captured))))
        command! (fn [command t]
                   (let [receipt (show/submit! rt :command (assoc command :source passage/push))]
                     (tick! t)
                     (deref receipt 3000 {:status :missing})))
        features! (:features! (show/audio-callbacks rt))]
    (try
      (let [capture (recorder/attach-run! rt {:id "selected.pitched" :launch-command-id "washed"})]
        (features! {:time-ms start-time :rms 0.23})
        (tick! 0.0)
        (let [launch (command! (assoc (get-in p [:gestures 0 :command]) :command-id "washed") 125.0)
              instance (:instance-id launch)]
          (is (= :accepted (:status launch)))
          (is (= :running (try (recorder/finish! capture)
                               (catch clojure.lang.ExceptionInfo error (:signal-tracks/error (ex-data error))))))
          (doseq [[t hz confidence] [[125.0 60.0 0.76] [250.0 nil 0.21] [375.0 72.0 0.82]]]
            (features! {:time-ms (+ start-time t) :bass-pitch-hz hz :bass-pitch-confidence confidence})
            (tick! (+ t 125.0)))
          (is (= :accepted (:status (command! {:op :instance/end :instance-id instance :force? true} 625.0))))
          (features! {:time-ms (+ start-time 625.0) :bass-pitch-hz 90.0 :bass-pitch-confidence 0.95})
          (tick! 750.0)
          (let [take (get-in (show/live-runs-record rt) [:takes "selected.1"])
                bundle (recorder/finish! capture)
                pitch (signal-tracks/track bundle "audio/bass-pitch-hz")
                take-digests (mapv @outputs [125.0 250.0 375.0 500.0 625.0])]
            (is (= :ended (:phase take)))
            (is (= {:kind :run-take :take-id (:take-id take) :cue-id :chorus-wash :instance-id instance
                    :start-beat 9/4 :end-beat 13/4}
                   (get-in bundle [:recording :attached-to])))
            (is (= [5 0 false] ((juxt :frames :frames-dropped :truncated?) (:recording bundle))))
            (is (= [[60.0 0.76] [60.0 0.21] [72.0 0.82]] (mapv #(subvec % 2 4) (:rows pitch))))
            (is (= #{1} (:closed-pitch-rows pitch)))
            (is (nil? (signal-tracks/track bundle "audio/rms")) "an observation that resolved before launch is outside the take")
            (is (= bundle (recorder/finish! capture)))
            (let [put (recorder/store! rt bundle)]
              (tick! 875.0)
              (is (= :accepted (:status (deref put 5000 nil)))))
            (let [restore (show/submit! restored :import {:source (show/export-show-source rt)})]
              (show/tick! restored 0.0)
              (is (= :accepted (:status (deref restore 5000 nil)))))
            (let [loaded (recorder/bundle restored "selected.pitched")
                  replay (rehearsal/run-take p {:model model :signal-tracks loaded :max-frames 5})
                  no-signals (rehearsal/run-take p {:model model :max-frames 5})]
              (is (= bundle loaded))
              (is (= 5125.0 (get-in replay [:frames 0 :t])))
              (is (= take-digests (digests replay)))
              (is (not= take-digests (digests no-signals)))
              (is (zero? (get-in replay [:signal-replay :undelivered])))))))
      (finally (show/stop! restored) (show/stop! rt)))))

(deftest a-run-recorder-stays-with-the-selected-instance-when-its-launch-id-is-reused
  (let [model (assoc-in (passage/model 120.0) [:control :history-limit] 1)
        rt (show/create-runtime {:model model :workers 1 :workspace-options nil
                                 :live-runs {:record-id "overlap" :max-takes 1}})
        command! (fn [t payload]
                   (let [receipt (show/submit! rt :command (assoc payload :source passage/push))]
                     (show/tick! rt t)
                     (deref receipt 3000 {:status :missing})))
        launch {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent}}
        write (fn [id value] {:op :param/set :instance-id id :param :level :value value})
        end (fn [id] {:op :instance/end :instance-id id :force? true})]
    (try
      (show/tick! rt 0.0)
      (let [capture (recorder/attach-run! rt {:id "overlap" :launch-command-id "selected" :max-rows 1})
            selected-id (:instance-id (command! 125.0 (assoc launch :command-id "selected")))]
        (doseq [t [250.0 375.0 500.0 625.0]]
          (is (= :accepted (:status (command! t {:op :master/set :value 1.0})))))
        (let [other-id (:instance-id (command! 750.0 (assoc launch :command-id "selected")))]
          (is (and selected-id other-id (not= selected-id other-id)))
          (is (= :accepted (:status (command! 875.0 (write other-id 0.1)))))
          (is (= :accepted (:status (command! 1000.0 (write selected-id 0.4)))))
          (is (= :accepted (:status (command! 1125.0 (write selected-id 0.6)))))
          (is (= :accepted (:status (command! 1250.0 (end other-id)))))
          (is (= :running (try (recorder/finish! capture)
                               (catch clojure.lang.ExceptionInfo error (:signal-tracks/error (ex-data error))))))
          (is (= :accepted (:status (command! 1375.0 (end selected-id)))))
          (let [bundle (recorder/finish! capture)
                track (signal-tracks/track bundle "control/push-3/chorus-wash/level@push-3-rehearsal")]
            (is (= ["overlap.1" selected-id] ((juxt :take-id :instance-id) (get-in bundle [:recording :attached-to]))))
            (is (= [[0.4 selected-id]] (mapv (fn [[_ _ value _ instance]] [value instance]) (:rows track))))
            (is (= [1 true] ((juxt :dropped :truncated?) track)))
            (is (= :accepted (:status (command! 1500.0 launch))))
            (is (nil? (get-in (show/live-runs-record rt) [:takes "overlap.1"])))
            (is (= bundle (recorder/finish! capture)) "a finished bundle outlives the bounded run record"))))
      (finally (show/stop! rt)))))

(deftest a-launch-and-end-in-one-frame-complete-the-selected-take
  (let [rt (show/create-runtime {:model (passage/model 120.0) :workers 1 :workspace-options nil
                                 :live-runs {:record-id "same-frame"}})]
    (try
      (show/tick! rt 0.0)
      (let [capture (recorder/attach-run! rt {:id "same-frame" :launch-command-id "selected"})
            launch (show/submit! rt :command {:op :cue/launch :cue-id :chorus-wash :command-id "selected"})
            end (show/submit! rt :command {:op :instance/end :instance-id "0:1" :force? true})]
        (show/tick! rt 125.0)
        (is (= [:accepted :accepted] (mapv #(-> (deref % 3000 nil) :status) [launch end])))
        (is (= ["same-frame.1" "0:1"] ((juxt :take-id :instance-id)
                                      (get-in (recorder/finish! capture) [:recording :attached-to])))))
      (finally (show/stop! rt)))))

(deftest a-run-recorder-keeps-its-end-fence-when-the-writer-refuses-the-ending-frame
  (let [rt (show/create-runtime {:model (pitch-route-model 120.0) :workers 1 :workspace-options nil
                                 :background-observers true :live-runs {:record-id "bounded" :max-takes 1}})
        entered (promise)
        release (CountDownLatch. 1)
        features! (:features! (show/audio-callbacks rt))
        command! (fn [t payload]
                   (let [reply (show/submit! rt :command payload)]
                     (show/tick! rt t)
                     (deref reply 3000 {:status :missing})))
        launch {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent}}]
    (try
      (show/tick! rt 0.0)
      (let [capture (recorder/attach-run! rt {:id "bounded.captured" :launch-command-id "bounded-launch" :queue-capacity 1
                                             :before-fold #(do (deliver entered true) (.await release))})
            id (:instance-id (command! 125.0 (assoc launch :command-id "bounded-launch")))]
        (is (deref entered 3000 false))
        (features! {:time-ms 125.0 :bass-pitch-hz 60.0 :bass-pitch-confidence 0.76})
        (show/tick! rt 250.0)
        (let [end (show/submit! rt :command {:op :instance/end :instance-id id :force? true})
              next (show/submit! rt :command launch)]
          (show/tick! rt 375.0)
          (is (= [:accepted :accepted] (mapv #(-> (deref % 3000 nil) :status) [end next]))))
        (is (= 1 (:refused (recorder/progress capture))) "the full queue refuses the ending frame")
        (.countDown release)
        (is (recorder/settle! capture))
        (features! {:time-ms 375.0 :bass-pitch-hz 90.0 :bass-pitch-confidence 0.9})
        (show/tick! rt 500.0)
        (is (nil? (get-in (show/live-runs-record rt) [:takes "bounded.1"])) "another launch on the ending frame evicts the take")
        (let [bundle (recorder/finish! capture)
              pitch (signal-tracks/track bundle "audio/bass-pitch-hz")]
          (is (= ["bounded.1" 3/4] ((juxt :take-id :end-beat) (get-in bundle [:recording :attached-to]))))
          (is (= [2 1 true] ((juxt :frames :frames-dropped :truncated?) (:recording bundle))))
          (is (= [[60.0 0.76]] (mapv #(subvec % 2 4) (:rows pitch))) "no later pitch enters the ended take")))
      (finally (.countDown release) (show/stop! rt)))))

(deftest archived-audio-replay-keeps-feature-and-pitch-confidence
  (let [recording (:recording (version-one-fixture :ordered))
        tracks (into {} (map (fn [[sequence signal value confidence range]]
                               (let [track {:id (str "audio/" (name signal))
                                            :source :port :kind :audio :unit :normalized :range range
                                            :address {:signal signal :transport :audio}
                                            :dropped 0 :truncated? false
                                            :rows (cond-> [[sequence 0 0.25 0.25 125.0 value confidence true]]
                                                    (= :bass-pitch-hz signal)
                                                    (conj [3 0 0.5 0.5 250.0 value 0.21 false]
                                                          [4 0 0.75 0.75 375.0 72.0 0.82 true]))}]
                                 [(signal-tracks/content-hash track) track])))
                     [[0 :rms 0.64 0.13 [0.0 1.0]]
                      [1 :bass-pitch-hz 60.0 0.76 [20.0 180.0]]
                      [2 :bass-pitch-confidence 0.76 0.13 [0.0 1.0]]])
        bundle (signal-tracks/validate-bundle
                {:recording (assoc recording :tracks (into {} (map (fn [[hash track]] [(:id track) hash])) tracks))
                 :tracks tracks})
        rt (show/create-runtime {:workers 1 :workspace-options nil})]
    (try
      (show/tick! rt 0.0)
      (let [cursor (signal-tracks/replay-start (signal-tracks/replay-cursor bundle) (:model @(:state rt)))
            features! (:features! (show/audio-callbacks rt))
            replay-frame! (fn [cursor time-ms]
                            (let [[rows next-cursor] (signal-tracks/due cursor time-ms)]
                              (features! (#'rehearsal/replay-features rows (- time-ms 125.0) "archived-audio" {}))
                              (show/tick! rt time-ms)
                              next-cursor))
            observation #(select-keys (get-in @(:state rt) [:model :routing :ports %]) [:value :confidence :gate?])
            cursor (replay-frame! cursor 125.0)]
        (is (= {:value 0.64 :confidence 0.13 :gate? true} (observation "audio/rms")))
        (is (= {:value 60.0 :confidence 0.76 :gate? true} (observation "audio/bass-pitch-hz")))
        (is (= {:value 0.76 :confidence 0.13 :gate? true} (observation "audio/bass-pitch-confidence")))
        (let [cursor (replay-frame! cursor 250.0)]
          (is (= {:value 60.0 :confidence 0.21 :gate? false} (observation "audio/bass-pitch-hz"))
              "silence closes the gate while retaining the last pitch for release")
          (is (empty? (:pending (replay-frame! cursor 375.0))))
          (is (= {:value 72.0 :confidence 0.82 :gate? true} (observation "audio/bass-pitch-hz"))
              "a later measurement reopens the gate")))
      (finally (show/stop! rt)))))

(deftest ordered-replay-fences-a-tempo-mismatch
  (let [model (fn [t beat bpm] {:epoch 0 :time-ms t :transport {:beat beat :bpm bpm :playing? true}})
        initial (model 0 0 120)
        tempo-change (model 125 0.25 90)
        resolved (assoc-in (model 625 1 90) [:routing :ports :rms]
                           {:observed-at-ms 625 :value 0.4 :kind :audio :range [0 1]})
        bundle (-> (reduce signal-tracks/observe
                           (signal-tracks/start
                            (signal-tracks/new-recording {:id "tempo" :attached-to {:kind :run-take}}) initial)
                           [tempo-change resolved])
                   signal-tracks/finish signal-tracks/validate-bundle)
        unstarted (signal-tracks/replay-cursor bundle)
        cursor (signal-tracks/replay-start unstarted initial)
        wrong-start (signal-tracks/replay-start unstarted (model 0 0 100))
        wrong-change (signal-tracks/replay-observe cursor (model 125 0.25 150))
        correct-change (signal-tracks/replay-observe cursor tempo-change)
        [rows _] (signal-tracks/due correct-change 625)]
    (is (= [0 1] ((juxt (comp count :pending) :skipped) wrong-start)))
    (is (= [0 1] ((juxt (comp count :pending) :skipped) wrong-change)))
    (is (= [0.4] (mapv #(nth (:row %) 2) rows)))))

(deftest sequenced-rows-stay-in-their-segments-through-a-stop-seek-and-epoch-change
  (let [model (fn [epoch t beat playing?]
                {:epoch epoch :show-id :main :time-ms t :transport {:beat beat :bpm 120 :playing? playing?}})
        port (fn [m n]
               (assoc-in m [:routing :ports :rms]
                         {:observed-at-ms (:time-ms m) :value n :kind :audio :range [0 1]}))
        initial (model 0 0.0 0.0 true)
        stop (port (model 0 125.0 0.25 false) 0.1)
        held (port (model 0 250.0 0.25 false) 0.2)
        seek (port (model 0 375.0 0.0 true) 0.3)
        before-restore (port (model 0 500.0 0.25 true) 0.4)
        restore (port (model 1 0.0 0.0 true) 0.9)
        after-restore (port (model 1 125.0 0.25 true) 0.5)
        bundle (-> (reduce signal-tracks/observe
                           (signal-tracks/start
                            (signal-tracks/new-recording {:id "with-seeks" :attached-to {:kind :run-take}}) initial)
                           [stop held seek before-restore restore after-restore])
                   signal-tracks/finish signal-tracks/validate-bundle)
        track (signal-tracks/track bundle "rms")
        cursor (signal-tracks/replay-start (signal-tracks/replay-cursor bundle) initial)
        [stopped cursor] (signal-tracks/due cursor 125.0)
        cursor (signal-tracks/replay-observe cursor stop)
        [held-early _] (signal-tracks/due cursor 249.0)
        [held-rows cursor] (signal-tracks/due cursor 250.0)
        [seek-rows cursor] (signal-tracks/due cursor 375.0)
        cursor (signal-tracks/replay-observe cursor seek)
        ;; Skip the last old-epoch tick. Its row cannot carry across restore.
        cursor (signal-tracks/replay-observe cursor restore)
        [restored cursor] (signal-tracks/due cursor 125.0)]
    (is (= [[0 0 0.25] [1 1 125.0] [2 1 250.0] [3 2 0.25] [4 3 0.25]] (:row-order track)))
    (is (= [0 0 0 1] (mapv :epoch (get-in bundle [:recording :tempo]))))
    (is (= [[0.1] [] [0.2] [0.3] [0.5]]
           (mapv (fn [rows] (mapv #(nth (:row %) 2) rows)) [stopped held-early held-rows seek-rows restored])))
    (is (= [4 1 0] ((juxt :delivered :skipped (comp count :pending)) cursor)))))

(deftest both-version-one-layouts-and-version-two-validate-their-own-row-shapes
  (let [ordered (version-one-fixture :ordered)
        beat (version-one-fixture :beat)
        [beat-id beat-hash] (first (get-in beat [:recording :tracks]))
        mixed (-> ordered
                  (assoc-in [:recording :tracks beat-id] beat-hash)
                  (assoc-in [:tracks beat-hash] (get-in beat [:tracks beat-hash])))
        bundle (:bundle (counted-run true))
        [hash track] (first (:tracks bundle))
        bad-row-order (assoc-in bundle [:tracks hash :row-order 1] (first (:row-order track)))
        wrong-segment (assoc-in bundle [:tracks hash :row-order 0 1] 2000)
        invalid [(assoc-in ordered [:recording :max-rows] 0)
                 (assoc-in ordered [:recording :signal-tracks/version] 2)
                 (assoc-in bundle [:recording :signal-tracks/version] 1)
                 mixed bad-row-order wrong-segment]]
    (with-redefs [signal-tracks/content-hash (fn [_] (is false "Layout and order errors precede hashing"))]
      (doseq [candidate invalid]
        (is (thrown? clojure.lang.ExceptionInfo (signal-tracks/validate-bundle candidate)))))))

(deftest the-signal-budget-covers-wider-transit-cache-references
  (let [tracks (into {} (map (fn [n]
                               (let [id (str "control/push-3/cue/level@" n)
                                     instance (keyword "instances" (str "launch-" n))
                                     track {:id id :source :control :kind :control :unit :parameter :range [0 1]
                                            :address {:adapter :push-3 :param :level}
                                            :rows (vec (repeat 128 [0.25 0.0 0.5 1.0 instance]))
                                            :dropped 0 :truncated? false}]
                                 [(signal-tracks/content-hash track) track])))
                    (range 40))
        recording (assoc (:recording (example-bundle "cached" "unused" 1))
                         :tracks (into {} (map (fn [[hash track]] [(:id track) hash])) tracks))
        bundle {:recording recording :tracks tracks}
        state {:recordings {"cached" recording} :tracks tracks}
        utf8-bytes (fn [value] (alength (.getBytes ^String (wire/encode value) "UTF-8")))
        actual (utf8-bytes {signal-tracks/state-key state})
        pair-bytes (+ 128 (reduce + (map utf8-bytes (concat (:recordings state) tracks))))]
    (is (< pair-bytes actual) "Independent compact entries undercount this full store")
    (with-redefs [signal-tracks/max-stored-bytes (dec actual)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"signal budget"
            (signal-tracks/prepare-operation {:op :put :bundle bundle}))))))

(defn- ordered-example-bundle [id track-id row-count]
  (let [{:keys [recording] :as legacy} (example-bundle id track-id row-count)
        track (assoc (signal-tracks/track legacy track-id)
                     :row-order (mapv (fn [i] [i 0 (/ i 4.0)]) (range row-count)))
        hash (signal-tracks/content-hash track)]
    {:recording (assoc recording :signal-tracks/version 2 :max-rows row-count
                       :tempo [{:beat 0.0 :time-ms 0.0 :bpm 120.0 :playing? true :epoch 0}]
                       :tracks {track-id hash})
     :tracks {hash track}}))

(deftest a-scheduled-show-continues-publishing-while-signal-preparation-is-suspended
  (let [bundle (ordered-example-bundle "large" "audio/rms" 4096)
        entered (promise)
        release (promise)
        published (promise)
        packets (atom #{})
        calls (atom [])
        original signal-tracks/content-hash
        rt (show/start! {:model (passage/model 120) :recovery false :workspace-options nil}
                        (constantly {:send! (fn [_ frame]
                                              (when (realized? entered)
                                                (when (>= (count (swap! packets conj frame)) 3)
                                                  (deliver published true))))}))]
    (try
      (with-redefs [signal-tracks/content-hash
                    (fn [track]
                      (let [thread (Thread/currentThread)]
                        (swap! calls conj thread)
                        (deliver entered thread)
                        @release
                        (original track)))]
        (let [submission (future {:thread (Thread/currentThread) :reply (recorder/store! rt bundle)})]
          (is (instance? Thread (deref entered 10000 nil)))
          (is (true? (deref published 10000 false)) "Capture sink publishes distinct frames while validation is suspended")
          (is (nil? (recorder/bundle rt "large")))
          (is (not (realized? submission)))
          (deliver release true)
          (let [{:keys [thread reply]} (deref submission 10000 nil)]
            (is (= {:status :accepted :id "large" :tracks 1} (some-> reply (deref 10000 nil))))
            (is (= [thread] @calls) "Only the submitting worker computed a digest")
            (is (= bundle (recorder/bundle rt "large"))))))
      (finally (deliver release true) (show/stop! rt)))))

(defn- backup-bytes [source]
  (alength (.getBytes ^String source java.nio.charset.StandardCharsets/UTF_8)))

(defn- padded-bundle [id notes]
  (assoc-in (example-bundle id "audio/rms" 1) [:recording :attached-to :notes] notes))

(deftest complete-save-admission-checks-utf8-size-and-competing-signal-writes
  (let [mib (* 1024 1024)
        model (assoc-in (demo/model) [:extensions ::padding] (.repeat "λ" (quot (* 15 mib) 2)))
        rt (show/create-runtime {:model model :workspace-options nil})
        huge (padded-bundle "huge" (.repeat "y" (* 2 mib)))
        first-bundle (padded-bundle "first" (.repeat "a" (- mib 32768)))
        second-bundle (padded-bundle "second" (.repeat "b" (- mib 28672)))]
    (try
      (let [receipt (recorder/store! rt huge)]
        (show/tick! rt 0.0)
        (let [ack (deref receipt 10000 nil)]
          (is (= :rejected (:status ack)))
          (is (re-find #"16 MiB UTF-8" (:message ack ""))))
        (is (nil? (recorder/bundle rt "huge"))))
      (let [first-submit (future (recorder/store! rt first-bundle))
            second-submit (future (show/submit! rt :signal-tracks {:op "put" :bundle second-bundle}))
            replies (mapv #(deref % 10000 nil) [first-submit second-submit])]
        (show/tick! rt 25.0)
        (let [acks (mapv #(some-> % (deref 10000 nil)) replies)
              [accepted] (filter #(= :accepted (:status %)) acks)
              [rejected] (filter #(= :rejected (:status %)) acks)
              source (show/export-show-source rt)
              saved (recorder/bundle rt (:id accepted))
              restored (show/create-runtime {:workspace-options nil})]
          (is (= {:accepted 1 :rejected 1} (frequencies (map :status acks))))
          (is (re-find #"16 MiB UTF-8" (:message rejected "")))
          (is (<= (- (* 16 mib) 32768) (backup-bytes source) (* 16 mib)))
          (is (= (if (= "first" (:id accepted)) first-bundle second-bundle) saved))
          (try
            (let [reply (show/submit! restored :import {:source source})]
              (show/tick! restored 0.0)
              (is (= :accepted (:status (deref reply 10000 nil))))
              (is (= saved (recorder/bundle restored (:id accepted)))))
            (finally (show/stop! restored)))))
      (finally (show/stop! rt)))))

(deftest editing-the-show-during-a-full-save-check-invalidates-the-proof
  (let [mib (* 1024 1024)
        model (assoc-in (demo/model) [:extensions ::padding] (.repeat "x" (* 14 mib)))
        rt (show/create-runtime {:model model :workspace-options nil})
        measured (promise)
        release (promise)
        checked (atom [])
        original persistence/check-prepared-signal-save!
        bundle (padded-bundle "concurrent-edit" (.repeat "a" mib))]
    (try
      (with-redefs [persistence/check-prepared-signal-save!
                    (fn [model output cache]
                      (swap! checked conj (Thread/holdsLock (:lock rt)))
                      (original model output cache)
                      (when (deliver measured true) (deref release 10000 nil)))]
        (let [receipt (recorder/store! rt bundle)]
          (show/tick! rt 0.0)
          (is (true? (deref measured 10000 false)))
          (is (not (realized? receipt)))
          (let [edit (show/submit! rt :settings {:scope ::live-edit :values {:notes (.repeat "é" (* 768 1024))}})]
            (show/tick! rt 25.0)
            (is (= :accepted (:status (deref edit 10000 nil)))))
          (deliver release true)
          (let [ack (deref receipt 10000 nil)]
            (is (= :rejected (:status ack)))
            (is (re-find #"16 MiB UTF-8" (:message ack ""))))
          (is (= [false false] @checked) "Both save attempts leave the lighting owner lock free")
          (is (nil? (recorder/bundle rt "concurrent-edit")))
          (is (< (backup-bytes (show/export-show-source rt)) (* 16 mib)))))
      (finally (deliver release true) (show/stop! rt)))))

(deftest an-independent-repl-edit-at-commit-invalidates-the-size-proof
  (let [rt (show/create-runtime {:workspace-options nil})
        bundle (padded-bundle "scratch-race" (.repeat "y" 8192))
        sized (promise)
        verified (promise)
        resume (promise)
        check-size persistence/check-prepared-signal-save!
        basis-var (ns-resolve 'tolglow.show 'current-signal-save-basis?)
        verify @basis-var]
    (try
      (show/tick! rt 0.0)
      (let [limit (+ (backup-bytes (show/export-show-source rt)) 10240)]
        (with-redefs-fn {#'persistence/max-document-characters limit
                         #'persistence/check-prepared-signal-save! (fn [model output cache]
                                                                     (check-size model output cache)
                                                                     (deliver sized true))
                         basis-var (fn [runtime basis]
                                     (let [matches? (verify runtime basis)]
                                       (when (and matches? (deliver verified true))
                                         (deref resume 10000 nil))
                                       matches?))}
          (fn []
            (let [receipt (recorder/store! rt bundle)]
              (show/tick! rt 25.0)
              (is (true? (deref verified 10000 false)))
              (is (true? (deref sized 10000 false)) "The proposed save fit before the edit")
              (let [text (.repeat "x" 4096)]
                (is (= {:name "scratch" :source text}
                       (repl-sessions/set-scratch! (show/repls rt) "main" "scratch" text))))
              (deliver resume true)
              (let [ack (deref receipt 10000 nil)]
                (is (= :rejected (:status ack)))
                (is (re-find #"16 MiB UTF-8" (:message ack ""))))
              (is (nil? (recorder/bundle rt "scratch-race")))
              (is (<= (backup-bytes (show/export-show-source rt)) limit))))))
      (finally (deliver resume true) (show/stop! rt)))))

(deftest an-independent-live-layout-change-invalidates-the-save-size-proof
  (let [bundle (padded-bundle "layout-race" (.repeat "y" 8192))
        large-keys (mapv (fn [n] [(keyword (str "fixture-parameter-" n "-" (.repeat "x" 128))) nil]) (range 32))
        large-layouts {:cue (assoc (live-devices/allocate nil large-keys) :seeded? true)}
        small-layouts {:cue (assoc (live-devices/allocate nil [[:level nil]]) :seeded? true)}
        equal-layouts (update-in small-layouts [:cue :next] bigint)
        check-size persistence/check-prepared-signal-save!
        basis-var (ns-resolve 'tolglow.show 'current-signal-save-basis?)
        verify @basis-var]
    (is (= small-layouts equal-layouts))
    (is (not (identical? small-layouts equal-layouts)))
    (doseq [[initial replacement expected] [[nil large-layouts :rejected]
                                            [small-layouts equal-layouts :accepted]]]
      (testing (if (= expected :rejected) "layout growth" "structurally equal replacement")
        (let [rt (show/create-runtime {:workspace-options nil})
              runs (:live-runs rt)
              measured-layouts (atom [])
              verified (promise)
              resume (promise)
              publish-layouts! (fn [layouts]
                                 (locking (:player-lock @runs)
                                   (swap! runs assoc-in [:devices :layouts] layouts)))]
          (try
            (when initial (publish-layouts! initial))
            (show/tick! rt 0.0)
            (let [limit (+ (backup-bytes (show/export-show-source rt)) 10240)]
              (with-redefs-fn
                {#'persistence/max-document-characters limit
                 #'persistence/check-prepared-signal-save! (fn [model output cache]
                                                             (swap! measured-layouts conj (get-in model live-devices/saved-layouts-path))
                                                             (check-size model output cache))
                 basis-var (fn [runtime basis]
                             (let [matches? (verify runtime basis)]
                               (when (and matches? (deliver verified true))
                                 (deref resume 10000 nil))
                               matches?))}
                (fn []
                  (let [receipt (recorder/store! rt bundle)]
                    (show/tick! rt 25.0)
                    (is (true? (deref verified 10000 false)))
                    (is (= [initial] @measured-layouts) "The signal write fit before the layout change")
                    ;; Live sync publishes its layout under its own lock while the
                    ;; signal writer is between its first check and model update.
                    (publish-layouts! replacement)
                    (deliver resume true)
                    (let [ack (deref receipt 10000 nil)]
                      (is (= expected (:status ack)))
                      (when (= expected :rejected)
                        (is (re-find #"16 MiB UTF-8" (:message ack "")))))
                    (is (= 2 (count @measured-layouts)))
                    (is (identical? initial (first @measured-layouts)))
                    (is (identical? replacement (second @measured-layouts)))
                    (is (= (when (= expected :accepted) bundle) (recorder/bundle rt "layout-race")))
                    (let [source (show/export-show-source rt)]
                      (is (= replacement (get-in (persistence/read-string source) (into [:model] live-devices/saved-layouts-path))))
                      (is (<= (backup-bytes source) limit)))))))
            (finally (deliver resume true) (show/stop! rt))))))))

(deftest deferred-signal-writes-keep-put-and-remove-order
  (let [rt (harness)
        bundle (example-bundle "ordered" "audio/rms" 1)]
    (try
      (let [put (recorder/store! rt bundle)
            remove (recorder/remove! rt "ordered")]
        (show/tick! rt 25.0)
        (is (= [:accepted :accepted] (mapv #(:status (deref % 10000 nil)) [put remove])))
        (is (nil? (recorder/bundle rt "ordered"))))
      (finally (show/stop! rt)))))

(deftest pending-preparation-checks-the-live-store-budget-on-commit
  (let [first-bundle (example-bundle "first" "audio/rms" 128)
        second-bundle (example-bundle "second" "audio/other" 128)
        shared (assoc-in first-bundle [:recording :id] "shared")
        entered (promise)
        release (promise)
        original signal-tracks/content-hash
        rt (harness)
        send! (fn [op time-ms]
                (let [reply (show/submit! rt :signal-tracks op)]
                  (show/tick! rt time-ms)
                  (deref reply 5000 nil)))]
    (try
      (with-redefs [signal-tracks/max-stored-bytes 7000
                    signal-tracks/content-hash (fn [track]
                                                 (when (= "audio/other" (:id track))
                                                   (deliver entered true)
                                                   @release)
                                                 (original track))]
        (let [pending (future (recorder/store! rt second-bundle))]
          (is (true? (deref entered 5000 false)))
          (is (= :accepted (:status (send! {:op "put" :bundle first-bundle} 125.0))))
          (is (= :accepted (:status (send! {:op :put :bundle shared} 250.0))) "Shared content consumes bytes once")
          (deliver release true)
          (let [reply (deref pending 5000 nil)]
            (show/tick! rt 375.0)
            (let [ack (some-> reply (deref 5000 nil))]
              (is (= :rejected (:status ack)))
              (is (re-find #"signal budget" (:message ack "")))))
          (is (nil? (recorder/bundle rt "second")))
          (is (= :accepted (:status (send! {:op :remove :id "shared"} 500.0))))
          (is (= :accepted (:status (send! {:op :remove :id "first"} 625.0))))
          (is (= :accepted (:status (send! {:op :put :bundle second-bundle} 750.0))))
          (is (= :accepted (:status (send! {:op :put :bundle second-bundle} 875.0))))
          (is (= second-bundle (recorder/bundle rt "second")))))
      (finally (deliver release true) (show/stop! rt)))))

(deftest the-owner-cycle-cannot-enter-signal-track-preparation
  (let [bundle (example-bundle "reentry" "audio/rms" 1)
        rt (harness)
        backup (show/export-show-source rt)
        reads (atom 0)
        attempt (fn [load!] (try (load!) (catch clojure.lang.ExceptionInfo error (ex-message error))))
        reply (promise)]
    (try
      (show/attach-observer! rt ::submit-from-owner
                             (fn [] {:frame! (fn [_] (deliver reply {:puts [(recorder/store! rt bundle)
                                                                             (show/submit! rt :import {:source backup})]
                                                                     :files [(attempt #(show/load-show! rt "unused"))
                                                                             (attempt #(show/load-latest-show! rt :named))]}))
                                     :events! (fn [& _]) :tracing? (constantly false) :close! (fn [])}))
      (with-redefs [signal-tracks/content-hash (fn [_] (is false "The owner must not hash recording contents"))
                    recovery/read-source (fn [_] (swap! reads inc) backup)]
        (show/tick! rt 125.0)
        (let [{:keys [puts files]} (deref reply 5000 nil)]
          (is (= [:rejected :rejected] (mapv #(:status (deref % 5000 nil)) puts)))
          (is (= (repeat 2 "Imports must be submitted outside the lighting owner cycle") files))
          (is (zero? @reads)))
        (is (nil? (recorder/bundle rt "reentry"))))
      (finally (show/stop! rt)))))

(deftest file-restores-pin-the-epoch-before-reading
  (doseq [[kind load!] [[:explicit #(show/load-show! % "unused")]
                        [:named #(show/load-latest-show! % :named)]]]
    (testing (name kind)
      (let [rt (harness)
            source (show/export-show-source rt)
            entered (promise)
            release (promise)]
        (try
          (reset! (:recovery rt) ::fixture-path-selection)
          (with-redefs [recovery/latest-file (constantly (io/file "unused"))
                        recovery/read-source (fn [_] (deliver entered true) @release source)]
            (let [pending (future (load! rt))]
              (is (true? (deref entered 5000 false)))
              (let [restore (show/submit! rt :import {:source source})]
                (show/tick! rt 125.0)
                (is (= :accepted (:status (deref restore 5000 nil)))))
              (deliver release true)
              (let [reply (deref pending 5000 nil)]
                (show/tick! rt 250.0)
                (is (= :rejected (:status (some-> reply (deref 5000 nil))))))))
          (finally
            (deliver release true)
            (reset! (:recovery rt) nil)
            (show/stop! rt)))))))

(deftest a-prepared-submission-does-not-cross-a-full-show-restore
  (let [rt (harness)
        bundle (example-bundle "old-epoch" "audio/rms" 1)
        saved (show/export-show-source rt)
        entered (promise)
        release (promise)
        original signal-tracks/content-hash]
    (try
      (with-redefs [signal-tracks/content-hash (fn [track] (deliver entered true) @release (original track))]
        (let [submission (future (recorder/store! rt bundle))]
          (is (true? (deref entered 5000 false)))
          (let [restored (show/submit! rt :import {:source saved})]
            (show/tick! rt 125.0)
            (is (= :accepted (:status (deref restored 5000 nil)))))
          (deliver release true)
          (is (= :rejected (:status (some-> (deref submission 5000 nil) (deref 5000 nil)))))
          (is (nil? (recorder/bundle rt "old-epoch")))))
      (finally (deliver release true) (show/stop! rt)))))

(deftest a-grid-summary-is-derived-from-a-track
  (let [level {:id "stem/bass/level" :source :port :range [0.0 1.0]
               :rows [[0.0 0.0 0.2 1.0] [0.125 62.5 0.6 1.0] [0.5 250.0 0.3 1.0] [1.25 625.0 0.9 1.0]]}
        onsets {:id "event/stem/kick/onset" :source :event :range [0.0 1.0]
                :rows [[0.25 0.0 1.0 1.0 0.0] [1.25 500.0 1.0 1.0 1.0]]}]
    (is (= [{:beat 0.0 :level 0.4 :peak 0.6 :onset? true}
            {:beat 0.25 :level 0.6 :peak 0.6 :onset? false}
            {:beat 0.5 :level 0.3 :peak 0.3 :onset? false}
            {:beat 0.75 :level 0.3 :peak 0.3 :onset? false}
            {:beat 1.0 :level 0.3 :peak 0.3 :onset? false}
            {:beat 1.25 :level 0.9 :peak 0.9 :onset? true}]
           (signal-tracks/summary level)))
    (is (= [true false true false] (mapv :onset? (signal-tracks/summary onsets {:grid {:beats 1/2} :from 0.0 :to 2.0}))))
    (is (= 2 (count (signal-tracks/summary level {:grid {:bars 1} :from 0.0 :to 8.0}))))))

(deftest tempo-segments-turn-beats-back-into-time
  (let [recording {:tempo [{:beat 0.0 :time-ms 0.0 :bpm 120.0 :playing? true}
                           {:beat 8.0 :time-ms 4000.0 :bpm 120.0 :playing? false}
                           {:beat 8.0 :time-ms 4000.0 :bpm 90.0 :playing? true}]}]
    (is (= 2000.0 (signal-tracks/beat->time-ms recording 4.0)))
    (is (= 4000.0 (signal-tracks/beat->time-ms recording 8.0)))
    (is (= (+ 4000.0 (/ 60000.0 90.0)) (signal-tracks/beat->time-ms recording 9.0)))))

(def ^:private archived-files
  {"cross-track" "ca243d4da8d578b04406194a795c14852b969b3e9ca3cc23904cf9038c778901.edn"
   "ordered-second" "00872417b64013e7bf4fc3c997486a09000e18d623a5f569c9d671ebb6131f0c.edn"})

(def ^:private archived-reference-path [:extensions :tolglow.signal-tracks/recordings :recordings])

(defn- archived-resource [name]
  (io/resource (str "tolglow/signal_tracks/legacy-sidecars/" name)))

(defn- copy-archived-resource! [name file]
  (with-open [source (io/input-stream (archived-resource name))]
    (io/copy source file)))

(defn- with-archived-show [check!]
  ;; The archived writer produced both the show and the sibling files at
  ;; 03eb78d2. Its manual and working autosave documents were byte-identical.
  ;; https://github.com/tolgraven/tolglow/tree/41ddfadd6389b5214731f4919b9bb924dab48706
  (let [directory (.toFile (java.nio.file.Files/createTempDirectory
                            "tolglow-archived-signals" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file directory "manual.show")
        store (io/file (str file ".signal-tracks"))]
    (try
      (copy-archived-resource! "manual.show" file)
      (.mkdir store)
      (doseq [name (vals archived-files)]
        (copy-archived-resource! name (io/file store name)))
      (check! directory file store)
      (finally
        (doseq [f (reverse (file-seq directory))] (io/delete-file f true))))))

(defn- checkpoint-runtime [] (show/create-runtime {:workers 1 :workspace-options nil}))

(defn- load-archived-show! [runtime file t]
  (let [receipt (show/load-show! runtime (str file))]
    (show/tick! runtime t)
    (deref receipt 5000 nil)))

(deftest archived-sidecars-are-restored-as-one-inline-backup
  (with-archived-show
    (fn [directory file store]
      (let [rt (checkpoint-runtime) fresh (checkpoint-runtime)
            saved (io/file directory "inline.show")
            recorded (into {} (map (fn [[id name]] [id (edn/read-string (slurp (io/file store name)))])) archived-files)
            content-hash signal-tracks/content-hash]
        (try
          (with-redefs [signal-tracks/content-hash (fn [track]
                                                   (is (not (Thread/holdsLock (:lock rt))))
                                                   (content-hash track))]
            (let [ack (load-archived-show! rt file 125.0)]
              (is (= :accepted (:status ack)))
              (is (= {:status :recovered :recordings ["cross-track" "ordered-second"]}
                     (:signal-track-recovery ack)))))
          (let [model (:model @(:state rt))]
            (is (nil? (get-in model archived-reference-path)))
            (is (= 2 (count (:tracks (signal-tracks/stored model)))) "The references share the same two tracks"))
          (show/save-show! rt (str saved))
          (let [ack (load-archived-show! fresh saved 125.0)]
            (is (= :accepted (:status ack)))
            (is (nil? (:signal-track-recovery ack))))
          (is (= recorded (into {} (map (fn [id] [id (recorder/bundle fresh id)])) (keys recorded))))
          (finally (show/stop! fresh) (show/stop! rt)))))))

(deftest incomplete-sidecar-restores-preserve-references-and-files-for-a-retry
  (doseq [reason [:missing-file :hash-mismatch]]
    (with-archived-show
      (fn [_ file store]
        (let [rt (checkpoint-runtime) id "cross-track"
              name (archived-files id) missing (io/file store name)
              other (io/file store (archived-files "ordered-second"))
              unchanged (slurp other)
              refs (get-in (persistence/read-string (slurp file)) (into [:model] archived-reference-path))]
          (try
            (case reason
              :missing-file (io/delete-file missing)
              :hash-mismatch (let [bytes (.length missing)]
                               (spit missing (str "[" (subs (slurp missing) 1)))
                               (is (= bytes (.length missing)))))
            (let [ack (load-archived-show! rt file 125.0)]
              (is (= :accepted (:status ack)))
              (is (= {:status :not-recovered :problems [{:id id :reason reason}]} (:signal-track-recovery ack))))
            (is (empty? (recorder/recordings rt)) "The valid companion file is also held out")
            (show/save-show! rt (str file))
            (is (= refs (get-in (persistence/read-string (slurp file)) (into [:model] archived-reference-path))))
            (is (= unchanged (slurp other)))
            (copy-archived-resource! name missing)
            (is (= :recovered (get-in (load-archived-show! rt file 250.0) [:signal-track-recovery :status])))
            (is (= 2 (count (recorder/recordings rt))))
            (finally (show/stop! rt))))))))

(deftest working-checkpoints-use-the-explicit-archived-store
  (with-archived-show
    (fn [directory file store]
      (doseq [selected [nil store]]
        (let [rt (checkpoint-runtime)
              working (io/file (recovery/show-directory directory (get-in @(:state rt) [:model :show-id])) "recovery.transit")
              options (recovery/options (cond-> {:enabled? false :directory directory}
                                          selected (assoc :legacy-signal-track-directory selected)))]
          (try
            (io/make-parents working)
            (io/copy file working)
            (reset! (:recovery rt) (recovery/start! options false nil nil))
            (let [receipt (show/load-latest-show! rt :recovery nil "recovery-result")]
              (show/tick! rt 125.0)
              (let [ack (deref receipt 5000 nil)
                    result (:signal-track-recovery ack)]
                (is (= :accepted (:status ack)))
                (is (= (if selected :recovered :not-recovered) (:status result)))
                (is (= (if selected 2 0) (count (recorder/recordings rt))))
                (is (= result (get-in @(:state rt) [:checkpoint-results 0 :signal-track-recovery])))))
            (finally (show/stop! rt))))))))

(deftest an-upload-cannot-select-a-local-sidecar-store
  (with-archived-show
    (fn [_ file store]
      (let [rt (checkpoint-runtime)]
        (try
          (let [receipt (show/submit! rt :import {:source (slurp file) :sidecar-directory (str store)})]
            (show/tick! rt 125.0)
            (let [ack (deref receipt 5000 nil)]
              (is (= :accepted (:status ack)))
              (is (= [:source-required :source-required]
                     (mapv :reason (get-in ack [:signal-track-recovery :problems]))))
              (is (empty? (recorder/recordings rt)))))
          (finally (show/stop! rt)))))))

(deftest stale-sidecar-preparation-cannot-adopt-its-show
  (with-archived-show
    (fn [_ file _]
      (let [rt (checkpoint-runtime) source (show/export-show-source rt)
            entered (promise) release (promise) content-hash signal-tracks/content-hash]
        (try
          (with-redefs [signal-tracks/content-hash (fn [track]
                                                   (deliver entered true)
                                                   (deref release 5000 nil)
                                                   (content-hash track))]
            (let [staged (future (show/load-show! rt (str file)))]
              (is (true? (deref entered 5000 false)))
              (let [replacement (show/submit! rt :import {:source source})]
                (show/tick! rt 125.0)
                (is (= :accepted (:status (deref replacement 5000 nil)))))
              (deliver release true)
              (is (= :rejected (:status (some-> (deref staged 5000 nil) (deref 5000 nil)))))
              (is (empty? (recorder/recordings rt)))))
          (finally (deliver release true) (show/stop! rt)))))))

(deftest archived-sidecars-obey-current-admission-limits
  (with-archived-show
    (fn [_ file _]
      (doseq [[limit value expected] [[#'signal-tracks/max-stored-recordings 1 :recording-limit]
                                      [#'signal-tracks/max-stored-tracks 1 :track-limit]
                                      [#'signal-tracks/max-stored-bytes 256 :signal-budget]]]
        (let [rt (checkpoint-runtime)]
          (try
            (with-redefs-fn {limit value}
              (fn []
                (let [ack (load-archived-show! rt file 125.0)]
                  (is (= :accepted (:status ack)))
                  (is (= :not-recovered (get-in ack [:signal-track-recovery :status])))
                  (is (= #{expected} (set (map :reason (get-in ack [:signal-track-recovery :problems]))))))))
            (is (empty? (recorder/recordings rt)))
            (is (= 2 (count (get-in (:model @(:state rt)) archived-reference-path))))
            (finally (show/stop! rt))))))))

(deftest archived-sidecars-must-fit-the-complete-encoded-backup
  (with-archived-show
    (fn [_ file _]
      (let [rt (checkpoint-runtime) write-string persistence/write-string]
        (try
          (with-redefs [persistence/write-string
                        (fn [model output]
                          (let [source (write-string model output)
                                bytes (alength (.getBytes ^String source java.nio.charset.StandardCharsets/UTF_8))]
                            (is (= 2 (count (:recordings (signal-tracks/stored model)))))
                            ;; The actual complete backup is one byte over the
                            ;; test bound. Use the same writer and UTF-8 check.
                            (with-redefs [persistence/max-document-characters (dec bytes)]
                              (write-string model output))))]
            (let [ack (load-archived-show! rt file 125.0)]
              (is (= :accepted (:status ack)))
              (is (= {:status :not-recovered :problems [{:reason :backup-limit}]}
                     (:signal-track-recovery ack)))))
          (is (empty? (recorder/recordings rt)))
          (is (= 2 (count (get-in (:model @(:state rt)) archived-reference-path))))
          (finally (show/stop! rt)))))))

(deftest sidecar-restore-does-not-follow-a-linked-bundle
  (with-archived-show
    (fn [directory file store]
      (let [rt (checkpoint-runtime) name (archived-files "cross-track")
            moved (io/file directory name) expected (io/file store name)]
        (try
          (io/copy expected moved)
          (io/delete-file expected)
          (java.nio.file.Files/createSymbolicLink (.toPath expected) (.toPath moved)
                                                  (make-array java.nio.file.attribute.FileAttribute 0))
          (let [ack (load-archived-show! rt file 125.0)]
            (is (= :accepted (:status ack)))
            (is (= {:status :not-recovered :problems [{:id "cross-track" :reason :not-a-regular-file}]}
                   (:signal-track-recovery ack))))
          (is (empty? (recorder/recordings rt)))
          (finally (show/stop! rt)))))))

(deftest archived-sidecars-preserve-existing-inline-recordings
  (doseq [matching? [true false]]
    (with-archived-show
      (fn [_ file store]
        (let [rt (checkpoint-runtime) id "cross-track"
              saved (persistence/read-string (slurp file))
              archived (edn/read-string (slurp (io/file store (archived-files id))))
              existing (if matching? archived (example-bundle id "inline/other" 1))
              model (:model (signal-tracks/apply-operation (:model saved) {:op :put :bundle existing}))]
          (try
            (spit file (persistence/write-string model (:frame-output saved)))
            (let [ack (load-archived-show! rt file 125.0)]
              (is (= :accepted (:status ack)))
              (if matching?
                (is (= :recovered (get-in ack [:signal-track-recovery :status])))
                (is (= {:status :not-recovered :problems [{:id id :reason :recording-conflict}]}
                       (:signal-track-recovery ack)))))
            (is (= existing (recorder/bundle rt id)))
            (is (= matching? (some? (recorder/bundle rt "ordered-second"))))
            (is (= (not matching?) (some? (get-in (:model @(:state rt)) archived-reference-path))))
            (finally (show/stop! rt))))))))

(deftest matching-inline-recordings-still-require-aggregate-admission
  (with-archived-show
    (fn [_ file store]
      (let [rt (checkpoint-runtime)
            saved (persistence/read-string (slurp file))
            bundles (mapv #(edn/read-string (slurp (io/file store %))) (vals (into (sorted-map) archived-files)))
            operations (mapv #(signal-tracks/prepare-operation {:op :put :bundle %}) bundles)
            charge (fn [{:keys [recordings tracks]}]
                     (+ 128 (reduce + (vals recordings)) (reduce + (vals tracks))))
            single-limit (apply max (map (comp charge :sizes) operations))
            model (reduce (fn [model operation] (:model (signal-tracks/apply-prepared-operation model operation)))
                          (:model saved) operations)]
        (try
          (spit file (persistence/write-string model (:frame-output saved)))
          (with-redefs [signal-tracks/max-stored-bytes single-limit]
            (let [ack (load-archived-show! rt file 125.0)]
              (is (= :accepted (:status ack)))
              (is (= :not-recovered (get-in ack [:signal-track-recovery :status])))
              (is (= [:signal-budget :signal-budget]
                     (mapv :reason (get-in ack [:signal-track-recovery :problems]))))))
          (is (= bundles (mapv #(recorder/bundle rt %) (sort (keys archived-files)))))
          (is (= 2 (count (get-in (:model @(:state rt)) archived-reference-path))))
          (finally (show/stop! rt)))))))

(deftest backup-admission-includes-the-generated-restored-frame
  (with-archived-show
    (fn [directory file _]
      (let [rt (checkpoint-runtime) control (checkpoint-runtime)
            saved (persistence/read-string (slurp file))
            without-output (persistence/write-string (:model saved))
            plain (io/file directory "checkpoint-without-sidecars.show")
            backup (io/file directory "reference-only.show")]
        (try
          (spit file without-output)
          (spit plain without-output)
          (is (nil? (:frame-output (persistence/read-string without-output))))
          (is (= :accepted (:status (load-archived-show! control plain 125.0))))
          (let [unchanged (show/export-show-source control)
                bytes (alength (.getBytes ^String unchanged java.nio.charset.StandardCharsets/UTF_8))]
            ;; Fit the existing model and the generated frame. The two inline
            ;; recordings would make the actual first backup larger.
            (with-redefs [persistence/max-document-characters (+ bytes 64)]
              (let [ack (load-archived-show! rt file 125.0)]
                (is (= :accepted (:status ack)))
                (is (= {:status :not-recovered :problems [{:reason :backup-limit}]}
                       (:signal-track-recovery ack))))
              (show/save-show! rt (str backup))
              (let [model (:model (persistence/read-string (slurp backup)))]
                (is (= 2 (count (get-in model archived-reference-path))))
                (is (empty? (:recordings (signal-tracks/stored model)))))))
          (finally (show/stop! control) (show/stop! rt)))))))
