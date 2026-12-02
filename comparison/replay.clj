(require '[clojure.data.json :as json]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])

(defn verify! [expected actual context]
  (when-not (= expected actual)
    (throw (ex-info context {:expected expected :actual actual}))))

(defn packet-data [universes]
  (into (sorted-map)
        (map (fn [[universe payload]]
               [universe (mapv #(bit-and % 255) payload)]))
        universes))

(defn take-with-packets [script options]
  (let [packets (atom [])
        create-runtime show/create-runtime]
    (with-redefs [show/create-runtime
                  (fn [config]
                    (let [send! (get-in config [:sink :send!])]
                      (create-runtime
                       (assoc-in config [:sink :send!]
                                 (fn [universes frame]
                                   (send! universes frame)
                                   (swap! packets conj {:frame frame :bytes (packet-data universes)}))))))]
      {:take (rehearsal/run-take script (assoc options :max-frames 8))
       :packets @packets})))

(defn level-gesture [beat value]
  {:beat beat :label (str "Set dimmer to " value)
   :command {:op :param/set :param :level :value value}
   :select {:cue-id :chorus-wash}})

(def launch {:beat 0.0 :label "Launch chorus wash"
             :command {:op :cue/launch :cue-id :chorus-wash :launch {:mode :persistent}}})

(defn write-receipts [take]
  (into []
        (comp (filter #(= :param/set (:op %)))
              (map #(select-keys % [:beat :accepted-beat :target :value :status :code :message])))
        (:gestures take)))

(defn difference [source replay]
  (verify! (mapv :frame source) (mapv :frame replay) "The same output frame IDs must be sent")
  (first
   (for [[before after] (map vector source replay)
         [universe before-bytes] (:bytes before)
         [channel [recorded replayed]]
         (map-indexed vector (map vector before-bytes (get-in after [:bytes universe])))
         :when (not= recorded replayed)]
     {:frame (:frame before) :universe universe :channel (inc channel)
      :recorded recorded :replayed replayed})))

(defn same-beat-case [repaired?]
  (let [script (assoc (passage/concert 670 :b {:agent-lag-beats 100})
                      :id :same-beat-probe :routes {} :onsets [] :levels [] :stops []
                      :gestures [launch (level-gesture 0.375 0.15) (level-gesture 0.5 0.85)])
        {take :take recorded :packets} (take-with-packets script {:record-signals? true})
        bundle (:signal-tracks take)
        track-id "control/push-3/chorus-wash/level@push-3-rehearsal"
        rows (:rows (tracks/track bundle track-id))
        {replay :take replayed :packets} (take-with-packets script {:signal-tracks bundle})
        source-receipts (write-receipts take)
        replay-receipts (write-receipts replay)
        beat (:accepted-beat (first source-receipts))
        instance (:target (first source-receipts))
        source-frame (first (filter #(= beat (:beat %)) (:frames take)))
        replay-frame (first (filter #(= beat (:beat %)) (:frames replay)))
        source-level (get-in source-frame [:instances instance :params :level])
        replay-level (get-in replay-frame [:instances instance :params :level])
        changed-byte (difference recorded replayed)
        matching-packets? (= recorded replayed)
        channel-read (fn [packets]
                       (get-in (first (filter #(= 5 (:frame %)) packets)) [:bytes 1 300]))]
    (verify! [:accepted :accepted] (mapv :status source-receipts) "Both source writes must be accepted")
    (verify! [beat beat] (mapv :accepted-beat source-receipts) "Both source writes must commit on the same beat")
    (verify! [instance instance] (mapv :target source-receipts) "Both writes must target the same instance")
    (verify! [beat beat] (mapv first rows) "Both rows must exist on the same track and beat")
    (verify! [0.15 0.85] (mapv #(nth % 2) rows) "Both source values must be recorded")
    (verify! 0 (get-in replay [:signal-replay :undelivered]) "Replay must consume both rows")
    (if repaired?
      (do
        (verify! [:accepted :accepted] (mapv :status replay-receipts) "Both repaired replay writes must commit")
        (verify! [0.85 0.85] [source-level replay-level] "The repaired replay must keep the second value")
        (verify! true matching-packets? "Every captured replay payload must match")
        (verify! nil changed-byte "The repaired replay must have no differing byte"))
      (do
        (verify! [:accepted :rejected] (mapv :status replay-receipts) "The archived replay must reject the second write")
        (verify! :command-id-conflict (:code (second replay-receipts)) "The second write must collide on its replay ID")
        (verify! [0.85 0.15] [source-level replay-level] "The wrong value must remain in the archived replay frame")
        (verify! true (some? changed-byte) "The archived in-memory output payload must differ")))
    (verify! [217 (if repaired? 217 38)] [(channel-read recorded) (channel-read replayed)]
             "The reference channel must reflect the committed level")
    {:case :same-beat-writes
     :recorded-rows rows
     :recorded-receipts source-receipts
     :replayed-receipts replay-receipts
     :replay-cursor (:signal-replay replay)
     :committed-levels {:recorded source-level :replayed replay-level}
     :write-frame-digests {:recorded (:dmx-hash source-frame) :replayed (:dmx-hash replay-frame)}
     :capture-packet-count (count recorded)
     :all-captured-payloads-match? matching-packets?
     :reference-channel {:frame 5 :universe 1 :channel 301
                         :recorded (channel-read recorded) :replayed (channel-read replayed)}
     :first-different-byte changed-byte}))

(defn capture-with-recorder [duplicate?]
  (let [packets (atom [])
        rt (show/create-runtime
            {:model (passage/model 120)
             :workspace-options nil
             :sink {:send! (fn [universes frame]
                             (swap! packets conj {:frame frame :bytes (packet-data universes)}))}})
        command! (fn [command id t]
                   (let [receipt (show/submit! rt :command
                                               (assoc command :source passage/push :command-id id))]
                     (show/tick! rt t)
                     (select-keys (deref receipt 1000 {:status :missing})
                                  [:status :code :command-id :instance-id])))]
    (try
      (show/tick! rt 0.0)
      (let [launch-receipt (command! (:command launch) "launch" 125.0)
            instance (:instance-id launch-receipt)
            options {:id "shared-id" :attached-to {:kind :run-take :take-id "probe"} :queue-capacity 8}
            original (recorder/attach! rt options)
            write! (fn [id t value]
                     (let [receipt (command! {:op :param/set :param :level :instance-id instance :value value} id t)]
                       (assoc receipt :value value
                              :committed-level (get-in @(:state rt) [:model :instances instance :params :level]))))
            first-write (write! "one" 250.0 0.2)
            attempt (when duplicate?
                      (try
                        {:handle (recorder/attach! rt options)}
                        (catch clojure.lang.ExceptionInfo error
                          {:rejected {:cause (:signal-tracks/error (ex-data error))
                                      :id (:id (ex-data error)) :message (ex-message error)}})))
            duplicate (:handle attempt)
            second-write (write! "two" 375.0 0.5)
            _ (verify! true (recorder/settle! original 1000) "The original recorder must drain")
            before (when duplicate
                     {:writer-state (keyword (str (.getState ^Thread (:writer duplicate))))
                      :different-handle? (not (identical? (:writer original) (:writer duplicate)))
                      :same-observer-id? (= (:observer-id original) (:observer-id duplicate))
                      :original (recorder/progress original)
                      :duplicate (recorder/progress duplicate)})
            from-duplicate (some-> duplicate recorder/finish!)
            third-write (write! "three" 500.0 0.8)
            from-original (recorder/finish! original)
            track-id "control/push-3/chorus-wash/level@push-3-rehearsal"
            receipts [first-write second-write third-write]]
        (verify! :accepted (:status launch-receipt) "The wash launch must be accepted")
        (verify! [:accepted :accepted :accepted] (mapv :status receipts) "All three owner writes must be accepted")
        (verify! [0.2 0.5 0.8] (mapv :committed-level receipts) "All three values must reach the running instance")
        {:writes receipts
         :packets @packets
         :original-rows (:rows (tracks/track from-original track-id))
         :original-progress (recorder/progress original)
         :original-frames (get-in from-original [:recording :frames])
         :original-truncated? (get-in from-original [:recording :truncated?])
         :duplicate-rejection (:rejected attempt)
         :duplicate-before-finish before
         :duplicate-tracks (when duplicate (get-in from-duplicate [:recording :tracks]))
         :duplicate-frames (when duplicate (get-in from-duplicate [:recording :frames]))})
      (finally (show/stop! rt)))))

(defn duplicate-attach-case [repaired?]
  (let [baseline (capture-with-recorder false)
        treatment (capture-with-recorder true)
        levels #(mapv (fn [row] (nth row 2)) (:original-rows %))
        bytes-match? (= (:packets baseline) (:packets treatment))]
    (verify! [0.2 0.5 0.8] (levels baseline) "Single attachment must record all three values")
    (if repaired?
      (do
        (verify! :already-recording (get-in treatment [:duplicate-rejection :cause]) "Duplicate attach must be rejected")
        (verify! [0.2 0.5 0.8] (levels treatment) "The original recorder must retain all three values")
        (verify! 3 (:original-frames treatment) "Finish must drain the final committed frame")
        (verify! {:offered 3 :folded 3 :refused 0 :errors []} (:original-progress treatment)
                 "The archive must account for every offered frame"))
      (do
        (verify! [0.2 0.5] (levels treatment) "Finishing the duplicate detaches the original and loses the next row")
        (verify! :NEW (get-in treatment [:duplicate-before-finish :writer-state]) "The duplicate writer never started")
        (verify! {} (:duplicate-tracks treatment) "The duplicate bundle contains no tracks")
        (verify! 0 (:duplicate-frames treatment) "The duplicate bundle contains no frames")))
    (verify! false (:original-truncated? treatment) "The original recorder gives no truncation warning")
    (verify! true bytes-match? "Tracker lifecycle must not change actual output")
    {:case :duplicate-attachment
     :capture-packet-count (count (:packets baseline))
     :capture-payloads-match? bytes-match?
     :single-handle (dissoc baseline :packets :duplicate-rejection :duplicate-before-finish :duplicate-tracks :duplicate-frames)
     :duplicate-handle (dissoc treatment :packets)}))

(let [status
      (try
        (let [[mode tolglow afterglow] *command-line-args*
              repaired? (= "repaired" mode)]
          (json/pprint {:mode mode :tolglow tolglow :afterglow afterglow
                       :java (System/getProperty "java.version")
                       :same-beat (same-beat-case repaired?)
                       :duplicate-attachment (duplicate-attach-case repaired?)})
          (flush)
          0)
        (catch Throwable error
          (.printStackTrace error System/err)
          1)
        (finally (shutdown-agents)))]
  (System/exit status))
