(ns tolglow.beat-scheduler-test
  "Beat-clock scheduled events and parameter ramps (#645), observed through
  captured ArtDmx packets from the real owner tick."
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [afterglow.render.easing :as easing]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.clock :as clock]
            [tolglow.connections :as connections]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.persistence :as files]
            [tolglow.show :as show]
            [tolglow.spatial-host-test :as spatial-host]))

(def ^:private effect
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}
            :tint {:type :color :default [0.0 0.0 0.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- live-model []
  (control/new-show
   {:show-id :schedule-test :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:wash effect}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}}))

(def ^:private agent {:adapter :agent :session-id "agent-run"})

(defn- harness
  ([] (harness (live-model)))
  ([model] (harness model nil))
  ([model options]
   (let [packets (atom [])
         sink {:send! (fn [universes _]
                        ;; ArtDmx data starts at byte 18; capture the wire packet itself.
                        (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}]
     {:rt (show/create-runtime (assoc options :model model :sink sink :workspace-options nil))
      :packets packets})))

(defn- dimmer [packet] (bit-and 255 (nth packet 18)))

(defn- at! ([rt time payload] (at! rt time payload nil))
  ([rt time payload authority]
   (let [reply (show/submit! rt :command payload authority)]
     (show/tick! rt time)
     (deref reply 1000 ::missing))))

(defn- beat [rt] (get-in (show/snapshot rt) [:transport :beat]))

(defn- level [rt id] (get-in @(:state rt) [:model :instances id :params :level]))

(defn- recent [rt] (get-in (show/snapshot rt) [:schedule :recent]))

(defn- boundary-cue [id fixture value]
  {:command-id id :op :cue/launch :cue-id :wash :source {:adapter :repl :session-id "boundary"}
   :launch {:mode :persistent :targets [fixture] :params {:level value}}})

(defn- boundary-scenario [period tempo-changes marks]
  (let [fixtures (mapv (fn [id address] {:id id :universe 1 :address address :channels {:dimmer 1}})
                       [:beat-grid :bar-grid :set :ramp] (range 1 5))
        {:keys [rt packets]} (harness (assoc (live-model) :rig {:fixtures fixtures}))
        sample (fn []
                 (let [{:keys [upcoming recent ramps]} (show/schedule rt)]
                   {:beat (beat rt)
                    :cues (mapv (fn [id]
                                  (select-keys (show/quantized-cue-status rt id)
                                               [:status :due-beat :admitted-at]))
                                ["beat-grid" "bar-grid"])
                    :upcoming (mapv :event-id upcoming)
                    :recent (mapv (juxt :event-id :status :at-beat :time-ms) recent)
                    :ramps (mapv (juxt :event-id :start :end) ramps)
                    :dmx (mapv #(bit-and 255 (nth (peek @packets) %)) (range 18 22))}))
        ticks (filter #(< 25 %) (range period (apply max marks) period))
        times (sort (into marks (concat (keys tempo-changes) ticks)))]
    (try
      (let [set-id (:instance-id (at! rt 0 (boundary-cue "set-base" :set 0.0)))
            ramp-id (:instance-id (at! rt 0 (boundary-cue "ramp-base" :ramp 0.0)))
            beat-cue (show/submit! rt :cue-schedule {:grid {:beats 5}
                                                     :command (boundary-cue "beat-grid" :beat-grid 1.0)})
            bar-cue (show/submit! rt :cue-schedule {:grid {:bars 2}
                                                    :command (boundary-cue "bar-grid" :bar-grid 1.0)})
            plan (show/submit! rt {:op :schedule/post :source agent
                                   :events [{:id "set-on-five" :op :param/set :instance-id set-id :param :level
                                             :value 0.8 :at {:beat 5}}
                                            {:id "ramp-on-eight" :op :param/ramp :instance-id ramp-id :param :level
                                             :to 1.0 :over {:beats 1} :at {:beat 8}}]})]
        (show/tick! rt 25)
        (is (= [:pending :pending :accepted]
               (mapv #(-> % (deref 1000 ::missing) :status) [beat-cue bar-cue plan])))
        (reduce (fn [frames t]
                  (if-let [bpm (get tempo-changes t)]
                    (is (= :accepted (:status (at! rt t {:op :transport/set :transport {:bpm bpm}}))))
                    (show/tick! rt t))
                  (cond-> frames (contains? marks t) (assoc t (sample))))
                (sorted-map) times))
      (finally (show/stop! rt)))))

(defn- check-boundary-frames [frames [before-five five after-five] [before-eight eight after-eight]
                              [before-nine nine after-nine]]
  (let [pending-five {:status :pending :due-beat 5N}
        pending-eight {:status :pending :due-beat 8N}
        fired-five {:status :fired :due-beat 5N :admitted-at {:beat 5.0 :time-ms five}}
        fired-eight {:status :fired :due-beat 8N :admitted-at {:beat 8.0 :time-ms eight}}
        set-outcome ["set-on-five" :fired 5.0 five]
        ramp-outcome ["ramp-on-eight" :fired 8.0 eight]]
    (testing "the beat-grid cue and scheduled set first reach the wire at beat five"
      (is (< (:beat (frames before-five)) 5.0))
      (is (= {:cues [pending-five pending-eight] :upcoming ["set-on-five" "ramp-on-eight"]
              :recent [] :ramps [] :dmx [0 0 0 0]}
             (dissoc (frames before-five) :beat)))
      (is (= {:beat 5.0 :cues [fired-five pending-eight] :upcoming ["ramp-on-eight"]
              :recent [set-outcome] :ramps [] :dmx [255 0 204 0]}
             (frames five)))
      (is (> (:beat (frames after-five)) 5.0))
      (is (= (dissoc (frames five) :beat) (dissoc (frames after-five) :beat))))
    (testing "the bar-grid cue and ramp start together at beat eight"
      (is (< (:beat (frames before-eight)) 8.0))
      (is (= (dissoc (frames five) :beat) (dissoc (frames before-eight) :beat)))
      (is (= {:beat 8.0 :cues [fired-five fired-eight] :upcoming []
              :recent [set-outcome ramp-outcome] :ramps [["ramp-on-eight" 8.0 9.0]]
              :dmx [255 255 204 0]}
             (frames eight)))
      (is (> (:beat (frames after-eight)) 8.0))
      (is (= (dissoc (frames eight) :beat :dmx) (dissoc (frames after-eight) :beat :dmx)))
      (is (< 0 (peek (:dmx (frames after-eight))) 255)))
    (testing "the ramp completes exactly once at beat nine"
      (is (= [["ramp-on-eight" 8.0 9.0]] (:ramps (frames before-nine))))
      (is (< (peek (:dmx (frames before-nine))) 255))
      (is (= {:beat 9.0 :cues [fired-five fired-eight] :upcoming []
              :recent [set-outcome ramp-outcome ["ramp-on-eight" :completed 9.0 nine]]
              :ramps [] :dmx [255 255 204 255]}
             (frames nine)))
      (is (= (dissoc (frames nine) :beat) (dissoc (frames after-nine) :beat))))))

(deftest exact-cue-boundaries-are-independent-of-owner-tick-partition
  (let [five [(Math/nextDown 2500.0) 2500 2525]
        eight [(Math/nextDown 4000.0) 4000 4025]
        nine [4475 4500 4525]
        marks (into #{(Math/nextUp 2500.0) (Math/nextUp 4000.0)} (concat five eight nine))
        dense (boundary-scenario 25 {} marks)]
    (check-boundary-frames dense five eight nine)
    (is (< 5.0 (:beat (dense (Math/nextUp 2500.0)))))
    (is (< 8.0 (:beat (dense (Math/nextUp 4000.0)))))
    (doseq [period [100 5000]]
      (is (= dense (boundary-scenario period {} marks)) (str "frame spacing " period)))))

(deftest posting-a-cue-on-a-fractional-bar-line-fires-on-that-owner-tick
  (let [line (/ 5.0 7.0)
        next-line (/ 10.0 7.0)
        meter {:beats-per-bar 5/7 :bars-per-phrase 4}]
    ;; At 500/7 BPM each bar takes 600 ms.
    (doseq [[sample-ms sample-beat due-beat fire-ms] [[(Math/nextDown 600.0) (Math/nextDown line) line 600]
                                                     [600 line line 600]
                                                     [(Math/nextUp 600.0) (Math/nextUp line) next-line 1200]]]
      (testing (str "posting at beat " sample-beat)
        (let [{:keys [rt packets]} (harness (update (live-model) :transport assoc :bpm 500/7 :meter meter))
              output #(dimmer (peek @packets))]
          (try
            (show/tick! rt sample-ms)
            (is (= sample-beat (beat rt)))
            (is (= 0 (output)))
            (let [posted (at! rt sample-ms {:op :schedule/post :source {:adapter :repl :session-id "boundary"}
                                            :events [{:id "fractional-bar-cue" :op :cue/launch :cue-id :wash
                                                      :grid {:bars 1}
                                                      :launch {:mode :persistent :params {:level 1.0}}}]})]
              (is (= {:status :accepted :due-beats [due-beat]} (select-keys posted [:status :due-beats])))
              (when (< sample-ms fire-ms)
                (is (= 0 (output)))
                (show/tick! rt fire-ms)))
            (is (= 255 (output)))
            (is (= [["fractional-bar-cue" :fired due-beat fire-ms]]
                   (mapv (juxt :event-id :status :at-beat :time-ms) (recent rt))))
            (finally (show/stop! rt))))))))

(deftest tempo-changes-preserve-the-exact-cue-and-ramp-boundaries
  ;; Beat two at 1000 ms, then 750 ms per beat until beat 8.5 at 5875 ms.
  (let [five [(Math/nextDown 3250.0) 3250 3275]
        eight [5475 5500 5525]
        nine [6350 6375 6400]
        marks (into #{1000 5875} (concat five eight nine))
        frames (boundary-scenario 25 {1000 80.0, 5875 60.0} marks)]
    (is (= 2.0 (:beat (frames 1000))))
    (is (= 8.5 (:beat (frames 5875))))
    (check-boundary-frames frames five eight nine)))

(deftest restoring-a-paused-show-resumes-toward-its-exact-cue-boundary
  (let [{:keys [rt packets]} (harness)
        play! (fn [t playing?]
                (is (= :accepted (:status (at! rt t {:op :transport/set :transport {:playing? playing?}})))))]
    (try
      (is (= :accepted (:status (at! rt 25 {:op :schedule/post :source agent
                                            :events [{:id "on-five" :op :cue/launch :cue-id :wash
                                                      :launch {:mode :persistent :params {:level 1.0}}
                                                      :at {:beat 5}}]}))))
      (doseq [t (range 50 1250 25)] (show/tick! rt t))
      (play! 1250 false)
      (show/tick! rt 5000)
      (is (= 2.5 (beat rt)))
      (let [backup (show/export-show-source rt)]
        (play! 5000 true)
        (show/tick! rt 6000)
        (is (= 4.5 (beat rt)))
        (let [restore (show/submit! rt :import {:source backup})]
          (show/tick! rt 6100)
          (is (= :accepted (:status (deref restore 1000 ::missing)))))
        (is (= {:beat 2.5 :playing? false}
               (select-keys (:transport (show/snapshot rt)) [:beat :playing?])))
        (play! 7000 true)
        (doseq [t (range 7025 8250 25)] (show/tick! rt t))
        (is (< (beat rt) 5.0))
        (is (= 0 (dimmer (peek @packets))))
        (is (empty? (recent rt)))
        (show/tick! rt 8250)
        (is (= 5.0 (beat rt)))
        (is (= 255 (dimmer (peek @packets))))
        (show/tick! rt 8275)
        (is (= [["on-five" :fired 5.0 8250]] (mapv (juxt :event-id :status :at-beat :time-ms) (recent rt)))))
      (finally (show/stop! rt)))))

(defn- ramp-scenario
  "Launch a wash, ramp it 0 -> 1 over 8 beats with ease-in-out, halve the tempo
  halfway through and return every frame's [time beat dmx] plus the final state."
  []
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            posted (at! rt 250 {:op :param/ramp :event-id "swell" :label "Swell" :instance-id id :param :level
                                :to 1.0 :over {:beats 8} :curve :ease-in-out :source agent})
            frame (fn [t] [t (beat rt) (dimmer (peek @packets))])
            first-frame (frame 250)
            before (mapv (fn [t] (show/tick! rt t) (frame t)) (range 375 2250 125))
            tempo (at! rt 2250 {:op :transport/set :transport {:bpm 60.0} :source {:adapter :repl :session-id "r"}})
            mid (frame 2250)
            committed-mid [(level rt id)]
            projection (show/schedule rt)
            after (mapv (fn [t] (show/tick! rt t) (frame t)) (range 2500 6500 250))]
        {:id id :posted posted :tempo tempo :projection projection :frames-meta {:committed-mid committed-mid}
         :frames (into [first-frame] (concat before [mid] after))
         :level (level rt id) :recent (recent rt) :ramps (get-in (show/snapshot rt) [:schedule :ramps])
         :history (get-in @(:state rt) [:model :control :history])
         :packets @packets})
      (finally (show/stop! rt)))))

(deftest param-ramp-matches-the-easing-curve-across-a-mid-ramp-tempo-change
  (let [{:keys [posted tempo projection frames level recent ramps packets id history frames-meta]} (ramp-scenario)
        expected (fn [b] (* 255.0 (easing/sample :ease-in-out (/ (- b 0.5) 8.0))))]
    (is (= :accepted (:status posted)))
    (is (= ["swell"] (:event-ids posted)))
    (is (= [0.5] (:due-beats posted)) "the receipt shows the resolved due beat")
    (is (= :accepted (:status tempo)))
    (testing "every captured frame matches the curve sampled at that frame's beat within DMX quantization"
      (doseq [[t b value] frames]
        (is (<= (Math/abs (- value (expected b))) 1.0) (pr-str {:time t :beat b :dmx value :expected (expected b)}))))
    (testing "the projection describes the running ramp"
      (let [ramp (first (:ramps projection))]
        (is (= {:event-id "swell" :label "Swell" :category :ramp :from 0.0 :to 1.0 :curve :ease-in-out
                :unit :beats :over {:beats 8} :start 0.5 :end 8.5
                :destination {:target :param :instance-id id :param :level}}
               (select-keys ramp [:event-id :label :category :from :to :curve :unit :over :start :end :destination])))
        (is (= :agent (get-in ramp [:source :adapter])))
        (is (not (contains? ramp :progress)) "live progress is derived from the transport, not published per frame")))
    (testing "mid-ramp values are a frame overlay; the committed parameter keeps its start value"
      (is (every? #(= 0.0 %) (:committed-mid frames-meta))))
    (testing "the remaining four beats take twice as long after the tempo halves"
      (let [by-time (into {} (map (fn [[t b v]] [t [b v]])) frames)]
        (is (= 4.5 (first (by-time 2250))))
        (is (<= 127 (second (by-time 2250)) 128))
        (is (= 8.0 (first (by-time 5750))))
        (is (< (second (by-time 5750)) 255))
        (is (= [8.5 255] (by-time 6250)))))
    (is (= 1.0 level))
    (is (empty? ramps))
    (is (= {:event-id "swell" :status :completed :category :ramp}
           (select-keys (last recent) [:event-id :status :category])))
    (is (some #(= {:op :param/set :instance-id id :param :level :value 1.0}
                  (select-keys (:command %) [:op :instance-id :param :value]))
              (vals history))
        "the finished ramp commits its exact target through the shared reducer")
    (testing "replaying the same command log gives identical ArtDmx output"
      (is (= packets (:packets (ramp-scenario)))))))

(defn- launch-scenario []
  (let [{:keys [rt packets]} (harness)
        manager (connections/sync (:connections rt))
        clock! (fn [position at discontinuity?]
                 (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms at
                                                    :beat position :bpm 120 :playing? true :confidence 1
                                                    :discontinuity? discontinuity?}))
        step! (fn [position at & [discontinuity?]]
                (clock! position at (boolean discontinuity?))
                (show/tick! rt at)
                {:beat (beat rt) :dmx (dimmer (peek @packets))
                 :instances (count (get-in @(:state rt) [:model :instances]))})]
    (try
      (sync/select-source! manager :midi-clock)
      (clock! 0.0 100 false)
      (let [posted (at! rt 100 {:op :schedule/post :command-id "plan-1" :source agent
                                :events [{:id "drop" :label "Drop" :op :cue/launch :cue-id :wash
                                          :launch {:mode :persistent :params {:level 1.0}} :at {:bar 2}}
                                         {:id "outro" :op :cue/launch :cue-id :wash :at {:bar 4}}]})
            upcoming (get-in (show/snapshot rt) [:schedule :upcoming])
            frames [(step! 7.5 200) (step! 7.9 300) (step! 8.1 400)]
            launched (first (vals (get-in @(:state rt) [:model :instances])))
            seek (step! 20.0 500 true)
            after-seek (show/schedule rt)
            looped [(step! 6.0 600 true) (step! 8.5 700) (step! 16.5 800) (step! 17.0 900)]]
        {:posted posted :upcoming upcoming :frames frames :launched launched :seek seek
         :after-seek after-seek :looped looped :packets @packets})
      (finally (show/stop! rt)))))

(deftest scheduled-launch-fires-on-the-crossing-frame-and-a-seek-reports-the-miss-once
  (let [{:keys [posted upcoming frames launched seek after-seek looped packets]} (launch-scenario)]
    (is (= :accepted (:status posted)))
    (is (= [["drop" 8.0 :absolute :cue "Drop"] ["outro" 16.0 :absolute :cue nil]]
           (mapv (juxt :event-id :due-beat :anchor :category :label) upcoming)))
    (is (= [[7.5 0 0] [7.9 0 0] [8.1 255 1]] (mapv (juxt :beat :dmx :instances) frames))
        "the launch fires on the frame that crosses bar 2, not before")
    (is (= 8.1 (:started-at-beat launched)))
    (is (= :agent (get-in launched [:source :adapter])))
    (is (= "drop" (get-in launched [:source :scheduled-event-id])))
    (is (= 1 (:instances seek)))
    (is (empty? (:upcoming after-seek)))
    (is (= [["drop" :fired nil] ["outro" :missed :clock-discontinuity]]
           (mapv (juxt :event-id :status :reason) (:recent after-seek))))
    (is (= [20.0 400] ((juxt :at-beat :time-ms) (first (:recent after-seek)))) "the forward seek moves the fired outcome with the transport")
    (is (= [20.0 500] ((juxt :at-beat :time-ms) (second (:recent after-seek))))
        "the missed outcome carries the seek frame's beat and time, not the previous frame's")
    (is (= [1 1 1 1] (mapv :instances looped)) "looping back past bar 2 and bar 4 fires neither again")
    (is (= [["drop" :fired nil] ["outro" :missed :clock-discontinuity]]
           (mapv (juxt :event-id :status :reason) (:recent after-seek))))
    (testing "replaying the same command and clock log gives identical ArtDmx output"
      (is (= packets (:packets (launch-scenario)))))))

(defn- clocked-harness
  "A harness following an injected MIDI clock. step! samples beat at time-ms
  (a forward seek when epoch? marks a new source epoch) and runs one owner tick."
  []
  (let [{:keys [rt] :as h} (harness)
        manager (connections/sync (:connections rt))
        step! (fn [position time-ms & [epoch?]]
                (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms time-ms
                                                   :beat position :bpm 120 :playing? true :confidence 1
                                                   :discontinuity? (boolean epoch?)})
                (show/tick! rt time-ms))]
    (sync/select-source! manager :midi-clock)
    (assoc h :step! step!)))

(deftest manual-transport-starts-from-the-sought-source-position
  (let [{:keys [rt step! packets]} (clocked-harness)
        manager (connections/sync (:connections rt))
        selection-epoch #(get-in (show/snapshot rt) [:transport :source-selection-epoch])]
    (try
      (step! 14.5 7250 true)
      (let [manual-epoch (inc (selection-epoch))
            launch! (fn [id]
                      (show/submit! rt :cue-schedule {:grid {:phrases 1}
                                                      :command (boundary-cue id :left 1.0)}))]
        (sync/select-source! manager :manual)
        (show/tick! rt 7250)
        (is (= 14.5 (beat rt)))
        (is (= manual-epoch (selection-epoch)))
        (let [queued (launch! "next-phrase")]
          (show/tick! rt 7275)
          (is (= {:status :pending :due-beat 16N}
                 (select-keys (deref queued 1000 ::missing) [:status :due-beat]))))
        (doseq [t (range 7300 8000 25)] (show/tick! rt t))
        (show/tick! rt (Math/nextDown 8000.0))
        (is (= (Math/nextDown 16.0) (beat rt)))
        (is (= :pending (:status (show/quantized-cue-status rt "next-phrase"))))
        (is (= 0 (dimmer (peek @packets))))
        (let [launch (launch! "on-grid")]
          (show/tick! rt 8000)
          (is (= 16.0 (beat rt)))
          (is (= manual-epoch (selection-epoch)))
          (is (= {:status :pending :due-beat 16N}
                 (select-keys (deref launch 1000 ::missing) [:status :due-beat])))
          (doseq [id ["next-phrase" "on-grid"]]
            (is (= {:status :fired :due-beat 16N :admitted-at {:beat 16.0 :time-ms 8000}}
                   (select-keys (show/quantized-cue-status rt id) [:status :due-beat :admitted-at]))))
          (is (= 255 (dimmer (peek @packets)))))
        (show/tick! rt (Math/nextUp 8000.0))
        (is (= (Math/nextUp 16.0) (beat rt))))
      (finally (show/stop! rt)))))

(deftest owner-uses-the-same-binary-rounding-for-cue-grid-lines
  ;; Each bar lasts 600 ms and its exact beat lies midway between two doubles.
  ;; The nearest even double is above the first midpoint and below the second.
  (doseq [[bar-beats published] [[9007199254740995/9007199254740992 1.0000000000000004]
                                 [9007199254741005/9007199254740992 1.0000000000000013]]]
    (testing (str "a one-bar grid with " bar-beats " beats per bar")
      (let [{:keys [rt packets]}
            (harness (-> (live-model)
                         (update :transport assoc :bpm (* 100 bar-beats)
                                 :meter {:beats-per-bar bar-beats :bars-per-phrase 4})
                         (update-in [:rig :fixtures] conj {:id :right :universe 1 :address 2
                                                         :channels {:dimmer 1}})))
            output #(mapv (fn [address] (bit-and 255 (nth (peek @packets) address))) [18 19])]
        (try
          (let [queued (show/submit! rt :cue-schedule {:grid {:bars 1}
                                                      :command (boundary-cue "quantized" :left 1.0)})]
            (show/tick! rt 599)
            (is (= {:status :pending :due-beat bar-beats}
                   (select-keys (deref queued 1000 ::missing) [:status :due-beat]))))
          (is (= [published] (mapv :due-beat (:pending-cue-launches (show/snapshot rt)))))
          (is (= [0 0] (output)))
          (let [posted (at! rt 600 {:op :schedule/post :source {:adapter :repl :session-id "boundary"}
                                   :events [{:id "posted" :op :cue/launch :cue-id :wash :grid {:bars 1}
                                             :launch {:mode :persistent :params {:level 1.0}}}]})]
            (is (= {:status :accepted :due-beats [published]}
                   (select-keys posted [:status :due-beats]))))
          (is (= published (beat rt)))
          (is (= {:status :fired :due-beat bar-beats :admitted-at {:beat published :time-ms 600}}
                 (select-keys (show/quantized-cue-status rt "quantized") [:status :due-beat :admitted-at])))
          (is (= [["posted" :fired published 600]]
                 (mapv (juxt :event-id :status :at-beat :time-ms) (recent rt))))
          (is (= [255 255] (output)))
          (finally (show/stop! rt)))))))

(defn- due [rt] (mapv (juxt :event-id :due-beat) (:upcoming (show/schedule rt))))

(defn- outcomes [rt] (mapv (juxt :event-id :status :reason) (recent rt)))

(defn- post-bar-two! [rt time-ms]
  (at! rt time-ms {:op :schedule/post :source agent
                   :events [{:id "next-bar" :op :cue/launch :cue-id :wash :grid {:bars 1}}
                            {:id "bar-2" :op :cue/launch :cue-id :wash :at {:bar 2}}]}))

(defn- tempo-only-link-harness []
  (let [{:keys [rt] :as h} (harness)
        manager (connections/sync (:connections rt))]
    (sync/configure! manager {:selected-source :ableton-link :link {:follow-transport? false}})
    (session/apply-clock! manager nil {:type :clock :source-id :ableton-link :time-ms 100
                                       :beat 7.9 :bpm 120.0 :playing? true :confidence 1.0})
    (show/tick! rt 100)
    (assoc h :lose-link! (fn [time-ms]
                           (session/apply-clock! manager nil {:type :source/lost :source-id :ableton-link :time-ms time-ms})
                           (show/tick! rt time-ms)))))

(deftest a-phase-nudge-keeps-grid-and-position-targets-and-a-seek-requantizes
  ;; #936: a backward Link correction just past a bar line used to re-quantize a
  ;; next-bar :grid event onto the bar just crossed, so it fired a bar early.
  (let [{:keys [rt step!]} (clocked-harness)
        post! (fn [time-ms & events]
                (at! rt time-ms {:op :schedule/post :source agent
                                 :events (mapv #(assoc % :op :cue/launch :cue-id :wash) events)}))]
    (try
      (step! 3.9 100)
      (is (= :accepted (:status (post! 100 {:id "on-four" :grid {:bars 1}} {:id "bar-2" :at {:bar 2}}))))
      (is (= [["on-four" 4.0] ["bar-2" 8.0]] (due rt)))
      (testing "a backward nudge before the bar line keeps the boundary ahead"
        (step! 3.96 130)
        (step! 3.86 160)
        (is (= [["on-four" 4.0] ["bar-2" 8.0]] (due rt)))
        (is (empty? (recent rt))))
      (step! 4.03 190)
      (is (= [["on-four" :fired nil]] (outcomes rt)))
      (is (= :accepted (:status (post! 190 {:id "next-bar" :grid {:bars 1}}))))
      (is (= [["bar-2" 8.0] ["next-bar" 8.0]] (due rt)))
      (testing "a quarter-beat nudge across the bar line moves no target and fires nothing early or twice"
        (step! 3.78 220)
        (is (= 3.78 (beat rt)))
        (is (= [["bar-2" 8.0] ["next-bar" 8.0]] (due rt)))
        (is (= [["on-four" :fired nil]] (outcomes rt)))
        (step! 4.06 250)
        (step! 7.9 300)
        (is (= [["bar-2" 8.0] ["next-bar" 8.0]] (due rt)))
        (is (= [["on-four" :fired nil]] (outcomes rt))))
      (testing "the pure owner rebase agrees in both directions, as in the issue's reproduction"
        (let [model (:model @(:state rt))
              nudged #(mapv (juxt :event-id :due-beat)
                            (:upcoming (subscribers/schedule-view (clock/rebase model {:beat (+ 7.9 %)}))))]
          (is (= [["bar-2" 8.0] ["next-bar" 8.0]] (nudged -0.2) (nudged -0.1) (nudged 0.05)))
          (is (= [["bar-2" 8.0] ["next-bar" 8.0]] (nudged 0.2))
              "a forward nudge across the bar line leaves both due now, not missed")
          (is (= [["next-bar" 4.0] ["bar-2" 8.0]] (nudged -3.9))
              "a backward seek beyond the tolerance re-quantizes the grid event")))
      (step! 8.02 330)
      (is (= [["on-four" :fired nil] ["bar-2" :fired nil] ["next-bar" :fired nil]] (outcomes rt)))
      (step! 7.95 360)
      (step! 8.1 400)
      (is (= 3 (count (outcomes rt))) "re-crossing bar 2 after a nudge fires nothing twice")
      (is (= 3 (count (get-in @(:state rt) [:model :instances]))))
      (testing "a real backward seek re-quantizes :grid events and keeps later positions"
        (is (= :accepted (:status (post! 400 {:id "seek-grid" :grid {:bars 1}} {:id "bar-4" :at {:bar 4}}
                                         {:id "phrase" :grid {:phrases 1}}))))
        (is (= [["seek-grid" 12.0] ["bar-4" 16.0] ["phrase" 16.0]] (due rt)))
        (step! 2.0 450)
        (is (= [["seek-grid" 4.0] ["bar-4" 16.0] ["phrase" 16.0]] (due rt)))
        (step! 4.02 500)
        (step! 4.1 530)
        (is (= [["bar-4" 16.0] ["phrase" 16.0]] (due rt)))
        (is (= ["seek-grid" :fired nil] (peek (outcomes rt))))
        (is (= 4 (count (outcomes rt))) "it fires once on the new timeline"))
      (testing "a real forward seek misses passed positions and re-quantizes :grid events"
        (step! 20.0 560 true)
        (is (= [["phrase" 32.0]] (due rt)))
        (is (= ["bar-4" :missed :clock-discontinuity] (peek (outcomes rt))))
        (is (= 4 (count (get-in @(:state rt) [:model :instances])))))
      (finally (show/stop! rt)))))

(deftest a-short-explicit-source-epoch-change-still-seeks
  (let [{:keys [rt step!]} (clocked-harness)]
    (try
      (step! 7.9 100)
      (let [posted (post-bar-two! rt 100)]
        (is (= :accepted (:status posted)))
        (is (= [["next-bar" 8.0] ["bar-2" 8.0]] (due rt)))
        (let [model (:model @(:state rt))
              next-epoch (inc (get-in model [:transport :source-epoch]))
              sought (clock/rebase model {:beat 8.1 :source-epoch next-epoch})]
          (is (= [["next-bar" 12.0]]
                 (mapv (juxt :event-id :due-beat) (:upcoming (subscribers/schedule-view sought))))))
        (step! 8.1 130 true)
        (is (= [["next-bar" 12.0]] (due rt)))
        (is (= [["bar-2" :missed :clock-discontinuity]] (outcomes rt)))
        (is (empty? (get-in @(:state rt) [:model :instances]))))
      (finally (show/stop! rt)))))

(deftest a-link-tempo-nudge-keeps-the-target-and-a-meter-seek-uses-the-new-grid
  (let [{:keys [rt]} (harness)
        manager (connections/sync (:connections rt))
        step! (fn [time-ms beat changes]
                (session/apply-clock! manager nil
                  (merge {:type :clock :source-id :ableton-link :time-ms time-ms
                          :beat beat :bpm 120.0 :playing? true :confidence 1.0} changes))
                (show/tick! rt time-ms))]
    (try
      (sync/configure! manager {:selected-source :ableton-link :link {:follow-transport? true}})
      (step! 100 4.03 {})
      (is (= :accepted (:status (post-bar-two! rt 100))))
      (is (= [["next-bar" 8.0] ["bar-2" 8.0]] (due rt)))
      (let [grid-generation @(:grid-clock rt)
            presentation-generation @(:presentation-clock rt)]
        (step! 125 3.78 {:bpm 90.0})
        (is (= {:beat 3.78 :bpm 90.0}
               (select-keys (:transport (show/snapshot rt)) [:beat :bpm])))
        (is (= [["next-bar" 8.0] ["bar-2" 8.0]] (due rt)))
        (is (= [grid-generation (inc presentation-generation)]
               [@(:grid-clock rt) @(:presentation-clock rt)]))
        (is (empty? (recent rt)))
        (step! 150 3.78 {:bpm 90.0 :discontinuity? true :meter {:beats-per-bar 3 :bars-per-phrase 4}})
        (is (= [["next-bar" 6.0] ["bar-2" 8.0]] (due rt)))
        (is (= [(inc grid-generation) (+ 2 presentation-generation)]
               [@(:grid-clock rt) @(:presentation-clock rt)]))
        (step! 200 6.02 {:bpm 90.0 :meter {:beats-per-bar 3 :bars-per-phrase 4}})
        (is (= [["bar-2" 8.0]] (due rt)))
        (is (= [["next-bar" :fired nil]] (outcomes rt))))
      (finally (show/stop! rt)))))

(deftest a-local-tick-after-link-loss-fires-scheduled-actions-it-crosses
  (let [{:keys [rt lose-link!]} (tempo-only-link-harness)]
    (try
      (is (= :accepted (:status (post-bar-two! rt 100))))
      (is (= [["next-bar" 8.0] ["bar-2" 8.0]] (due rt)))
      (let [generation @(:presentation-clock rt)]
        (lose-link! 200)
        (is (= 8.1 (beat rt)))
        (is (= (inc generation) @(:presentation-clock rt)))
        (is (= [["next-bar" :fired nil] ["bar-2" :fired nil]] (outcomes rt))))
      (finally (show/stop! rt)))))

(deftest a-local-resume-without-a-link-peer-keeps-scheduled-actions
  (let [{:keys [rt lose-link!]} (tempo-only-link-harness)]
    (try
      (lose-link! 100)
      (is (= :accepted (:status (post-bar-two! rt 100))))
      (at! rt 100 {:op :transport/set :transport {:playing? false}})
      (show/tick! rt 110)
      (at! rt 200 {:op :transport/set :transport {:playing? true}})
      (let [generation @(:presentation-clock rt)]
        (is (= [["next-bar" 8.0] ["bar-2" 8.0]] (due rt)))
        (show/tick! rt 300)
        (is (= 8.1 (beat rt)))
        (is (= generation @(:presentation-clock rt)))
        (is (= [["next-bar" :fired nil] ["bar-2" :fired nil]] (outcomes rt))))
      (finally (show/stop! rt)))))

(deftest superseding-ramp-continues-without-a-jump-and-a-human-gesture-cancels
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            _ (at! rt 250 {:op :param/ramp :event-id "up" :instance-id id :param :level :to 1.0
                           :over {:beats 8} :source agent})
            frames (mapv (fn [t] (show/tick! rt t) (dimmer (peek @packets))) (range 500 2250 250))
            superseded (at! rt 2250 {:op :param/ramp :event-id "down" :instance-id id :param :level :to 0.0
                                     :over {:beats 8} :source agent})
            down-start (dimmer (peek @packets))
            down (mapv (fn [t] (show/tick! rt t) (dimmer (peek @packets))) (range 2500 3500 250))
            series (concat frames [down-start] down)
            ramp (first (get-in (show/snapshot rt) [:schedule :ramps]))]
        (is (= :accepted (:status superseded)))
        (is (= {:event-id "up" :status :cancelled :reason :superseded :by "down" :value 0.5}
               (select-keys (last (filter #(= "up" (:event-id %)) (recent rt))) [:event-id :status :reason :by :value])))
        (is (= 0.5 (:from ramp)) "the new ramp starts from the old ramp's value at its start beat")
        (is (<= 127 down-start 128))
        (is (every? #(<= (Math/abs (long %)) 17) (map - (rest series) series))
            (str "no frame-to-frame jump: " (vec series)))
        (testing "a human gesture on the same parameter cancels the running ramp and records why"
          (let [gesture {:instance-id id :param :level :control-id :encoder-1 :gesture-id :g1
                         :source {:adapter :push-3 :session-id "push"}}
                operator {:operator-id :front-of-house}
                begun (at! rt 3500 (assoc gesture :op :gesture/begin) operator)
                sampled (at! rt 3750 (assoc gesture :op :gesture/sample :sequence 1 :value 0.9) operator)]
            (is (= :accepted (:status begun)))
            (is (= :accepted (:status sampled)))
            (is (empty? (get-in (show/snapshot rt) [:schedule :ramps])))
            (is (= {:event-id "down" :status :cancelled :reason :human-override :time-ms 3500}
                   (select-keys (last (recent rt)) [:event-id :status :reason :time-ms]))
                "the override carries the gesture command's time, not the previous frame's")
            (is (= :gesture/begin (get-in (last (recent rt)) [:by :op])))
            (show/tick! rt 4000)
            (is (= 0.9 (level rt id)) "the human value stays; the ramp no longer writes"))))
      (finally (show/stop! rt)))))

(defn- batch-events [bad-index]
  (vec (for [i (range 16)]
         (let [at {:beat (+ 4 i)}
               event (case (mod i 4)
                       0 {:op "cue/launch" :cue-id "wash" :at at}
                       1 {:op "param/ramp" :cue-id "wash" :param "level" :to 0.5 :over {:beats 2} :curve "sine" :at at}
                       2 {:op "instance/end" :cue-id "wash" :at at}
                       3 {:op "variable/set" :variable "section" :value i :at at})]
           (cond-> (assoc event :id (str "e" i) :label (str "Event " i))
             (= i bad-index) (assoc :curve "wobble"))))))

(defn- agent-tool! [rt tool arguments command-id]
  (let [result (future (show/dispatch-tool! rt tool arguments {:command-id command-id :run-id "agent-run"}))]
    ;; dispatch-tool! waits for the owner; drive bounded ticks until it answers.
    (loop [n 0]
      (when (and (not (realized? result)) (< n 400))
        (show/tick! rt (inc (get-in @(:state rt) [:model :time-ms])))
        (Thread/sleep 5)
        (recur (inc n))))
    (deref result 1000 ::timeout)))

(deftest a-batch-of-sixteen-agent-events-validates-atomically-and-projects-in-order
  (let [{:keys [rt]} (harness)
        tool! (partial agent-tool! rt)]
    (try
      (let [rejected (tool! "schedule_events" {:events (batch-events 13)} "batch-bad")]
        (is (= :rejected (:status rejected)))
        (is (= :invalid-schedule (:code rejected)))
        (is (re-find #"Event 13" (:message rejected)))
        (is (empty? (get-in (show/snapshot rt) [:schedule :upcoming])) "one bad event rejects all sixteen"))
      (let [accepted (tool! "schedule_events" {:events (batch-events nil)} "batch-good")
            {:keys [upcoming]} (show/schedule rt)
            compact (show/dispatch-tool! rt "inspect_schedule" {} {:run-id "agent-run"})]
        (is (= :accepted (:status accepted)))
        (is (= (mapv #(str "e" %) (range 16)) (:event-ids accepted)))
        (is (= (mapv #(str "e" %) (range 16)) (mapv :event-id upcoming)))
        (is (= (take 16 (cycle [:cue :ramp :instance :variable])) (map :category upcoming)))
        (is (= (mapv #(double (+ 4 %)) (range 16)) (mapv :due-beat upcoming)))
        (is (every? #(= {:adapter :agent :session-id "agent-run"} (:source %)) upcoming))
        (is (= {:target :param :param :level :to 0.5 :over {:beats 2} :curve :sine
                :select {:ids [:wash] :pick :all}}
               (select-keys (second upcoming) [:target :param :to :over :curve :select])))
        (is (= [4.0 "e0" :cue/launch "Event 0"] (first (:upcoming compact))))
        (is (= 16 (count (:upcoming compact))))
        (testing "REPL and Studio read one projection"
          (is (= (show/schedule rt) (:schedule (show/snapshot rt)))))
        (testing "agents cannot schedule master or blackout, and cannot cancel or move other posters' events"
          (let [master (tool! "schedule_events" {:events [{:id "m" :op "master/set" :value 0.2 :in {:bars 1}}]} "agent-master")
                blackout (tool! "schedule_events" {:events [{:id "b" :op "blackout/set" :value true :in {:bars 1}}]} "agent-blackout")]
            (is (= :rejected (:status master)))
            (is (re-find #"authoritative" (:message master)))
            (is (= :rejected (:status blackout))))
          (at! rt (inc (get-in @(:state rt) [:model :time-ms]))
               {:op :schedule/post :source {:adapter :repl :session-id "fod"}
                :events [{:id "human" :op :cue/launch :cue-id :wash :in {:bars 8}}]})
          (let [denied (tool! "cancel_scheduled" {:event-ids ["human"]} "agent-cancel-other")
                compact (show/dispatch-tool! rt "inspect_schedule" {} {:run-id "agent-run"})
                move (at! rt (inc (get-in @(:state rt) [:model :time-ms]))
                          {:op :schedule/move :event-id "human" :at {:bar 20} :source {:adapter :agent :session-id "agent-run"}})]
            (is (= [] (:event-ids denied)) "an agent's cancel only matches what it posted")
            (is (some #(= "human" (second %)) (:upcoming compact)))
            (is (= :rejected (:status move)))
            (is (re-find #"poster or a human" (:message move)))
            (show/cancel-events! rt {:event-ids ["human"]})
            (show/tick! rt (inc (get-in @(:state rt) [:model :time-ms])))))
        (testing "cancel by source withdraws everything that agent run posted"
          (let [cancelled (tool! "cancel_scheduled" {:mine? true} "cancel-mine")]
            (is (= :accepted (:status cancelled)))
            (is (= 16 (count (:event-ids cancelled))))
            (is (empty? (:upcoming (show/schedule rt))))
            (is (= :cancelled (:status (last (:recent (show/schedule rt)))))))))
      (finally (show/stop! rt)))))

(deftest registry-actions-reach-agents-and-the-scheduler
  ;; #1326: run_action and {:op :action/run} resolve through the action registry
  ;; and keep the owner's authority rules.
  (let [{:keys [rt]} (harness)
        tool! (partial agent-tool! rt)
        post! (fn [source events]
                (at! rt (inc (get-in @(:state rt) [:model :time-ms])) {:op :schedule/post :source source :events events}))]
    (try
      (testing "agents can start and stop the clock through run_action"
        (let [played (tool! "run_action" {:id "show/play"} "play")]
          (is (= :accepted (:status played)) (pr-str played))
          (is (true? (get-in @(:state rt) [:model :transport :playing?]))))
        (let [paused (tool! "run_action" {:id "show/pause"} "pause")]
          (is (= :accepted (:status paused)) (pr-str paused))
          (is (false? (get-in @(:state rt) [:model :transport :playing?])))))
      (testing "human master, blackout and holds stay with people"
        (doseq [[id args] [["show/blackout-set" {:value true}] ["show/master-set" {:value 0.1}] ["show/clear-holds" nil]]]
          (let [refused (tool! "run_action" (cond-> {:id id} args (assoc :args args)) (str "refuse-" id))]
            (is (= :rejected (:status refused)) id)
            (is (= :action-refused (:code refused)) id))))
      (testing "unknown ids, Studio-only actions and bad args are refused with the reason"
        (is (re-find #"Unknown action" (:message (tool! "run_action" {:id "show/nope"} "unknown"))))
        (is (re-find #"only in Studio" (:message (tool! "run_action" {:id "palette/open"} "studio-only"))))
        (is (re-find #"Unknown argument" (:message (tool! "run_action" {:id "show/pause" :args {:op "master/set"}} "smuggle")))))
      (testing "the scheduler lowers :action/run to the action it runs"
        (let [posted (post! {:adapter :repl :session-id "fod"}
                            [{:id "dark" :op "action/run" :action "show/blackout-set" :args {:value true} :in {:bars 4}}])
              event (first (filter #(= "dark" (:event-id %)) (:upcoming (show/schedule rt))))]
          (is (= :accepted (:status posted)) (pr-str posted))
          (is (= :blackout/set (:op event)))
          (is (true? (:value event))))
        (show/cancel-events! rt {:event-ids ["dark"]})
        (testing "an agent's :action/run meets the same authority check"
          (let [refused (tool! "schedule_events" {:events [{:id "a" :op "action/run" :action "show/blackout-set"
                                                            :args {:value true} :in {:bars 1}}]} "agent-registry-blackout")]
            (is (= :rejected (:status refused)))
            (is (re-find #"authoritative" (:message refused)))))
        (testing "actions the scheduler can't run are refused"
          (is (= :rejected (:status (post! {:adapter :repl :session-id "fod"}
                                           [{:id "p" :op :action/run :action :show/pause :in {:bars 1}}]))))
          (is (= :rejected (:status (post! {:adapter :repl :session-id "fod"}
                                           [{:id "x" :op :action/run :action :show/blackout-set :args {:value true} :extra 1}]))))))
      (finally (show/stop! rt)))))

(deftest committed-agent-cue-launch-forecast-follows-due-beats-without-playing-the-queue
  (let [model (-> (live-model)
                  (assoc-in [:registry :effects :wash :version] 2)
                  (assoc-in [:registry :versions [:effects :wash 1]] (assoc effect :targets [:left]))
                  (assoc-in [:registry :cues :pinned] {:id :pinned :version 1 :effect-id :wash :effect-version 1})
                  (assoc-in [:registry :cues :exact] {:id :exact :version 1 :effect-id :wash
                                                     :selector {:fixture-ids ["left"]}})
                  ;; Six launches share bar 3 to exercise the forecast, past the #831 look allowance.
                  (assoc-in [:settings :agent-event-limits :looks-per-bar] 16))
        calibration {:value 12.5 :unit :microseconds :provenance {:workload "capture test"}}
        {:keys [rt packets]} (harness model {:launch-unit-cost calibration})
        now #(inc (get-in @(:state rt) [:model :time-ms]))
        row (fn [beat launch-count unestimated-event-count estimated-cost]
              {:due-beat beat :launch-count launch-count :unestimated-event-count unestimated-event-count
               :estimated-cost estimated-cost})]
    (try
      (is (= [] (:beats (show/launch-forecast rt))))
      (let [posted (agent-tool! rt "schedule_events"
                                {:events [{:id "pinned" :op :cue/launch :cue-id "pinned" :at {:bar 2}}
                                          {:id "exact" :op :cue/launch :select {:ids ["exact"]} :at {:beat 8}
                                           :launch {:mode :one-shot :duration {:beats 1} :params {:level 0.8}}}
                                          {:id "move" :op :cue/launch :cue-id "pinned" :at {:beat 12}
                                           :launch {:params {:level 0.6}}}
                                          {:id "wide" :op :cue/launch :cue-id "wash" :at {:beat 12}}
                                          {:id "bad-params" :op :cue/launch :cue-id "exact" :at {:beat 12}
                                           :launch {:params {:level 2}}}
                                          {:id "ambiguous" :op :cue/launch :at {:beat 12}
                                           :select {:ids ["exact" "pinned"] :pick :first}}
                                          {:id "filtered" :op :cue/launch :at {:beat 12}
                                           :select {:ids ["pinned"] :categories [:different]}}
                                          {:id "other" :op :variable/set :variable :section :value 1 :at {:beat 7}}]}
                                "forecast-post")]
        (is (= :accepted (:status posted)))
        (is (= [8.0 8.0 12.0 12.0 12.0 12.0 12.0 7.0] (:due-beats posted))))
      (is (= :accepted (:status (at! rt (now) {:op :schedule/post :source {:adapter :repl :session-id "human"}
                                               :events [{:id "human" :op :cue/launch :cue-id :exact :at {:beat 20}}]}))))
      (testing "read uses only committed state and respects inherited, explicit and filtered targets"
        (let [uncommitted (show/submit! rt {:op :schedule/post :source agent
                                          :events [{:id "uncommitted" :op :cue/launch :cue-id :exact :at {:beat 17}}]})
              before @(:state rt) captured @packets]
          (is (= {:epoch (get-in before [:model :epoch]) :revision (get-in before [:model :revision]) :unit-cost calibration
                  :beats [(row 8.0 2 0 25.0) (row 12.0 1 4 12.5)]}
                 (show/launch-forecast rt)))
          (is (= [(row 8.0 2 0 nil) (row 12.0 1 4 nil)] (:beats (show/launch-forecast rt nil))))
          (is (= [(row 8.0 2 0 0) (row 12.0 1 4 0)]
                 (:beats (show/launch-forecast rt {:value 0 :unit :milliseconds}))))
          (is (identical? before @(:state rt)))
          (is (identical? captured @packets))
          (is (not (realized? uncommitted)))
          (show/tick! rt (now))
          (is (= :accepted (:status (deref uncommitted 1000 ::timeout))))))
      (is (= :accepted (:status (at! rt (now) {:op :schedule/move :event-id "move" :at {:beat 15}
                                               :source {:adapter :repl :session-id "human"}}))))
      (is (= ["pinned" "uncommitted"] (:event-ids (agent-tool! rt "cancel_scheduled"
                                                               {:event-ids ["pinned" "uncommitted"]}
                                                               "forecast-cancel"))))
      (is (= [(row 8.0 1 0 12.5) (row 12.0 0 4 nil) (row 15.0 1 0 12.5)] (:beats (show/launch-forecast rt))))
      (show/tick! rt 4000)
      (is (= 204 (dimmer (peek @packets))) "the one-shot's explicit selector and level are unchanged")
      (is (= [(row 12.0 0 4 nil) (row 15.0 1 0 12.5)] (:beats (show/launch-forecast rt))))
      (show/tick! rt 7500)
      (is (= 153 (dimmer (peek @packets))) "the moved cue launches at its new line with its pinned effect")
      (is (= ["human"] (mapv :event-id (:upcoming (show/schedule rt)))))
      (is (= [] (:beats (show/launch-forecast rt))))
      (is (thrown? clojure.lang.ExceptionInfo (show/launch-forecast rt {:value Double/NaN :unit :milliseconds})))
      (finally (show/stop! rt)))))

(deftest agent-launch-cap-is-shared-by-posts-and-moves-on-the-resolved-beat
  (let [model (-> (live-model)
                  (assoc-in [:settings :agent-launch-budget :launches-per-beat] 2)
                  (assoc-in [:registry :cues :wash :selector] {:fixture-ids [:left]})
                  (assoc-in [:registry :cues :operator] {:id :operator :effect-id :wash :version 1
                                                        :selector {:fixture-ids [:operator]}})
                  (update-in [:rig :fixtures] conj {:id :operator :universe 1 :address 2 :channels {:dimmer 1}}))
        {:keys [rt packets]} (harness model)
        second-agent {:adapter :agent :session-id "second-agent"}
        operator {:adapter :repl :session-id "operator"}
        cue (fn [id] {:id id :op :cue/launch :cue-id :wash :launch {:params {:level 1.0}}})
        post! (fn [source events] (at! rt 0 {:op :schedule/post :source source :events events}))
        move! (fn [source id beat] (at! rt 0 {:op :schedule/move :event-id id :source source :at {:beat beat}}))
        cancel! (fn [source id] (at! rt 0 {:op :schedule/cancel :source source :event-ids [id]}))
        receipt (fn [id] {:event-id id :due-beat 2.5 :reason :over-budget})]
    (try
      (is (= ["first"] (:event-ids (post! agent [(assoc (cue "first") :at {:beat 2.5})]))))
      (is (= {:event-ids ["second" "future" "variable"] :due-beats [2.5 3.0 2.5]
              :refusals [(receipt "third")]}
             (select-keys (post! second-agent [(assoc (cue "second") :in {:beats 2.5})
                                              (assoc (cue "third") :delay {:beats 2.5})
                                              (assoc (cue "future") :at {:beat 3.0})
                                              {:id "variable" :op :variable/set :variable :section :value 1 :at {:beat 2.5}}])
                          [:event-ids :due-beats :refusals])))
      (is (= [] (:event-ids (cancel! second-agent "first"))))
      (is (= {:status :rejected :code :over-budget :details (receipt "future")}
             (select-keys (move! operator "future" 2.5) [:status :code :details])))
      (is (= 3.0 (some (fn [event] (when (= "future" (:event-id event)) (:due-beat event)))
                      (:upcoming (show/schedule rt)))))
      (is (= ["second"] (:event-ids (cancel! second-agent "second"))))
      (testing "validation and recent event ID collisions still reject a whole batch"
        (let [saved (show/schedule rt)]
          (is (= :invalid-schedule (:code (post! agent [(assoc (cue "new") :at {:beat 2.5})
                                                       (assoc (cue "invalid") :cue-id :unknown :at {:beat 2.5})]))))
          (is (= :invalid-schedule (:code (post! agent [(assoc (cue "new") :at {:beat 2.5})
                                                       (assoc (cue "third") :at {:beat 2.5})]))))
          (is (= saved (show/schedule rt)))))
      (is (= [2.5] (:due-beats (move! second-agent "future" 2.5))))
      (is (= ["operator"] (:event-ids (post! operator [(assoc (cue "operator") :cue-id :operator :at {:beat 2.5})]))))
      (show/tick! rt 1250)
      (is (= [255 255] (mapv #(bit-and 255 (nth (peek @packets) %)) [18 19])))
      (is (= [["first" 2.5] ["future" 2.5] ["variable" 2.5] ["operator" 2.5]]
             (->> (recent rt) (filter #(= :fired (:status %))) (mapv (juxt :event-id :due-beat)))))
      (is (= {:event-ids [] :due-beats [] :refusals [(receipt "after-fire")]}
             (select-keys (at! rt 1250 {:op :schedule/post :source agent
                                        :events [(assoc (cue "after-fire") :at {:beat 2.5})]})
                          [:event-ids :due-beats :refusals])))
      (show/tick! rt 1300)
      (is (empty? (:upcoming (show/schedule rt))))
      (is (= [["third" :rejected :admission] ["after-fire" :rejected :admission]]
             (->> (recent rt) (filter #(= :over-budget (:reason %))) (mapv (juxt :event-id :status :stage)))))
      (finally (show/stop! rt)))))

(deftest launch-selectors-reserve-their-bounded-fan-out
  (let [model (assoc-in (live-model) [:registry :cues :another] {:id :another :effect-id :wash :version 1})
        at {:beat 3}
        all {:id "all" :op :cue/launch :select {:ids [:wash "wash" :another] :pick :all} :at at}
        dynamic {:id "dynamic" :op :cue/launch :select {:pick :all} :at at}
        empty-selection {:id "empty" :op :cue/launch :select {:ids [] :pick :all} :at at}
        direct-effect {:id "effect" :op :effect/launch :effect-id :wash :at at}
        post (fn [limit events]
               (subscribers/post (assoc-in model [:settings :agent-launch-budget :launches-per-beat] limit)
                                 {:source agent :command-id "selector" :events events}))]
    (is (= ["all"] (:event-ids (post 2 [all direct-effect dynamic empty-selection]))))
    (is (= ["effect" "dynamic" "empty"] (mapv :event-id (:refusals (post 2 [all direct-effect dynamic empty-selection])))))
    (is (= ["effect"] (:event-ids (post 1 [all direct-effect]))))
    (is (= ["empty"] (:event-ids (post 1 [empty-selection direct-effect]))))
    (is (= ["empty"] (mapv :event-id (:refusals (post 0 [empty-selection])))))
    (is (= ["dynamic" "all" "effect" "empty"] (:event-ids (post :unlimited [dynamic all direct-effect empty-selection]))))))

(deftest crossing-a-line-rechecks-previously-committed-agent-launches
  (let [model (assoc-in (live-model) [:settings :agent-launch-budget :launches-per-beat] 1)
        planned (:model (subscribers/post model {:source agent :command-id "two-lines"
                                                  :events [{:id :relative :op :cue/launch :cue-id :wash :in {:beats 2}}
                                                           {:id :absolute :op :effect/launch :effect-id :wash :at {:beat 4}}]}))
        shifted (-> planned (assoc-in [:transport :beat] 2.0) (subscribers/rebase-clock 2.0 2.0))
        advanced (subscribers/advance (assoc-in shifted [:transport :beat] 4.0) 2000 {})
        {:keys [upcoming recent]} (subscribers/schedule-view advanced)]
    (is (= ["relative" "absolute"] (mapv :event-id (:upcoming (subscribers/schedule-view shifted)))))
    (is (empty? upcoming))
    (is (= [["absolute" :rejected :over-budget :playback 4.0] ["relative" :fired nil nil 4.0]]
           (mapv (juxt :event-id :status :reason :stage :due-beat) recent)))
    (is (= 1 (count (:instances advanced))))))

(deftest an-overdue-partial-selection-keeps-its-spent-slots-until-it-finishes
  (let [model (-> (live-model)
                  (assoc-in [:settings :agent-launch-budget :launches-per-beat] 2)
                  (assoc-in [:registry :cues :another] {:id :another :effect-id :wash :version 1}))
        post (fn [model source id events] (:model (subscribers/post model {:source source :command-id id :events events})))
        sets (repeat 127 {:op :variable/set :variable :fixture-preparation :value true :at {:beat 1}})
        prepared (-> model
                     (post {:adapter :repl} "prepare-a" (vec (take 64 sets)))
                     (post {:adapter :repl} "prepare-b" (vec (drop 64 sets)))
                     (post agent "show" [{:id "both" :op :cue/launch :select {:ids [:wash :another] :pick :all}
                                          :at {:beat 2}}])
                     (assoc-in [:transport :beat] 3.0))
        partial (subscribers/advance prepared 1500 {})
        later (assoc-in partial [:transport :beat] 4.0)
        finished (subscribers/advance later 2000 {})
        tightened (subscribers/advance (assoc-in later [:settings :agent-launch-budget :launches-per-beat] 1) 2000 {})]
    (is (= 1 (count (:instances partial))))
    (is (some? (subscribers/validate-state (:event-subscribers partial))))
    (is (= [["both" 2.0]] (mapv (juxt :event-id :due-beat) (:upcoming (subscribers/schedule-view partial)))))
    (is (= 2 (count (:instances finished))))
    (is (empty? (:upcoming (subscribers/schedule-view finished))))
    (is (= ["both" :fired 2.0]
           ((juxt :event-id :status :due-beat) (last (:recent (subscribers/schedule-view finished))))))
    (is (= 1 (count (:instances tightened))))
    (is (= ["both" :rejected :over-budget 2.0]
           ((juxt :event-id :status :reason :due-beat) (last (:recent (subscribers/schedule-view tightened))))))))

(deftest a-phase-nudge-cannot-reopen-evicted-launch-lines
  (let [model (-> (live-model)
                  (assoc-in [:settings :agent-launch-budget :launches-per-beat] 1)
                  ;; Dense launch lines, not the #831 allowances, are under test.
                  (assoc-in [:settings :agent-event-limits] {:events-per-bar 4096 :events-per-bar-per-source 4096
                                                             :looks-per-bar 4096 :pending-events 256}))
        event (fn [id beat] {:id (str id) :op :cue/launch :cue-id :wash :at {:beat beat}})
        post (fn [model events] (subscribers/post model {:source agent :command-id "dense-lines" :events (vec events)}))
        post-batches (fn [model events] (reduce #(:model (post %1 %2)) model (partition-all 64 events)))
        advance (fn [model beat] (subscribers/advance (assoc-in model [:transport :beat] beat) 1500 {}))
        dense-lines (map #(event % (/ % 1040.0)) (range 1 261))
        original (-> model (post [(event "original" 0)]) :model (advance 0.0))
        churned (-> original
                    (post-batches (take 128 dense-lines))
                    (advance (/ 128 1040.0))
                    (post-batches (drop 128 dense-lines))
                    (advance 0.25)
                    (advance 0.25))
        restored (update churned :event-subscribers #(subscribers/restore (subscribers/validate-state %) {}))
        rewound (-> restored (assoc-in [:transport :beat] 0.0) (subscribers/rebase-clock -0.25 0.0))
        replay (fn [model id] (post model [(event id 0)]))
        first-try (replay rewound "retry-1")
        second-try (replay (:model first-try) "retry-2")
        sought (subscribers/rebase-clock (:model second-try) 0.0 0.0 :discontinuity? true)]
    (is (= 261 (count (:instances churned))))
    (is (<= (count (get-in churned [:event-subscribers :launch-lines])) 257))
    (is (not (contains? (get-in rewound [:event-subscribers :launch-lines]) 0.0)))
    (is (= [[{:event-id "retry-1" :due-beat 0.0 :reason :over-budget}]
            [{:event-id "retry-2" :due-beat 0.0 :reason :over-budget}]]
           (mapv :refusals [first-try second-try])))
    (is (= ["new-a" "new-b"] (:event-ids (post (:model second-try) [(event "new-a" 0.251) (event "new-b" 0.252)]))))
    (is (= ["after-seek"] (:event-ids (replay sought "after-seek"))))))

(deftest scheduled-events-and-ramps-survive-a-full-backup
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            _ (at! rt 250 {:op :schedule/post :source {:adapter :repl :session-id "fod"}
                           :events [{:id "glow" :op :param/ramp :instance-id id :param :tint
                                     :to [1.0 0.5 0.0] :over {:bars 2} :curve :ease-out}
                                    {:id "dark" :op :master/set :value 0.25 :in {:phrases 1}}
                                    {:id "dim" :op :param/ramp :target :master :to 0.0 :over {:ms 4000}
                                     :at {:bar 8}}]})
            _ (show/tick! rt 1250)
            model (:model @(:state rt))
            restored (files/thaw (live-model) (files/freeze model))
            s (:event-subscribers restored)]
        (is (= ["dark" "dim"] (mapv #(get-in % [:scheduled :event-id]) (:runs s))))
        (is (= [:relative :absolute] (mapv :anchor (:runs s))))
        (is (= ["glow"] (mapv :event-id (:ramps s))))
        (is (= (mapv #(dissoc % :source) (:upcoming (subscribers/schedule-view model)))
               (mapv #(dissoc % :source) (:upcoming (subscribers/schedule-view (assoc restored :transport (:transport model)))))))
        (is (= (map #(select-keys % [:event-id :from :to :curve :start :end]) (:ramps (subscribers/schedule-view model)))
               (map #(select-keys % [:event-id :from :to :curve :start :end]) (:ramps s))))
        (is (= [0.0 0.0 0.0] (get-in model [:instances id :params :tint])) "a backup holds the committed start value")
        (let [tint (get-in (subscribers/frame-overlays model 1250) [:params id :tint])]
          (is (every? #(< 0 % 1) (take 2 tint)) (pr-str tint))))
      (finally (show/stop! rt)))))

(deftest invalid-requests-are-rejected-with-reasons
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
        (doseq [[bad message] [[{:op :param/ramp :instance-id id :param :level :to 2.0 :over {:beats 1}} #"satisfy"]
                               [{:op :param/ramp :instance-id id :param :missing :to 0.5 :over {:beats 1}} #"Unknown parameter"]
                               [{:op :param/ramp :instance-id id :param :level :to 0.5 :over {:beats 0}} #"positive"]
                               [{:op :cue/launch :cue-id :nope :at {:bar 1}} #"Unknown cue"]
                               [{:op :master/set :value 0.5 :at {:bar 1} :in {:beats 1}} #"only one"]]]
          (let [ack (at! rt 100 bad)]
            (is (= :rejected (:status ack)) (pr-str bad))
            (is (re-find message (str (:message ack))) (pr-str ack))))
        (is (empty? (:upcoming (show/schedule rt))))
        (is (= :rejected (:status (at! rt 200 {:op :schedule/post :events [{:id "a" :op :master/set :value 0.1 :in {:bars 1}}
                                                                       {:id "a" :op :master/set :value 0.2 :in {:bars 2}}]}))))
        (is (= :accepted (:status (at! rt 300 {:op :master/set :value 0.1 :in {:bars 1} :event-id "a"}))))
        (is (= :rejected (:status (at! rt 400 {:op :master/set :value 0.2 :in {:bars 1} :event-id "a"})))
            "a pending event ID cannot be reused")
        (is (= :accepted (:status (at! rt 500 {:op :schedule/move :event-id "a" :at {:bar 3}}))))
        (is (= 12.0 (:due-beat (first (:upcoming (show/schedule rt))))))
        (testing "a Studio-style cancel by event ID is not narrowed by the canceller's own source"
          (let [ack (at! rt 600 {:op :schedule/cancel :event-ids ["a"] :source {:adapter :web :session-id "s"}})]
            (is (= ["a"] (:event-ids ack)))
            (is (empty? (:upcoming (show/schedule rt))))
            (is (= [:cancelled :operator-cancel] ((juxt :status :reason) (last (recent rt))))))))
      (finally (show/stop! rt)))))

(deftest master-variable-and-subscriber-steps-share-the-clock
  (let [{:keys [rt packets]} (harness)
        energy #(get-in @(:state rt) [:model :variables :energy])]
    (try
      (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent :params {:level 1.0}}})
      (at! rt 100 {:op :schedule/post :source {:adapter :repl :session-id "fod"}
                   :events [{:id "fade" :op :param/ramp :target :master :to 0.0 :over {:ms 1000}}
                            {:id "count" :op :param/ramp :target :variable :variable :energy :from-note "x"}]})
      (is (empty? (:upcoming (show/schedule rt))) "an unknown option rejects the batch")
      (at! rt 100 {:op :schedule/post :source {:adapter :repl :session-id "fod"}
                   :events [{:id "fade" :op :param/ramp :target :master :to 0.0 :over {:ms 1000}}
                            {:id "count" :op :variable/set :variable :energy :value 0.0}
                            {:id "rise" :op :param/ramp :target :variable :variable :energy :to 1.0
                             :over {:bars 1} :in {:beats 1}}]})
      (show/tick! rt 600)
      (is (= 1.0 (:master (:model @(:state rt)))) "the committed master keeps its value mid-ramp")
      (is (<= 126 (dimmer (peek @packets)) 129) "the frame uses the ramped master; ms is an explicit boundary unit")
      (is (= 0.0 (energy)) "the bar-long variable ramp starts at beat 1.2")
      (show/tick! rt 1100)
      (is (= 0.0 (:master (:model @(:state rt)))))
      (is (= 0 (dimmer (peek @packets))))
      (show/tick! rt 1600)
      (is (= 0.0 (energy)) "the committed variable keeps its value mid-ramp")
      (is (< (Math/abs (- 0.5 (get-in (subscribers/frame-overlays (:model @(:state rt)) 1600) [:variables :energy]))) 1e-9)
          "beat 3.2 is halfway through the four-beat ramp")
      (is (= :rejected (:status (at! rt 1700 {:op :variable/set :variable :runtime :value 1})))
          "runtime-owned variables are reserved")
      (testing "subscriber actions accept :at, :in and :grid next to :delay"
        (is (= [4.0 :absolute] (subscribers/step-due {:op :master/set :value 1.0 :grid {:bars 1}} 1.5 1.5 nil)))
        (is (= [4.0 :absolute] (subscribers/step-due {:op :master/set :value 1.0 :grid {:bars 1}} 4.0 4.0 nil)))
        (is (= [24.0 :absolute] (subscribers/step-due {:op :master/set :value 1.0 :at {:bar 6}} 1.5 1.5 nil)))
        (is (= [3.0 :relative] (subscribers/step-due {:op :master/set :value 1.0 :in {:beats 2}} 2.5 1.0 nil)))
        (is (= [4.5 :relative] (subscribers/step-due {:op :master/set :value 1.0 :delay {:beats 2}} 2.5 1.0 nil)))
        (is (= [21.0 :absolute] (subscribers/step-due {:op :master/set :value 1.0 :at {:bar 5 :beat 1}} 0 0
                                                      {:beats-per-bar 4}))))
      (finally (show/stop! rt)))))

(deftest rebase-keeps-relative-waits-and-ramp-progress-but-misses-passed-positions
  (let [run (fn [id event-id at due anchor]
              {:id id :steps [(merge {:op :master/set :value 1.0} at)] :index 0 :due-beat due :anchor anchor
               :event {:type :schedule/posted} :scheduled {:event-id event-id :source agent}})
        model {:transport {:beat 10.0 :meter {:beats-per-bar 4 :bars-per-phrase 4}}
               :event-subscribers {:subscribers [] :next-run 3 :seed 1 :dropped 0
                                   :runs [(run 1 "soon" {:in {:beats 4}} 14.0 :relative)
                                          (run 2 "bar5" {:at {:bar 5}} 20.0 :absolute)
                                          (run 3 "bar10" {:at {:bar 10}} 40.0 :absolute)]
                                   :ramps [{:event-id "r" :destination {:target :master} :from 0.0 :to 1.0
                                            :curve :linear :unit :beats :start 8.0 :end 16.0 :value 0.25 :progress 0.25}]}}
        s (:event-subscribers (subscribers/rebase-clock model 22.0 32.0))]
    (is (= [["soon" 36.0] ["bar10" 40.0]] (mapv (juxt (comp :event-id :scheduled) :due-beat) (:runs s))))
    (is (= [30.0 38.0] ((juxt :start :end) (first (:ramps s)))) "the ramp keeps its elapsed musical progress")
    (is (= [["bar5" :missed :clock-discontinuity]] (mapv (juxt :event-id :status :reason) (:recent s))))
    (is (= s (subscribers/validate-state s)))
    (testing "recent outcomes take the same offset on the beat clock and keep their millisecond instants"
      (let [history [{:event-id "a" :op :cue/launch :status :fired :due-beat 4.0 :at-beat 4.25 :time-ms 2050.0}
                     {:event-id "b" :op :param/ramp :category :ramp :status :completed :unit :beats
                      :start 2.0 :end 6.0 :at-beat 6.0 :time-ms 3000.0 :destination {:target :master}}
                     {:event-id "c" :op :param/ramp :category :ramp :status :cancelled :unit :ms
                      :start 1000.0 :end 5000.0 :at-beat 8.0 :time-ms 4000.0 :destination {:target :master}}]
            looped (:event-subscribers (subscribers/rebase-clock
                                        (-> model (assoc-in [:transport :beat] 2.0)
                                            (assoc-in [:event-subscribers :runs] [])
                                            (assoc-in [:event-subscribers :recent] history))
                                        -8.0 2.0))]
        (is (= [[-3.75 -4.0 nil nil 2050.0 -8.0] [-2.0 nil -6.0 -2.0 3000.0 -8.0] [0.0 nil 1000.0 5000.0 4000.0 -8.0]]
               (mapv (juxt :at-beat :due-beat :start :end :time-ms :rebased-beats) (:recent looped))))
        (is (= looped (subscribers/validate-state looped)))))
    (testing "a small forward phase correction leaves a crossed bar due now instead of missed"
      (let [nudged (subscribers/rebase-clock (assoc-in model [:transport :beat] 20.01) 0.02 20.01)]
        (is (= ["soon" "bar5" "bar10"] (mapv (comp :event-id :scheduled) (get-in nudged [:event-subscribers :runs]))))
        (is (empty? (get-in nudged [:event-subscribers :recent])))))
    (testing ":grid steps re-quantize from the new position instead of freezing"
      (let [grid (assoc model :event-subscribers
                        (assoc (:event-subscribers model) :runs [(run 1 "next-phrase" {:grid {:phrases 1}} 16.0 :absolute)]))
            seeked (subscribers/rebase-clock (assoc-in grid [:transport :beat] 37.0) 27.0 37.0)]
        (is (= [48.0] (mapv :due-beat (get-in seeked [:event-subscribers :runs]))))
        (is (empty? (get-in seeked [:event-subscribers :recent])))))
    (testing "a small backward phase correction just past a bar line moves no :grid or :at target (#936)"
      (let [after-bar (-> model (assoc-in [:transport :beat] 19.94)
                          (assoc-in [:event-subscribers :runs] [(run 1 "wait" {:in {:beats 2}} 22.0 :relative)
                                                                (run 2 "next-bar" {:grid {:bars 1}} 24.0 :absolute)
                                                                (run 3 "bar6" {:at {:bar 6}} 24.0 :absolute)]))
            runs #(mapv (juxt (comp :event-id :scheduled) :due-beat) (get-in % [:event-subscribers :runs]))
            nudged (subscribers/rebase-clock after-bar -0.1 19.94)
            sought (subscribers/rebase-clock (assoc-in after-bar [:transport :beat] 19.74) -0.3 19.74)]
        (is (= [["wait" 21.9] ["next-bar" 24.0] ["bar6" 24.0]] (runs nudged)))
        (is (empty? (get-in nudged [:event-subscribers :recent])))
        (is (= nudged (update nudged :event-subscribers subscribers/validate-state)))
        (is (= [["wait" 21.7] ["next-bar" 20.0] ["bar6" 24.0]] (runs sought))
            "beyond the tolerance it is a seek, and the grid step re-quantizes")
        (is (= [true true true false false] (mapv subscribers/phase-nudge? [-1/4 0 1/4 -0.26 0.26])))))))

(deftest a-position-already-past-is-rejected-at-post
  (let [{:keys [rt]} (harness)]
    (try
      (show/tick! rt 0)
      (show/tick! rt 2500)                                  ; beat 5.0
      (let [past (at! rt 2600 {:op :cue/launch :cue-id :wash :at {:bar 1} :source agent})
            now (at! rt 2700 {:op :cue/launch :cue-id :wash :at {:bar 2} :event-id "b2" :source agent})]
        (is (= :rejected (:status past)))
        (is (re-find #"already passed" (:message past)))
        (is (re-find #"zero-based" (:message past)))
        (is (= :accepted (:status now)))
        (is (= [8.0] (:due-beats now))))
      (finally (show/stop! rt)))))

(deftest any-committed-write-to-a-ramped-destination-cancels-it-at-the-domain-layer
  (let [model (assoc-in (live-model) [:transport :beat] 0.0)
        cmd (fn [m id payload]
              (:model (control/apply-command m (merge {:show-id (:show-id m) :epoch (:epoch m) :time-ms 0.0
                                                       :command-id id} payload))))
        launched (cmd model "launch" {:op :cue/launch :cue-id :wash :source {:adapter :repl}})
        id (first (keys (:instances launched)))
        ramped (-> (:model (control/apply-domain-command
                            launched {:op :schedule/post :show-id (:show-id launched) :epoch (:epoch launched)
                                      :time-ms 0.0 :command-id "post" :source agent
                                      :events [{:id "r" :op :param/ramp :instance-id id :param :level :to 1.0 :over {:beats 8}}]}
                            subscribers/apply-operation))
                   (subscribers/advance 0.0 {}))
        cancelled (fn [source]
                    (-> (cmd (assoc-in ramped [:transport :beat] 2.0) "write"
                             {:op :param/set :instance-id id :param :level :value 0.3 :source source})
                        (subscribers/advance-ramps 1000.0)))]
    (is (= 1 (count (get-in ramped [:event-subscribers :ramps]))))
    (testing "a macro, routing or automation write (any non-human source) supersedes the ramp"
      (let [m (cancelled {:adapter :composition :session-id "macro-1"})]
        (is (empty? (get-in m [:event-subscribers :ramps])))
        (is (= {:event-id "r" :status :cancelled :reason :superseded}
               (select-keys (last (get-in m [:event-subscribers :recent])) [:event-id :status :reason])))
        (is (= {:op :param/set :command-id "write" :source {:adapter :composition :session-id "macro-1"}}
               (:by (last (get-in m [:event-subscribers :recent])))))
        (is (= 0.3 (get-in m [:instances id :params :level])) "the writer's value stays")))
    (testing "a write from a human surface records a human override"
      (is (= :human-override (:reason (last (get-in (cancelled {:adapter :push-3 :session-id "p"})
                                                    [:event-subscribers :recent]))))))
    (testing "device sessions are named by their profile ID: an X-Touch Extender, Seaboard or MPE write is human too"
      (doseq [adapter [:x-touch :x-touch-xt :seaboard-m :mpe :midi :osc]]
        (is (= :human-override (:reason (last (get-in (cancelled {:adapter adapter :session-id "device"})
                                                      [:event-subscribers :recent]))))
            (str adapter))))))

(deftest a-restored-schedule-follows-a-transport-that-starts-elsewhere
  (let [file (java.io.File/createTempFile "schedule-restore" ".tolglow")
        source {:adapter :repl :session-id "fod"}]
    (try
      (let [{:keys [rt]} (harness)]
        (try
          (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
            (at! rt 500 {:op :schedule/post :source source
                         :events [{:id "wait" :op :variable/set :variable :section :value 2 :in {:bars 2}}
                                  {:id "bar4" :op :cue/launch :cue-id :wash :at {:bar 4}}
                                  {:id "swell" :op :param/ramp :instance-id id :param :level :to 1.0 :over {:bars 2}}
                                  {:id "fade" :op :param/ramp :target :master :to 0.5 :over {:ms 4000}}]})
            (show/tick! rt 1000)                            ; beat 2.0
            (show/save-show! rt (str file)))
          (finally (show/stop! rt))))
      (let [{:keys [rt]} (harness)
            manager #(connections/sync (:connections rt))   ; a restore replaces the sync session
            clock! (fn [position at] (session/apply-clock! (manager) nil {:type :clock :source-id :midi-clock :time-ms at
                                                                        :beat position :bpm 120 :playing? true
                                                                        :confidence 1 :discontinuity? false}))]
        (try
          (show/tick! rt 50)
          (is (= :accepted (:status (let [reply (show/load-show! rt (str file))]
                                      (show/tick! rt 60) (deref reply 1000 ::missing)))))
          (is (= ["wait" "bar4"] (mapv :event-id (:upcoming (show/schedule rt))))
              "on the restored show clock nothing has moved")
          ;; The restored show now follows a clock that is elsewhere (beat 100).
          (let [restored-ms (get-in @(:state rt) [:model :time-ms])]
            (sync/select-source! (manager) :midi-clock)
            (clock! 100.0 (+ restored-ms 10))
            (show/tick! rt (+ restored-ms 10))
            (let [{:keys [upcoming ramps recent]} (show/schedule rt)
                  by-id (into {} (map (juxt :event-id identity)) ramps)]
              (is (= ["wait"] (mapv :event-id upcoming)))
              (is (= 107.0 (:due-beat (first upcoming))) "the relative wait keeps its remaining 7 beats")
              (is (= ["bar4" :missed :clock-discontinuity] ((juxt :event-id :status :reason) (last recent))))
              (is (= [99.0 107.0] ((juxt :start :end) (get by-id "swell"))) "the beat ramp keeps its elapsed beat")
              (is (= 3500.0 (- (:end (get by-id "fade")) restored-ms)) "the ms ramp keeps its remaining milliseconds")))
          (finally (show/stop! rt))))
      (finally (.delete file)))))

(deftest a-spatial-cues-opacity-ramp-fades-across-captured-frames
  (let [rt (spatial-host/runtime false)
        request {:op :spawn :id :orb :page-id :main :cell [2 1]
                 :volume {:shape :ball :position [0 1 0] :velocity [0 0 0] :gravity [0 0 0]
                          :radius 0.5 :restitution 0.75 :selection #{:position}
                          :falloff {:inner-m 0.5 :outer-m 0.5 :curve :linear}}
                 :paint {:red 1.0 :blue 0.0}}]
    (try
      (spatial-host/submit rt 0 :command {:op :cue/launch :cue-id :blue})
      (let [id (:instance-id (spatial-host/submit rt 0 :spatial-cue request))
            full (spatial-host/output rt)
            _ (spatial-host/submit rt 10 :command {:op :param/ramp :event-id "orb-out" :instance-id id :target :opacity
                                                   :to 0.0 :over {:ms 1000} :source {:adapter :repl :session-id "fod"}})
            frames (mapv (fn [t] (spatial-host/tick rt t) [(first (spatial-host/output rt))
                                                            (get-in @(:state rt) [:model :instances id :system :opacity] 1.0)])
                         [260 510 760])]
        (is (= 255 (first full)))
        (is (apply > (map first frames)) (str "the orb red fades frame by frame: " frames " " (pr-str (:recent (show/schedule rt)))))
        (is (every? #(< 0 % 255) (map first frames)) (str "no jump to either end mid-ramp: " frames))
        (is (every? #(== 1.0 %) (map second frames)) "the committed opacity holds until completion")
        (spatial-host/tick rt 1010)
        (is (= 0 (first (spatial-host/output rt))))
        (is (== 0.0 (get-in @(:state rt) [:model :instances id :system :opacity]))))
      (finally (show/stop! rt)))))

(deftest a-stage-that-reboxes-an-equal-value-does-not-commit-the-overlay
  (let [model (assoc-in (live-model) [:transport :beat] 0.0)
        launched (:model (control/apply-command model {:op :cue/launch :cue-id :wash :source {:adapter :repl}
                                                      :show-id (:show-id model) :epoch (:epoch model)
                                                      :time-ms 0.0 :command-id "launch"}))
        id (first (keys (:instances launched)))
        ramped (-> (:model (control/apply-domain-command
                            launched {:op :schedule/post :show-id (:show-id launched) :epoch (:epoch launched)
                                      :time-ms 0.0 :command-id "post" :source agent
                                      :events [{:id "r" :op :param/ramp :instance-id id :param :level :to 1.0 :over {:beats 8}}]}
                            subscribers/apply-operation))
                   (subscribers/advance 0.0 {})
                   (assoc-in [:transport :beat] 4.0))
        overlays (subscribers/frame-overlays ramped 2000.0)
        staged (subscribers/with-frame-overlays ramped overlays)
        ;; A stage rebuilds params with an equal value in a fresh box.
        reboxed (update-in staged [:instances id :params :level] #(Double/valueOf (double %)))
        restored (subscribers/without-frame-overlays reboxed ramped overlays)]
    (is (== 0.5 (get-in staged [:instances id :params :level])))
    (is (not (identical? (get-in staged [:instances id :params :level]) (get-in reboxed [:instances id :params :level]))))
    (is (== 0.0 (get-in restored [:instances id :params :level])) "the committed start value is restored")
    (is (= ["r"] (mapv :event-id (get-in (subscribers/advance-ramps restored 2000.0) [:event-subscribers :ramps])))
        "the ramp continues")
    (testing "a stage's genuine write is kept and cancels the ramp"
      (let [written (subscribers/without-frame-overlays (assoc-in staged [:instances id :params :level] 0.7) ramped overlays)]
        (is (== 0.7 (get-in written [:instances id :params :level])))
        (is (empty? (get-in (subscribers/advance-ramps written 2000.0) [:event-subscribers :ramps])))))))

(deftest non-human-posters-cannot-target-scene-or-show-control-instances
  (let [rt (spatial-host/runtime false)
        request {:op :spawn :id :orb :page-id :main :cell [2 1]
                 :volume {:shape :ball :position [0 1 0] :velocity [0 0 0] :gravity [0 0 0]
                          :radius 0.5 :restitution 0.75 :selection #{:position}
                          :falloff {:inner-m 0.5 :outer-m 0.5 :curve :linear}}
                 :paint {:red 1.0 :blue 0.0}}
        ramp (fn [id] {:op :param/ramp :instance-id id :target :opacity :to 0.0 :over {:ms 500}})
        post! (fn [now source events]
                (let [reply (show/submit! rt {:op :schedule/post :source source :events events})]
                  (spatial-host/tick rt now)
                  (deref reply 1000 ::missing)))]
    (try
      (let [blue (:instance-id (spatial-host/submit rt 0 :command {:op :cue/launch :cue-id :blue}))
            next-id (str (subs blue 0 (inc (.indexOf ^String blue ":")))
                         (inc (parse-long (subs blue (inc (.indexOf ^String blue ":"))))))
            ;; Posted before the scene instance exists, so only the fire-time check can stop it.
            early (post! 5 agent [(merge (ramp next-id) {:id "early" :in {:beats 1}})])
            orb (:instance-id (spatial-host/submit rt 10 :spatial-cue request))]
        (is (= :accepted (:status early)))
        (is (= next-id orb))
        (testing "rejected at post when the instance exists"
          (doseq [[source events] [[agent [(merge (ramp orb) {:id "a1"})]]
                                   [{:adapter :reactive :session-id "rx"} [{:id "a2" :op :instance/kill :instance-id orb :in {:beats 1}}]]]]
            (let [ack (post! 20 source events)]
              (is (= :rejected (:status ack)) (pr-str source))
              (is (re-find #"stay with the operator" (str (:message ack)))))))
        (testing "rejected again when due"
          (doseq [t [700 1300 1600]] (spatial-host/tick rt t))
          (is (= {:event-id "early" :status :rejected :message "Scene and show-control instances stay with the operator"}
                 (select-keys (last (filter #(= "early" (:event-id %)) (:recent (show/schedule rt))))
                              [:event-id :status :message])))
          (is (= 255 (first (spatial-host/output rt))) "the scene instance is untouched")
          (is (some? (get-in @(:state rt) [:model :instances orb]))))
        (testing "a human operator may address it by exact instance ID"
          (is (= :accepted (:status (post! 1700 {:adapter :repl :session-id "fod"} [(merge (ramp orb) {:id "h1"})]))))))
      (finally (show/stop! rt)))))

(deftest numeric-recoercion-is-not-an-override
  (is (subscribers/same-value? 1 1.0))
  (is (subscribers/same-value? [1 0 0] [1.0 0.0 0.0]))
  (is (subscribers/same-value? [{:position 0 :color [1 0 0]}] [{:position 0.0 :color [1.0 0.0 0.0]}]))
  (is (not (subscribers/same-value? 1 1.01)))
  (is (not (subscribers/same-value? [1 0] [1 0 0]))))

(deftest a-ramp-whose-endpoints-cannot-interpolate-is-refused-and-the-owner-keeps-running
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent :params {:level 1.0}}}))]
        (at! rt 100 {:op :variable/set :variable :energy :value [0.0 0.0 0.0] :source agent})
        (is (= :accepted (:status (at! rt 200 {:op :param/ramp :event-id "bad" :target :variable :variable :energy
                                              :to 1.0 :over {:beats 4} :source agent})))
            "a variable's shape is only known when the ramp fires")
        (is (nil? (get-in @(:state rt) [:status :error])) "the owner frame completes")
        (is (= {:event-id "bad" :status :rejected :message "Ramp endpoints need equal shapes"}
               (select-keys (last (recent rt)) [:event-id :status :message])))
        (is (empty? (:upcoming (show/schedule rt))) "the refused event does not stay due")
        (is (= [0.0 0.0 0.0] (get-in @(:state rt) [:model :variables :energy])))
        (at! rt 400 {:op :param/set :instance-id id :param :level :value 0.5 :source {:adapter :repl :session-id "r"}})
        (is (<= 127 (dimmer (peek @packets)) 128) "later frames still render"))
      (finally (show/stop! rt))))
  (testing "a stored ramp that cannot be sampled is cancelled instead of failing every owner tick"
    (let [model (-> (live-model)
                    (assoc-in [:variables :energy] [0.0 0.0])
                    (assoc :event-subscribers
                           {:subscribers [] :runs [] :next-run 0 :seed 1 :dropped 0
                            :ramps [{:event-id "stored" :destination {:target :variable :variable :energy}
                                     :from [0.0 0.0] :to 1.0 :base [0.0 0.0] :curve :linear
                                     :unit :beats :start 0.0 :end 4.0}]}))
          settled (subscribers/advance-ramps model 0.0)]
      (is (empty? (get-in settled [:event-subscribers :ramps])))
      (is (= [["stored" :cancelled :invalid-endpoints]]
             (mapv (juxt :event-id :status :reason) (get-in settled [:event-subscribers :recent]))))
      (is (= {} (subscribers/frame-overlays settled 0.0))))))

(deftest a-cancelled-ramp-holds-its-current-value
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            _ (at! rt 250 {:op :param/ramp :event-id "up" :instance-id id :param :level :to 1.0
                           :over {:beats 8} :source agent})
            rising (mapv (fn [t] (show/tick! rt t) (dimmer (peek @packets))) (range 500 2250 250))
            stopped (at! rt 2250 {:op :schedule/cancel :event-ids ["up"] :source {:adapter :web :session-id "s"}})
            held (into [(dimmer (peek @packets))]
                       (map (fn [t] (show/tick! rt t) (dimmer (peek @packets)))) [2500 2750 3000])
            commits (filter #(= :param/set (get-in % [:command :op]))
                            (vals (get-in @(:state rt) [:model :control :history])))]
        (is (= 112 (peek rising)))
        (is (= ["up"] (:event-ids stopped)))
        (is (every? #(<= 127 % 128) held) (str "the output stays at the stop frame's value: " held))
        (is (== 0.5 (level rt id)) "the stop frame's value is committed, so backups and controls agree with the output")
        (is (= [[0.5 :agent]] (mapv (juxt (comp :value :command) (comp :adapter :source :command)) commits))
            "one commit through the shared reducer, with the ramp's source")
        (is (= {:event-id "up" :status :cancelled :reason :operator-cancel}
               (select-keys (last (recent rt)) [:event-id :status :reason])))
        (is (empty? (:ramps (show/schedule rt))))
        (testing "a JSON caller names a variable destination as text"
          (at! rt 3050 {:op :variable/set :variable :energy :value 0.0 :source agent})
          (at! rt 3100 {:op :param/ramp :event-id "rise" :target :variable :variable :energy :to 1.0
                        :over {:beats 8} :source agent})
          (is (= :rejected (:status (at! rt 3150 {:op :schedule/cancel :destination "energy" :source agent}))))
          (is (= ["rise"] (:event-ids (at! rt 3200 {:op :schedule/cancel :source agent
                                                    :destination {:target "variable" :variable "energy"}})))))
        (testing "a ramp stopped on its first frame has nothing to commit"
          (at! rt 3250 {:op :param/ramp :event-id "again" :instance-id id :param :level :to 1.0
                        :over {:beats 8} :source agent})
          (let [revision (get-in @(:state rt) [:model :revision])]
            (show/cancel-events! rt {:event-ids ["again"]})
            (show/tick! rt 3250)
            (is (== 0.5 (level rt id)))
            (is (= (inc revision) (get-in @(:state rt) [:model :revision])) "only the cancel itself is committed"))))
      (finally (show/stop! rt)))))

(deftest a-rejected-scheduled-set-leaves-the-running-ramp-alone
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            _ (at! rt 250 {:op :param/ramp :event-id "up" :instance-id id :param :level :to 1.0
                           :over {:beats 8} :source agent})
            ;; A cue selector is resolved when due, so the bad value is only caught then.
            posted (at! rt 1250 {:op :param/set :event-id "bad-set" :cue-id :wash :param :level :value 7.0
                                 :in {:beats 1} :source agent})
            frames (mapv (fn [t] (show/tick! rt t) (dimmer (peek @packets))) [1500 1750 2000 2250])]
        (is (= :accepted (:status posted)))
        (is (= [:rejected "Invalid parameters"]
               ((juxt :status :message) (last (filter #(= "bad-set" (:event-id %)) (recent rt))))))
        (is (= ["up"] (mapv :event-id (:ramps (show/schedule rt)))) "the ramp keeps running")
        (is (apply < frames) (str "the output keeps rising: " frames))
        (testing "an accepted scheduled set replaces the ramp and its value stays"
          (at! rt 2500 {:op :param/set :event-id "good-set" :cue-id :wash :param :level :value 0.25
                        :in {:beats 1} :source agent})
          (doseq [t [2750 3000 3250]] (show/tick! rt t))
          (is (empty? (:ramps (show/schedule rt))))
          (is (= {:event-id "up" :status :cancelled :reason :superseded :by "good-set"}
                 (select-keys (last (filter #(= "up" (:event-id %)) (recent rt))) [:event-id :status :reason :by])))
          (is (== 0.25 (level rt id)))
          (is (= 64 (dimmer (peek @packets))))))
      (finally (show/stop! rt)))))

(deftest same-beat-events-fire-in-admission-order-after-a-reschedule
  (let [{:keys [rt]} (harness)
        operator {:adapter :repl :session-id "fod"}]
    (try
      (show/tick! rt 0)
      (at! rt 100 {:op :schedule/post :source operator
                   :events [{:id "first" :op :variable/set :variable :section :value "first" :at {:beat 8}}
                            {:id "second" :op :variable/set :variable :section :value "second" :at {:beat 4}}]})
      (show/tick! rt 200)                                   ; the queue is now kept in due order
      (is (= :accepted (:status (at! rt 300 {:op :schedule/move :event-id "second" :at {:beat 8} :source operator}))))
      (is (= ["first" "second"] (mapv :event-id (:upcoming (show/schedule rt)))))
      (show/tick! rt 4100)
      (is (= ["first" "second"] (mapv :event-id (take-last 2 (recent rt))))
          "events fire in the order the projection lists them")
      (is (= "second" (get-in @(:state rt) [:model :variables :section])))
      (finally (show/stop! rt)))))

(deftest a-requester-without-an-identity-owns-no-scheduled-work
  (let [{:keys [rt]} (harness)
        pending #(mapv :event-id (:upcoming (show/schedule rt)))
        now #(inc (get-in @(:state rt) [:model :time-ms]))]
    (try
      (show/tick! rt 0)
      (at! rt 100 {:op :schedule/post :source {:adapter :repl :session-id "fod"}
                   :events [{:id "human" :op :cue/launch :cue-id :wash :in {:bars 8}}]})
      (at! rt 200 {:op :schedule/post :source agent
                   :events [{:id "planned" :op :cue/launch :cue-id :wash :in {:bars 8}}]})
      (doseq [requester [{:type :patch} {:session-id "agent-run"} {:adapter :agent} {:adapter :agent :session-id "other-run"}]]
        (let [moved (at! rt (now) {:op :schedule/move :event-id "planned" :in {:bars 1} :source requester})
              cancelled (at! rt (now) {:op :schedule/cancel :event-ids ["human" "planned"] :source requester})]
          (is (= :rejected (:status moved)) (pr-str requester))
          (is (= [] (:event-ids cancelled)) (pr-str requester))))
      (is (= ["human" "planned"] (pending)))
      (testing "a nil criterion selects nothing, even for an operator"
        (doseq [request [{:event-ids nil} {:label nil} {:destination nil} {:posted-by nil :label nil}]]
          (is (= :rejected (:status (at! rt (now) (merge {:op :schedule/cancel :source {:adapter :web :session-id "s"}}
                                                         request))))
              (pr-str request)))
        (is (= ["human" "planned"] (pending))))
      (testing "a non-human requester naming another poster matches nothing, not its own events"
        (is (= [] (:event-ids (at! rt (now) {:op :schedule/cancel :posted-by {:adapter :repl} :source agent}))))
        (is (= ["human" "planned"] (pending))))
      (testing "the poster still reaches its own event, and an operator surface any event"
        (is (= ["planned"] (:event-ids (at! rt (now) {:op :schedule/cancel :event-ids ["human" "planned"] :source agent}))))
        (is (= ["human"] (:event-ids (at! rt (now) {:op :schedule/cancel :event-ids ["human"]
                                                    :source {:adapter :x-touch-xt :session-id "extender"}})))))
      (finally (show/stop! rt)))))

(deftest only-a-group-opacity-action-overrides-an-opacity-ramp
  (let [{:keys [rt packets]} (harness)
        operator {:adapter :repl :session-id "fod"}]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent :params {:level 1.0}}}))
            group (fn [time action] (at! rt time {:op :group/apply :selector {:instance-ids [id]} :action action
                                                  :source operator}))]
        (at! rt 250 {:op :param/ramp :event-id "fade" :instance-id id :target :opacity :to 0.0
                     :over {:beats 8} :source agent})
        (show/tick! rt 1000)
        (is (= 207 (dimmer (peek @packets))))
        (is (= :accepted (:status (group 1250 {:op :instance/gain-set :value 1.0}))))
        (is (= ["fade"] (mapv :event-id (:ramps (show/schedule rt)))) "a group gain change does not write opacity")
        (is (= 191 (dimmer (peek @packets))) "the fade continues")
        (is (= :accepted (:status (group 1500 {:op :instance/opacity-set :value 0.8}))))
        (is (empty? (:ramps (show/schedule rt))))
        (is (= {:event-id "fade" :status :cancelled :reason :human-override}
               (select-keys (last (recent rt)) [:event-id :status :reason])))
        (is (= 204 (dimmer (peek @packets))) "the operator's group opacity stays"))
      (finally (show/stop! rt)))))

(deftest a-gesture-takes-over-a-ramped-parameter-from-its-current-value
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            _ (at! rt 250 {:op :param/ramp :event-id "up" :instance-id id :param :level :to 1.0
                           :over {:beats 8} :source agent})
            rising (mapv (fn [t] (show/tick! rt t) (dimmer (peek @packets))) (range 500 2000 250))
            gesture {:instance-id id :param :level :control-id :encoder-1 :gesture-id :g1
                     :source {:adapter :push-3 :session-id "push"}}
            operator {:operator-id :front-of-house}
            revision #(get-in @(:state rt) [:model :revision])]
        (is (= 96 (peek rising)))
        (testing "a gesture refused for lack of an operator leaves the ramp and the parameter alone"
          (let [before (revision)
                refused (at! rt 2000 (assoc gesture :op :gesture/begin))]
            (is (= :rejected (:status refused)))
            (is (= before (revision)))
            (is (== 0.0 (level rt id)))
            (is (= ["up"] (mapv :event-id (:ramps (show/schedule rt)))))
            (is (= 112 (dimmer (peek @packets))))))
        (let [begun (at! rt 2250 (assoc gesture :op :gesture/begin) operator)
              touched (into [(dimmer (peek @packets))]
                            (map (fn [t] (show/tick! rt t) (dimmer (peek @packets)))) [2500 2750])]
          (is (= :accepted (:status begun)))
          (is (every? #(<= 127 % 128) touched)
              (str "touching the control does not return the output to the ramp's start value: " touched))
          (is (== 0.5 (level rt id)) "the controller reads the value the ramp had reached")
          (is (empty? (:ramps (show/schedule rt))))
          (is (= [:cancelled :human-override :gesture/begin]
                 ((juxt :status :reason (comp :op :by)) (last (recent rt)))))
          (is (= :accepted (:status (at! rt 3000 (assoc gesture :op :gesture/sample :sequence 1 :value 0.6) operator))))
          (is (= 153 (dimmer (peek @packets))))
          (testing "cancelling the gesture returns to the value it took over, not the ramp's start"
            (is (= :accepted (:status (at! rt 3250 (assoc gesture :op :gesture/cancel) operator))))
            (is (== 0.5 (level rt id))))))
      (finally (show/stop! rt)))))

(defn- back-to-back-scenario
  "Ramp a then ramp b on one parameter, b due on the beat a ends; a scheduled
  set c on the beat b ends; ramp d cut short by ramp e; f cancelled while
  pending. Frames tick every period ms from first-ms, so most land between
  beats. At 120 BPM from beat 0 at 0 ms, beat = ms/500."
  ([] (back-to-back-scenario 125 250))
  ([period first-ms]
   (let [{:keys [rt packets]} (harness)]
     (try
       (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
             ramp (fn [event-id to beats at] {:id event-id :op :param/ramp :instance-id id :param :level
                                              :to to :over {:beats beats} :at {:beat at}})
             posted (at! rt 100 {:op :schedule/post :source agent
                                 :events [(ramp "a" 0.5 4 1) (ramp "b" 1.0 4 5)
                                          {:id "c" :op :param/set :instance-id id :param :level :value 0.2 :at {:beat 9}}
                                          (ramp "d" 0.8 4 10) (ramp "e" 0.4 2 12)
                                          {:id "f" :op :param/set :instance-id id :param :level :value 0.0 :at {:bar 8}}]})
             b-start (volatile! nil)
             series (mapv (fn [t]
                            (show/tick! rt t)
                            (when-let [b (and (nil? @b-start) (some #(when (= "b" (:event-id %)) %)
                                                                        (get-in @(:state rt) [:model :event-subscribers :ramps])))]
                              (vreset! b-start {:dmx (dimmer (peek @packets)) :level (level rt id) :ramp b}))
                            [t (dimmer (peek @packets))])
                          (range first-ms 7250 period))
             cancelled (at! rt 7250 {:op :schedule/cancel :event-ids ["f"] :source agent})]
         {:posted posted :cancelled cancelled :series series :b-start @b-start
          :level (level rt id) :recent (recent rt) :history (vals (get-in @(:state rt) [:model :control :history]))
          :packets @packets :id id})
       (finally (show/stop! rt))))))

(defn- check-back-to-back [period first-ms]
  (let [{:keys [posted cancelled series b-start level recent history id]} (back-to-back-scenario period first-ms)
        outcome (fn [event-id status] (first (filter #(and (= event-id (:event-id %)) (= status (:status %))) recent)))
        context (pr-str {:period period :first-ms first-ms})]
    (is (= :accepted (:status posted)) context)
    (is (= :accepted (:status cancelled)) context)
    (is (= [["a" :fired nil] ["a" :completed nil] ["b" :fired nil] ["b" :completed nil] ["c" :fired nil]
            ["d" :fired nil] ["d" :cancelled :superseded] ["e" :fired nil] ["e" :completed nil] ["f" :cancelled :operator-cancel]]
           (mapv (juxt :event-id :status :reason) recent))
        (str "a ramp whose planned span ends on the beat the next ramp or set is due completed; only d, cut short, "
             "was superseded " context))
    (testing (str "each completed ramp commits its exact target before the next starts " context)
      (is (= 0.5 (:value (outcome "a" :completed))))
      (is (= 1.0 (:value (outcome "b" :completed))))
      (is (some #(= {:op :param/set :instance-id id :param :level :value 0.5 :source (assoc agent :scheduled-event-id "a")}
                    (select-keys (:command %) [:op :instance-id :param :value :source]))
                history))
      (is (some #(= {:op :param/set :instance-id id :param :level :value 1.0 :source (assoc agent :scheduled-event-id "b")}
                    (select-keys (:command %) [:op :instance-id :param :value :source]))
                history))
      (is (= 0.5 (:level b-start)) "b starts on a committed 0.5, so it is not taken for an outside write")
      (is (= [0.5 1.0 5.0] ((juxt :from :to :due-start) (:ramp b-start))))
      (is (= "e" (:by (outcome "d" :cancelled))))
      (is (= 0.4 level)))
    (testing (str "the output never jumps across the ramp-to-ramp hand-overs, up to the set c at beat 9 " context)
      (is (<= 127 (:dmx b-start) 128))
      (let [c-ms (:time-ms (outcome "c" :fired))
            ramped (mapv second (take-while #(< (first %) c-ms) series))]
        (is (every? #(<= (Math/abs (long %)) 10) (map - (rest ramped) ramped)) (str ramped))
        (is (= 51 (some #(when (= c-ms (first %)) (second %)) series)) "the set lands on the frame that crosses beat 9")))
    (testing (str "every outcome carries the time of the frame or command that committed it " context)
      (is (every? #(< (Math/abs (- (:time-ms %) (* 500.0 (:at-beat %)))) 1.0e-6) recent)
          (pr-str (mapv (juxt :event-id :status :at-beat :time-ms) recent))))))

(deftest a-ramp-that-reached-its-end-is-completed-when-the-next-takes-over
  (check-back-to-back 125 250)
  (testing "off-grid frame periods: the outcome is decided musically, not by frame phase or float error"
    (doseq [period (concat (range 11 41) [16.667 33.3])]
      (check-back-to-back period 101)))
  (testing "a replay gives identical output and outcomes"
    (doseq [[period first-ms] [[125 250] [25 101] [18 101]]]
      (let [one (back-to-back-scenario period first-ms)
            two (back-to-back-scenario period first-ms)]
        (is (= (:packets one) (:packets two)) (str period))
        (is (= (:recent one) (:recent two)) (str period))))))

(deftest recent-outcomes-move-with-the-transport-across-a-loop
  (let [{:keys [rt]} (harness)
        manager (connections/sync (:connections rt))
        step! (fn [position at & [discontinuity?]]
                (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms at
                                                   :beat position :bpm 120 :playing? true :confidence 1
                                                   :discontinuity? (boolean discontinuity?)})
                (show/tick! rt at))]
    (try
      (sync/select-source! manager :midi-clock)
      (step! 0.0 100)
      (is (= :accepted (:status (at! rt 100 {:op :schedule/post :source agent
                                             :events [{:id "drop" :op :cue/launch :cue-id :wash
                                                       :launch {:mode :persistent} :at {:bar 1}}
                                                      {:id "swell" :op :param/ramp :cue-id :wash :param :level
                                                       :to 1.0 :over {:beats 2} :at {:bar 1}}]}))))
      (doseq [[position at] [[2.0 1100] [4.0 2100] [5.0 2600] [6.5 3350] [7.0 3600]]] (step! position at))
      (let [before (recent rt)
            schedule (show/schedule rt)
            before-view (show/timeline rt {:bars 2})]
        (is (= [["drop" :fired 4.0 2100] ["swell" :fired 4.0 2100] ["swell" :completed 6.5 3350]]
               (mapv (juxt :event-id :status :at-beat :time-ms) before)))
        (is (and (empty? (:upcoming schedule)) (empty? (:ramps schedule)))
            "only recent outcomes hold beats, so the loop below rebases them on their own")
        (step! 1.0 3700 true)
        (let [after (recent rt)
              view (show/timeline rt {:bars 2})]
          (testing "each outcome keeps its distance behind the transport, and its original time"
            (is (= [["drop" :fired -2.0 -2.0 2100 -6.0] ["swell" :fired -2.0 -2.0 2100 -6.0]
                    ["swell" :completed 0.5 nil 3350 -6.0]]
                   (mapv (juxt :event-id :status :at-beat :due-beat :time-ms :rebased-beats) after)))
            (is (= [-2.0 0.0] ((juxt :start :end) (last after))) "the finished ramp's span moves with it"))
          (testing "the timeline still lists them behind now after the loop"
            (is (= [["drop" :fired -2.0]] (mapv (juxt :event-id :state :beat) (:events view))))
            (is (= [["swell" :completed -2.0 0.0]]
                   (mapv (juxt :event-id :state :start-beat :end-beat) (:ramps view))))
            (is (= [4.0] (mapv :posted-due-beat (:events view))) "the beat it was posted for stays readable")
            (is (= (map :key (:events before-view)) (map :key (:events view)))
                "an outcome keeps its key across the loop, so Studio keeps its element and focus")
            (is (= (map :key (:ramps before-view)) (map :key (:ramps view)))))
          (testing "a later outcome lands on the new timeline without moving the rebased ones"
            (is (= :accepted (:status (at! rt 3800 {:op :schedule/post :source agent
                                                     :events [{:id "again" :op :param/set :cue-id :wash :param :level
                                                               :value 0.5 :at {:beat 2}}]}))))
            (step! 2.0 4200)
            (is (= [-2.0 -2.0 0.5 2.0] (mapv :at-beat (recent rt))))
            (is (not (contains? (last (recent rt)) :rebased-beats))))))
      (finally (show/stop! rt)))))

(deftest a-millisecond-ramp-ending-within-a-frame-of-the-next-is-completed
  (doseq [extra? [false true] period (range 11 41)]
    (let [{:keys [rt]} (harness)]
      (try
        (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
          (at! rt 100 {:op :schedule/post :source agent
                       :events (cond-> [{:id "m" :op :param/ramp :instance-id id :param :level :to 0.5
                                         :over {:ms 2000} :at {:beat 1}}]
                                 ;; An unrelated command admitted first on the same frame moves the
                                 ;; model's :time-ms to now; the outcome must not depend on it.
                                 extra? (conj {:id "x" :op :param/set :instance-id id :param :tint
                                               :value [0.1 0.2 0.3] :at {:beat 5}})
                                 true (conj {:id "n" :op :param/ramp :instance-id id :param :level :to 1.0
                                             :over {:beats 2} :at {:beat 5}}))})
          (doseq [t (range 101 3000 period)] (show/tick! rt t))
          (let [m (filterv #(= "m" (:event-id %)) (recent rt))]
            (is (= [[:fired nil] [:completed nil]] (mapv (juxt :status :reason) m))
                (str "a 2000 ms ramp due at beat 1 ends as the next is due at beat 5; period " period
                     (when extra? ", after an unrelated same-beat set")))
            (is (= 0.5 (:value (second m))))))
        (finally (show/stop! rt))))))

(deftest a-ramp-that-fired-late-hands-over-where-it-is
  (let [{:keys [rt step!]} (clocked-harness)]
    (try
      (step! 0.0 100)
      (let [id (:instance-id (at! rt 100 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            ramp (fn [event-id to beats at] {:id event-id :op :param/ramp :instance-id id :param :level
                                             :to to :over {:beats beats} :at {:beat at}})]
        (at! rt 100 {:op :schedule/post :source agent :events [(ramp "a" 0.5 4 1) (ramp "b" 1.0 4 5)]})
        ;; A forward phase correction on the same source epoch crosses beat 1.
        (step! 0.5 350) (step! 0.9 550) (step! 1.15 600)
        (doseq [k (range 1 80)] (step! (+ 1.15 (* 0.05 k)) (+ 600 (* 25 k))))
        (is (= [["a" :fired nil] ["a" :cancelled :superseded]]
               (mapv (juxt :event-id :status :reason) (take 2 (recent rt))))
            "a's plan ended at beat 5, but it started 0.15 beats late and is still 0.15 beats from its end")
        (is (= 0.0 (level rt id)) "a's target was not committed early")
        (let [b (some #(when (= "b" (:event-id %)) %) (get-in @(:state rt) [:model :event-subscribers :ramps]))]
          (is (< (Math/abs (- 0.48125 (:from b))) 1.0e-9) "b takes over from where a actually was, not from a's target")
          (is (= 5.0 (:due-start b)))))
      (finally (show/stop! rt)))))

(deftest a-takeover-adds-keys-but-never-replaces-core-ramp-fields
  (let [{:keys [rt]} (harness)]
    (try
      (with-redefs [subscribers/takeover (fn [& _] {:from 0.0 :origin 7 :start 999.0 :base 42 :due-start -1.0})]
        (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
          (at! rt 250 {:op :param/ramp :event-id "r" :instance-id id :param :level :to 1.0 :over {:beats 4} :source agent})
          (is (= [7 0.5 0.0 0.5] ((juxt :origin :start :base :due-start) (first (get-in @(:state rt) [:model :event-subscribers :ramps])))))))
      (finally (show/stop! rt)))))

(deftest a-budget-guard-uses-the-owners-lit-forecast
  (let [fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}
                  {:id :right :universe 1 :address 2 :channels {:dimmer 2}}]
        {:keys [rt]} (harness (assoc (live-model) :rig {:fixtures fixtures}))
        post (fn [t id max-lit]
               (at! rt t {:op :schedule/post :source agent
                          :events [{:id id :op :cue/launch :select {:ids [:wash]} :at {:beat 2}
                                    :launch {:mode :persistent :params {:level 1.0}} :guard [{:budget {:max-lit max-lit}}]}]}))]
    (try
      (is (= :accepted (:status (post 0 "over" 1))))
      (is (= :accepted (:status (post 0 "fits" 2))))
      (doseq [t (range 25 1500 25)] (show/tick! rt t))
      (let [by-id (into {} (map (juxt :event-id identity)) (recent rt))]
        (is (= [:cancelled :guard {:lit 2}] ((juxt :status :reason :observed) (by-id "over")))
            "the wash lights both fixtures, one over the limit")
        (is (= :fired (:status (by-id "fits")))))
      (finally (show/stop! rt)))))
