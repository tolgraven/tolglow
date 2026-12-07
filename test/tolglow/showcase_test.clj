(ns tolglow.showcase-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.application :as app]
            [tolglow.compiler :as compiler]
            [tolglow.show :as show]
            [tolglow.showcase :as showcase]
            [tolglow.showcase.looks :as looks]
            [tolglow.showcase.rig :as rig]
            [tolglow.showcase.timeline :as timeline])
  (:import [java.security MessageDigest]
           [java.util HexFormat]))

(defn- digest
  "SHA-256 over every captured universe byte, in frame and universe order."
  [frames]
  (let [hash (MessageDigest/getInstance "SHA-256")]
    (doseq [{:keys [universes]} frames
            [universe data] universes]
      (.update hash (byte (bit-and universe 0xff)))
      (.update hash (byte-array (map unchecked-byte data))))
    (.formatHex (HexFormat/of) (.digest hash))))

(defn- saturation
  "Mean (max - min) / max of the lit heads' emitted colour. 0 is white."
  [rows ids]
  (let [lit (filter #(> (apply max %) 0.02) (keep (comp :emitted-color rows) ids))]
    (when (seq lit)
      (/ (reduce + (map #(let [high (apply max %)] (/ (- high (apply min %)) high)) lit)) (count lit)))))

(defn- probe [snapshot]
  {:running (into #{} (map :cue-id) (:instances snapshot))
   :saturation {:tubes (saturation (get-in snapshot [:output :values]) rig/tubes)
                :ribbon (saturation (get-in snapshot [:output :values]) rig/ribbon)}
   :ramps (into #{} (map (juxt (comp :param :destination) :to)) (get-in snapshot [:schedule :ramps]))
   :upcoming (count (get-in snapshot [:schedule :upcoming]))
   :faults (into [] (keep (fn [instance]
                            (when-let [fault (:fault instance)] [(:cue-id instance) (:message fault)])))
                 (:instances snapshot))
   :master (:master snapshot)
   :lit (count (filter (fn [[_ row]] (some pos? (:emitted-color row))) (get-in snapshot [:output :values])))
   :fog-level (get-in snapshot [:output :atmosphere :fog-level])})

(deftest the-rig-fits-the-room-preview-and-uses-three-universes
  (let [fixtures (rig/fixtures)
        by-group (group-by (comp first :groups) fixtures)]
    (is (= {:beam 6 :mover 4 :wash 4 :blinder 2 :hazer 1 :tubes 80 :ribbon 32}
           (update-vals by-group count)))
    (is (= 16 (count (remove #(or (:pixel-layout-id %) (get-in % [:channels :fog])) fixtures)))
        "The Room draws sixteen beams at once")
    (is (<= (count (remove #(get-in % [:channels :fog]) fixtures)) 128)
        "The Room projects at most 128 emitting targets")
    (is (= #{1 2 3} (set (map :universe fixtures))))
    (is (= (count fixtures) (count (distinct (map :id fixtures)))))
    (testing "truss heads hang inverted so their 0..180 degree tilt reaches the floor"
      (is (every? #(= [0 0 180] (:rotation-deg %)) (:beam by-group))))))

(deftest the-cue-grid-covers-every-category-with-ported-and-attached-source-cues
  (let [model (showcase/model)
        cues (get-in model [:registry :cues])
        new-with-sources (filter #(and (= :new (:origin %)) (contains? looks/sources (:id %))) looks/catalogue)]
    (is (= 24 (count cues)))
    (is (>= (count looks/catalogue) 12))
    (is (= #{:atmosphere :colour :intensity :movement :pixel} (set (map :category looks/catalogue))))
    (is (= 12 (count (filter #(= :ported (:origin %)) looks/catalogue))))
    (is (every? :legacy (filter #(= :ported (:origin %)) looks/catalogue)))
    (is (= #{:haze :wash-tide :wash-ember :beam-shafts :mover-orbit :riser-chase :aurora}
           (set (map :id new-with-sources))))
    (testing "the cues from before the after-hours slice keep master's cells, and the new four follow"
      (let [cells (into {} (map (fn [[cell id]] [id cell])) (get-in model [:pages :showcase :cells]))]
        (is (= {:haze [0 0] :wash-tide [1 0] :wash-ember [2 0] :beam-shafts [3 0] :pinstripes [4 0] :bloom-halo [5 0]
                :bloom-keyhole [0 1] :dimmer-sweep [1 1] :strobe [2 1] :blinder-hit [3 1] :aim-lfo [4 1] :can-can [5 1]
                :mover-orbit [0 2] :tube-sparkle [1 2] :confetti [2 2] :riser-chase [3 2] :aurora [4 2]
                :gather-path [5 2] :colour-drift [0 3] :rolling-volume [1 3]}
               (apply dissoc cells looks/after-hours-cues)))
        (is (= {:searchlight-drift [2 3] :twin-cones [3 3] :run [4 3] :matrix-chase [5 3]}
               (select-keys cells looks/after-hours-cues)))))
    (testing "every cue is on the grid and compiles against the rig"
      (is (= (set (keys cues)) (set (vals (get-in model [:pages :showcase :cells])))))
      (doseq [[id effect] (get-in model [:registry :effects])]
        (is (fn? (compiler/compile-effect effect)) (str id))))
    (testing "attached sources name real parameters or the layer priority"
      (doseq [[cue-id bindings] looks/sources
              param (keys bindings)]
        (is (or (= :layer/priority param) (contains? (get-in model [:registry :effects cue-id :params]) param))
            (str cue-id " " param))))
    (is (= #{:mixed-movement :heavy-colour :strobe-chase} (set (keys (:compositions model)))))
    (is (contains? (get-in model [:waveforms :waveforms]) :heartbeat))
    (is (contains? (get-in model [:waveforms :waveforms]) looks/bass-waveform) "the cones' audio LFO is configured")
    (is (empty? (:instances model)) "Loading the show launches nothing")))

(deftest timeline-positions-are-zero-based-and-validated-against-the-show
  (let [model (showcase/model)]
    (is (= 0.0 (timeline/position->beats {:bar 0} showcase/meter)))
    (is (= 78.0 (timeline/position->beats {:bar 19 :beat 2} showcase/meter)))
    (is (= 34.0 (timeline/position->beats {:phrase 2 :beat 2} showcase/meter)))
    (is (empty? (timeline/validate showcase/timeline model)))
    (is (= 128.0 (:length (timeline/prepare showcase/timeline model))))
    (doseq [[event message]
            [[{:at {:bar 0} :op :cue/launch :cue-id :missing} #"not registered"]
             [{:at {:bar 0} :op :param/set :cue-id :haze :param :level :value 2.0} #"does not fit"]
             [{:at {:bar 0} :op :param/ramp :cue-id :haze :param :level :to 0.5 :over {:ms 500}} #"positive beats"]
             [{:at {:bar 0} :op :macro/run :macro-id :missing} #"not saved"]
             [{:at {:bar -1} :op :cue/launch :cue-id :haze} #"zero-based"]
             [{:at {:bar 0} :op :cue/dance :cue-id :haze} #"Unknown timeline action"]]]
      (let [problems (timeline/validate (assoc showcase/timeline :events [event]) model)]
        (is (= [[:events 0]] (mapv :path problems)))
        (is (re-find message (:message (first problems))))))))

(def ^:private probe-timeline
  {:id :probe :bpm 120 :meter showcase/meter :length {:bar 2}
   :events [{:at {:beat 1} :op :cue/launch :cue-id :haze :launch {:params {:level 0.2}}
             :sources {:level {:type :lfo :waveform :sine :period {:beats 2} :from 0.0 :to 0.5}}}
            {:at {:beat 2} :op :param/ramp :cue-id :haze :param :level :to 1.0 :over {:beats 2} :curve :ease-in}
            {:at {:beat 2} :op :cue/launch :cue-id :rolling-volume :launch {:targets rig/tubes}}
            {:at {:beat 5} :op :master/set :value 0.5}
            {:at {:beat 6} :op :instance/end :cue-id :haze}
            {:at {:beat 6} :op :instance/end :cue-id :rolling-volume}]})

(deftest scheduler-events-are-posted-at-absolute-beats-in-authored-order
  (let [prepared (timeline/prepare probe-timeline (showcase/model))
        [post :as posts] (timeline/posts prepared 8.0 2)]
    (is (= 1 (count posts)))
    (is (= {:op :schedule/post :command-id "timeline/probe/2/post/0"
            :source {:adapter :timeline :session-id "probe"}}
           (dissoc post :events)))
    (is (= [{:id "probe/2/0" :label "Launch haze" :op :cue/launch :at {:beat 9.0} :cue-id :haze
             :launch {:params {:level 0.2}}}
            {:id "probe/2/1" :label "Ramp haze level" :op :param/ramp :at {:beat 10.0} :cue-id :haze
             :param :level :to 1.0 :over {:beats 2} :curve :ease-in}
            {:id "probe/2/3" :label "Master" :op :master/set :at {:beat 13.0} :value 0.5}
            {:id "probe/2/4" :label "End haze" :op :instance/end :at {:beat 14.0} :cue-id :haze}]
           (:events post)))
    (testing "what the scheduler cannot run stays a direct command"
      (is (= [[1.0 :modulation/bind :haze] [2.0 :cue/launch :rolling-volume] [6.0 :instance/end :rolling-volume]]
             (mapv (juxt :beat :op :cue-id) (:direct prepared)))))
    (testing "a long timeline is split into batches the scheduler admits"
      (let [many (assoc probe-timeline :events (vec (repeat 130 {:at {:beat 1} :op :master/set :value 1.0})))]
        (is (= [64 64 2] (mapv (comp count :events) (timeline/posts (timeline/prepare many (showcase/model)) 0.0 0))))))))

(deftest direct-commands-fire-once-and-binds-wait-for-the-launched-instance
  (let [model (showcase/model)
        prepared (timeline/prepare probe-timeline model)
        instance (fn [id cue started] {:id id :cue-id cue :order 0 :phase :running :started-at-beat started})
        stale (assoc-in model [:instances "0:1"] (instance "0:1" :haze 8.5))
        fresh (assoc-in model [:instances "0:2"] (instance "0:2" :haze 9.02))
        both (assoc-in fresh [:instances "0:3"] (assoc (instance "0:3" :rolling-volume 10.0) :order 1))
        step (fn [state model beat] (timeline/advance prepared state model beat))
        before (step (timeline/start 8.0 0) model 8.5)
        waiting (step (:state before) stale 9.0)
        bound (step (:state waiting) fresh 9.05)
        launched (step (:state bound) fresh 10.0)
        ended (step (:state launched) both 14.0)
        over (step (:state ended) model 16.0)]
    (is (empty? (:operations before)))
    (is (empty? (:operations waiting)) "An instance from before the launch beat is not the one to bind")
    (is (= 1 (count (get-in waiting [:state :waiting]))))
    (is (= [[:modulation-bind {:instance-id "0:2" :param :level
                               :binding {:type :lfo :waveform :sine :period {:beats 2} :from 0.0 :to 0.5}}]]
           (:operations bound)))
    (is (= [[:command {:op :cue/launch :cue-id :rolling-volume :launch {:targets rig/tubes}
                       :command-id "timeline/probe/0/1" :source {:adapter :timeline :session-id "probe"}}]]
           (:operations launched)))
    (is (= [[:command {:op :instance/end :instance-id "0:3" :command-id "timeline/probe/0/2"
                       :source {:adapter :timeline :session-id "probe"}}]]
           (:operations ended)))
    (is (false? (get-in ended [:state :done?])))
    (is (true? (get-in over [:state :done?])))
    (is (empty? (:operations (step (:state over) model 17.0))) "A finished pass sends nothing more")
    (testing "the same model and beat give the same operations"
      (is (= bound (step (:state waiting) fresh 9.05))))
    (testing "a bind whose cue never starts is reported after its patience"
      (let [stuck (reduce (fn [result beat] (step (:state result) model beat))
                          waiting (map #(+ 9.0 (* 0.01 %)) (range 1 20)))]
        (is (= [{:index 0 :op :modulation/bind :cue-id :haze :param :level}] (get-in stuck [:state :missed])))))))

(deftest replaying-the-timeline-twice-gives-byte-identical-dmx
  (let [first-run (showcase/replay {:snapshot! probe})
        second-run (showcase/replay)
        frames (:dmx first-run)
        probes (:snapshots first-run)
        bar-frame (fn [bar] (nth probes (long (Math/round (/ (* bar 1875.0) 25)))))]
    (testing "the same seed"
      (is (= 2402 (count frames) (count (:dmx second-run))))
      (is (= (digest frames) (digest (:dmx second-run))))
      (is (= frames (:dmx second-run)))
      (is (= [1 2 3] (vec (keys (:universes (first frames))))))
      (is (every? #(= [512 512 512] (mapv count (vals (:universes %)))) frames)))
    (testing "the whole timeline went through the command path cleanly"
      (let [status (:status first-run)
            prepared (timeline/prepare showcase/timeline (showcase/model))]
        (is (:done? status))
        (is (= (+ (count (timeline/posts prepared 0.0 0)) (count (:direct prepared))) (:accepted status))
            "Two scheduler posts and the direct commands, with no command per frame")
        (is (empty? (:rejected status)))
        (is (empty? (:missed status)))
        (is (empty? (:outcomes status)) "Every scheduled event fired and every ramp completed")
        (is (zero? (:pending status))))
      (testing "the owner runs the ramps"
        (is (= 64 (:upcoming (first probes))) "The three opening launches fired on frame 0")
        (is (zero? (:upcoming (peek probes))))
        (is (= #{[:rate 8.0] [:level 1.0] [:saturation 0.95]} (:ramps (bar-frame 18.5))))
        (is (empty? (:ramps (bar-frame 23)))))
      (is (empty? (distinct (mapcat :faults probes))) "No cue faulted on any frame"))
    (testing "every cue on the grid plays at some point, the tolglow-web cues in after-hours"
      (is (= (set (keys (get-in (showcase/model) [:registry :cues])))
             (reduce into looks/after-hours-cues (map :running probes)))))
    (testing "the recorded moments are in the output"
      (is (= #{:haze :aurora :wash-tide} (:running (bar-frame 1))))
      (is (contains? (:running (bar-frame 13)) :can-can))
      (is (contains? (:running (bar-frame 17)) :rolling-volume))
      (is (zero? (:master (bar-frame 19.75))) "Half a bar of darkness before the drop")
      (is (zero? (:lit (bar-frame 19.75))))
      (is (== 1.0 (:master (bar-frame 20.1))))
      (is (contains? (:running (bar-frame 20.1)) :blinder-hit))
      (is (contains? (:running (bar-frame 24.1)) :blinder-hit) "The phrase subscriber fires the second hit")
      (is (> (:lit (bar-frame 21)) 100))
      (is (<= (reduce max (map :lit probes)) 128))
      (is (empty? (:running (peek probes))))
      (is (every? #(< 0.05 (:fog-level %) 0.4) probes) "The room stays hazed without filling up"))
    (testing "the drop's pixels stay saturated rather than washing out to white"
      (let [drop (map bar-frame (range 20.5 23.5 0.25))
            mean (fn [k] (/ (reduce + (map #(get-in % [:saturation k]) drop)) (count drop)))]
        (is (< 0.75 (mean :tubes)))
        (is (< 0.6 (mean :ribbon)))))
    (testing "a different seed changes the seeded looks"
      ;; Compare bars 2-6 under seed 7 with the same frames of the default-seed
      ;; run above (one frame per 25 ms tick, 75 per bar), rather than
      ;; replaying the default seed a third time.
      (let [seven (:dmx (showcase/replay {:from-bar 2 :to-bar 6 :seed 7}))
            from (* 2 75)]
        (is (< 290 (count seven) 310) "about four bars of frames")
        (is (not= (digest seven) (digest (subvec frames from (+ from (count seven))))))))))

(deftest a-looping-player-posts-each-pass-ahead-and-stop-withdraws-the-rest
  (let [short {:id :loop-probe :bpm 128 :meter showcase/meter :length {:bar 2}
               :events [{:at {:bar 0} :op :cue/launch :cue-id :haze :sources (:haze looks/sources)}
                        {:at {:bar 0} :op :param/ramp :cue-id :haze :param :level :to 0.9 :over {:beats 2}}
                        {:at {:bar 1} :op :instance/end :cue-id :haze}]}
        runtime (show/create-runtime {:model (showcase/model) :workspace-options nil :worker-timeout-ms 60000})
        launches (atom #{})]
    (try
      (let [player (showcase/play! runtime {:timeline short :loop? true :origin 0.0})]
        (is (identical? player (showcase/play! runtime {:timeline short})) "A second play keeps the first player")
        (doseq [t (range 0 9500 25)]
          (show/tick! runtime t)
          (swap! launches into (keep (fn [instance] (when (= :haze (:cue-id instance)) (:id instance))))
                 (vals (:instances (:model @(:state runtime))))))
        (let [status (showcase/status player)]
          (is (= 2 (:pass status)) "Five bars in, the third two-bar pass is playing")
          (is (= 3 (count @launches)))
          (is (empty? (:rejected status)))
          (is (empty? (:missed status)))
          (is (empty? (:outcomes status))))
        (is (seq (:upcoming (show/schedule runtime))) "The current pass still has events ahead")
        (showcase/stop! runtime player)
        (doseq [t (range 9500 12000 25)] (show/tick! runtime t))
        (is (empty? (:upcoming (show/schedule runtime))))
        (is (empty? (:instances (:model @(:state runtime))))))
      (finally (show/stop! runtime)))))

(deftest stopping-a-player-cancels-its-active-ramp-with-an-empty-pending-queue
  (let [source {:adapter :repl :session-id "operator"}
        timeline {:id :stop-ramp :bpm 128 :meter showcase/meter :length {:bar 4}
                  :events [{:at {:bar 0} :op :param/ramp :cue-id :haze :param :level :to 0.9 :over {:beats 4}}]}
        runtime (show/create-runtime {:model (showcase/model) :workspace-options nil})]
    (try
      (let [haze (show/submit! runtime {:op :cue/launch :cue-id :haze :launch {:params {:level 0.2}} :source source})
            wash (show/submit! runtime {:op :cue/launch :cue-id :wash-tide :launch {:params {:level 0.2}} :source source})
            wash-ramp (show/post-events! runtime [{:id "operator-wash" :op :param/ramp :at {:bar 0}
                                                   :cue-id :wash-tide :param :level :to 0.8 :over {:beats 4}}]
                                         {:source source})
            player (showcase/play! runtime {:timeline timeline :origin 0.0})]
        (doseq [t (range 0 500 25)] (show/tick! runtime t))
        (let [id (:instance-id @haze)
              wash-id (:instance-id @wash)
              wash-level #(some (fn [instance]
                                  (when (= wash-id (:instance-id instance)) (get-in instance [:params :level])))
                                (:instances (show/parameter-sample runtime)))
              {:keys [upcoming ramps]} (show/schedule runtime)
              ramp-id (:event-id (first (remove #(= "operator-wash" (:event-id %)) ramps)))]
          (is (= :accepted (:status @wash-ramp)))
          (is (empty? upcoming))
          (is (= 2 (count ramps)))
          (showcase/stop! runtime player)
          (show/tick! runtime 500)
          (let [held (get-in @(:state runtime) [:model :instances id :params :level])
                wash-before (wash-level)]
            (is (and (number? held) (< 0.2 held 0.9)))
            (is (= ["operator-wash"] (mapv :event-id (:ramps (show/schedule runtime)))))
            (is (some #(and (= ramp-id (:event-id %)) (= :cancelled (:status %))) (:recent (show/schedule runtime))))
            (show/tick! runtime 750)
            (is (= held (get-in @(:state runtime) [:model :instances id :params :level])))
            (is (< wash-before (wash-level)))
            (is (= source (get-in @(:state runtime) [:model :instances id :source])))
            (is (empty? (:rejected (showcase/status player)))))))
      (finally (show/stop! runtime)))))

(deftest stopping-a-player-preserves-other-work-and-releases-its-own-launches
  (let [operator {:adapter :repl :session-id "operator"}
        accent {:id :accent :match {:type :clock/beat :category :clock}
                :actions [{:op :cue/launch :select {:ids [:wash-ember] :pick :first}
                           :launch {:mode :one-shot :duration {:beats 3}}}]}
        other-accent (assoc-in accent [:actions 0 :select :ids] [:dimmer-sweep])
        timeline {:id :owned-work :bpm 128 :meter showcase/meter :length {:bar 4}
                  :events [{:at {:bar 0} :op :cue/launch :cue-id :haze}
                           {:at {:bar 0} :op :cue/launch :cue-id :rolling-volume :launch {:targets rig/tubes}}
                           {:at {:bar 0} :op :subscriber/save :subscriber accent}
                           {:at {:bar 0} :op :macro/run :macro-id :heavy-colour}
                           {:at {:bar 0} :op :macro/run :macro-id :strobe-chase}
                           {:at {:bar 3} :op :master/set :value 0.9}]}
        runtime (show/create-runtime {:model (showcase/model) :workspace-options nil})
        committed-model #(get @(:state runtime) :model)]
    (try
      (let [macro (show/submit! runtime :composition-run {:id :mixed-movement :source operator})
            haze (show/submit! runtime {:op :cue/launch :cue-id :haze :launch {:mode :one-shot :duration {:beats 6}}
                                        :source operator})
            other-event (show/post-events! runtime [{:id "operator-level" :op :master/set :at {:bar 3} :value 0.8}]
                                           {:source operator})
            subscriber (show/register-event-subscriber! runtime other-accent)
            player (showcase/play! runtime {:timeline timeline :origin 0.0})]
        (doseq [t (range 0 700 25)] (show/tick! runtime t))
        (is (every? #(= :accepted (:status @%)) [macro haze other-event subscriber]))
        (let [before (committed-model)
              operator-haze (:instance-id @haze)
              before-cues (set (map :cue-id (vals (:instances before))))]
          (is (= #{:mixed-movement :heavy-colour :strobe-chase} (set (keys (:composition-runs before)))))
          (is (every? before-cues [:haze :rolling-volume :wash-ember :dimmer-sweep]))
          (is (= 2 (count (get-in before [:event-subscribers :subscribers]))))
          (let [restart (show/submit! runtime :composition-run {:id :strobe-chase :source operator})]
            (showcase/stop! runtime player)
            (doseq [t (range 700 950 25)] (show/tick! runtime t))
            (is (= :accepted (:status @restart))))
          (let [after (committed-model)
                active (remove #(= :releasing (:phase %)) (vals (:instances after)))
                active-cues (set (map :cue-id active))]
            (is (= #{:mixed-movement :strobe-chase} (set (keys (:composition-runs after)))))
            (is (= operator (get-in after [:composition-runs :strobe-chase :requested-by])))
            (is (= #{:haze :pinstripes :can-can :dimmer-sweep} (disj active-cues :strobe)))
            (is (= [operator-haze] (into [] (keep #(when (= :haze (:cue-id %)) (:id %))) active)))
            (is (= [other-accent] (get-in after [:event-subscribers :subscribers])))
            (is (= ["operator-level"] (mapv :event-id (:upcoming (show/schedule runtime)))))
            (is (empty? (:rejected (showcase/status player)))))))
      (finally (show/stop! runtime)))))

(deftest a-stale-stop-cannot-remove-a-replacement-with-the-same-timeline-id
  (let [timeline {:id :replace-player :bpm 128 :meter showcase/meter :length {:bar 4}
                  :events [{:at {:bar 0} :op :cue/launch :cue-id :haze :sources (:haze looks/sources)}
                           {:at {:bar 1} :op :master/set :value 0.6}]}
        runtime (show/create-runtime {:model (showcase/model) :workspace-options nil})]
    (try
      (let [first (showcase/play! runtime {:timeline timeline :origin 0.0})]
        ;; The first post is still queued when the player is stopped.
        (showcase/stop! runtime first)
        (let [replacement (showcase/play! runtime {:timeline timeline :origin 0.25})]
          (showcase/stop! runtime first)
          (doseq [t (range 0 400 25)] (show/tick! runtime t))
          (is (identical? replacement (showcase/play! runtime {:timeline timeline})))
          (is (= 1 (count (:upcoming (show/schedule runtime)))))
          (is (= [:haze] (mapv :cue-id (:instances (show/snapshot runtime)))))
          (is (= 2 (:accepted (showcase/status replacement))))
          (is (empty? (:missed (showcase/status replacement))))
          (is (empty? (:rejected (showcase/status replacement))))
          (testing "a refused stop keeps the observer available for a retry"
            (dotimes [_ 256] (show/submit! runtime {:op :master/set :value 1.0}))
            (is (= :queue-full (:code (peek (:rejected (showcase/stop! runtime replacement))))))
            (is (identical? replacement (showcase/play! runtime {:timeline timeline})))
            (doseq [t (range 400 650 25)] (show/tick! runtime t))
            (showcase/stop! runtime replacement)
            (show/tick! runtime 650)
            (is (empty? (:upcoming (show/schedule runtime)))))))
      (finally (show/stop! runtime)))))

(deftest stopping-reports-a-cue-protected-after-the-player-launched-it
  (let [timeline {:id :protect-running-cue :bpm 128 :meter showcase/meter :length {:bar 4}
                  :events [{:at {:bar 0} :op :cue/launch :cue-id :haze}
                           {:at {:bar 0} :op :cue/launch :cue-id :beam-shafts}
                           {:at {:bar 3} :op :master/set :value 0.6}]}
        runtime (show/create-runtime {:model (showcase/model) :workspace-options nil})]
    (try
      (let [player (showcase/play! runtime {:timeline timeline :origin 0.0})]
        (show/tick! runtime 0)
        (let [haze (get-in @(:state runtime) [:model :registry :cues :haze])
              protect (show/submit! runtime {:op :cue/put :cue (-> haze (dissoc :version) (assoc :operator-only? true))
                                              :source {:adapter :repl :session-id "operator"}})]
          (show/tick! runtime 25)
          (is (= :accepted (:status @protect)))
          (let [haze-id (:id (some #(when (= :haze (:cue-id %)) %) (:instances (show/snapshot runtime))))]
            (showcase/stop! runtime player)
            (doseq [t (range 50 300 25)] (show/tick! runtime t))
            (is (empty? (:upcoming (show/schedule runtime))))
            (is (= [:haze] (mapv :cue-id (remove #(= :releasing (:phase %)) (:instances (show/snapshot runtime))))))
            (let [receipt (first (:rejected (showcase/status player)))]
              (is (= :showcase-cleanup-incomplete (:code receipt)))
              (is (= [{:op :instance/end :instance-id haze-id :code :operator-owned}]
                     (mapv #(select-keys % [:op :instance-id :code]) (:refusals receipt))))))))
      (finally (show/stop! runtime)))))

(deftest the-documented-configs-play-their-timelines-in-preview
  (doseq [[config timeline accepted opening-cues]
          [[showcase/config :first-light 7 #{:haze :aurora :wash-tide}]
           [showcase/after-hours-config :after-hours 2 #{:haze :wash-tide :searchlight-drift :matrix-chase}]]]
    (testing (name timeline)
      (let [runtime (app/start! (-> config
                                   (assoc :web-server false)
                                   (update :show merge {:recovery false :workspace-options nil})))]
        (try
          (is (= [:show :showcase-timeline] (get-in runtime [:application :loaded-components])))
          (let [player (get-in runtime [:application :modules :showcase-timeline :player])
                deadline (+ (System/currentTimeMillis) 20000)]
            (while (and (< (System/currentTimeMillis) deadline)
                        (< (:accepted (showcase/status player)) accepted))
              (Thread/sleep 50))
            (let [status (showcase/status player)
                  snapshot (show/snapshot runtime)]
              (is (>= (:accepted status) accepted) "The opening scheduler posts and binds were accepted")
              (is (empty? (:outcomes status)))
              (is (empty? (:rejected status)))
              (is (= timeline (:timeline status)))
              (is (= {:type :preview} (get-in snapshot [:status :output])))
              (is (= opening-cues (into #{} (map :cue-id) (:instances snapshot))))
              (is (empty? (keep :fault (:instances snapshot))))
              (is (= 3 (count (get-in snapshot [:output :universes]))))))
          (finally (app/stop! runtime)))))))
