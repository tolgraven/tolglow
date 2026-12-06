(ns tolglow.ramp-handover-test
  "A ramp that takes over a running ramp continues from its position and its
  velocity (#896), observed through captured 16-bit ArtDmx packets from the
  real owner tick."
  (:require [afterglow.control.model :as control]
            [afterglow.control.params :as params]
            [afterglow.output.artnet :as artnet]
            [clojure.test :refer [deftest is testing]]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.persistence :as files]
            [tolglow.show :as show]))

(def ^:private effect
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}
            :tint {:type :color :default [0.0 0.0 0.0] :bounds [-1.0 2.0]}
            :window {:type :range :default [0.0 0.8] :bounds [0.0 1.0]}
            :steps {:type :integer :default 0 :bounds [0 40]}
            :g {:type :gradient :default [{:position 0.0 :color [0.0 0.0 0.0]} {:position 1.0 :color [0.0 0.0 0.0]}]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- live-model []
  (control/new-show
   {:show-id :handover-test :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:wash effect}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    ;; A 16-bit dimmer, so a frame's value resolves well below one DMX step.
    :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer {:offset 1 :fine-offset 2}}}]}}))

(def ^:private poster {:adapter :agent :session-id "handover"})

(def ^:private step-tolerance
  "The declared tolerance: one 8-bit DMX step."
  1.0)

(defn- dmx-steps
  "The captured 16-bit dimmer in 8-bit DMX steps."
  [packet]
  (* 255.0 (/ (+ (* 256 (bit-and 255 (nth packet 18))) (bit-and 255 (nth packet 19))) 65535.0)))

(defn- harness
  "Set the operator's retarget allowance for scenarios that need three moves in one bar."
  ([] (harness nil))
  ([retargets-per-bar]
   (let [packets (atom [])
         sink {:send! (fn [universes _] (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}
         model (cond-> (live-model)
                 retargets-per-bar (assoc-in [:settings :agent-rate-limits :retargets-per-bar] retargets-per-bar))]
     {:rt (show/create-runtime {:model model :sink sink :workspace-options nil}) :packets packets})))

(defn- at!
  ([rt time payload] (at! rt time payload nil))
  ([rt time payload authority]
   (let [reply (show/submit! rt :command payload authority)]
     (show/tick! rt time)
     (deref reply 1000 ::missing))))

(defn- ramps [rt] (get-in @(:state rt) [:model :event-subscribers :ramps]))

(defn- overlay [model now id param]
  (get-in (subscribers/frame-overlays model now) [:params id param]))

(def ^:private frame-ms 25)

(def ^:private handover-ms 1250)

(def ^:private end-ms
  "The superseding ramp spans 4 beats (2000 ms at 120 BPM) from the handover."
  3250)

(defn- span [unit] (if (= :ms unit) {:ms 2000} {:beats 4}))

(defn- scenario
  "Ramp the level 0 -> 1 over 4 beats (or 2000 ms) with ease-in-out from beat
  0.5, and at beat 2.5, its midpoint and fastest point, supersede it with a
  ramp to 0.2 over 4 beats (or 2000 ms) on curve. Frames every 25 ms."
  [old-unit new-unit curve]
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            frame (fn [t] [t (dmx-steps (peek @packets))])
            up (at! rt 250 {:op :param/ramp :event-id "up" :instance-id id :param :level :to 1.0
                            :over (span old-unit) :curve :ease-in-out :source poster})
            before (mapv (fn [t] (show/tick! rt t) (frame t)) (range 275 handover-ms frame-ms))
            down (at! rt handover-ms {:op :param/ramp :event-id "down" :instance-id id :param :level :to 0.2
                                      :over (span new-unit) :curve curve :source poster})
            handover (frame handover-ms)
            ramp (first (ramps rt))
            view (show/timeline rt {:bars 2})
            backup (files/freeze (:model @(:state rt)))
            after (mapv (fn [t] (show/tick! rt t) (frame t)) (range (+ handover-ms frame-ms) 3600 frame-ms))]
        {:up up :down down :ramp ramp :backup backup
         :shape (:shape (some #(when (= "down" (:event-id %)) %) (:ramps view)))
         :frames (vec (concat before [handover] after))
         :level (get-in @(:state rt) [:model :instances id :params :level])
         :recent (get-in @(:state rt) [:model :event-subscribers :recent])
         :packets @packets})
      (finally (show/stop! rt)))))

(defn- velocity-jump
  "The jump in velocity, in DMX steps per frame, at the frame at index:
  second-order one-sided estimates from the two frames before and the two
  after, so the new curve's acceleration does not count, only a discontinuity
  in its slope."
  [xs index]
  (let [x #(double (nth xs %))
        before (/ (+ (* 3.0 (x index)) (* -4.0 (x (dec index))) (x (- index 2))) 2.0)
        after (/ (+ (* -3.0 (x index)) (* 4.0 (x (inc index))) (- (x (+ index 2)))) 2.0)]
    (Math/abs (- after before))))

(defn- kink [frames]
  (velocity-jump (mapv second frames) (first (keep-indexed #(when (= handover-ms (first %2)) %1) frames))))

(def ^:private pairs
  [[:beats :beats :linear] [:beats :ms :smoothstep] [:ms :beats :ease-out] [:ms :ms :linear]])

(deftest a-superseding-ramp-carries-the-velocity-across-beat-and-millisecond-pairs
  (doseq [[old-unit new-unit curve :as pair] pairs]
    (let [{:keys [up down ramp shape frames level recent]} (scenario old-unit new-unit curve)
          context (pr-str pair)]
      (is (= [:accepted :accepted] [(:status up) (:status down)]) context)
      (testing (str "the takeover keeps position and velocity " context)
        (is (< (Math/abs (- 0.5 (:from ramp))) 1.0e-9) "it starts where the outgoing ramp was")
        ;; Ease-in-out over 4 beats is moving at 2 x 1/4 per beat at its midpoint;
        ;; the newcomer spans 4 beats, so it leaves at 2.0 per unit of its progress.
        (is (< (Math/abs (- 2.0 (:handover ramp))) 1.0e-6) (pr-str (:handover ramp)))
        (is (<= (kink frames) step-tolerance)
            (str "no velocity jump beyond one DMX step per frame at the handover: " (kink frames))))
      (testing (str "the target is reached exactly at the planned end " context)
        (is (= 0.2 level))
        (is (= 0.2 (:value (some #(when (and (= "down" (:event-id %)) (= :completed (:status %))) %) recent))))
        (is (every? #(< (Math/abs (- (second %) (* 255.0 (/ 13107 65535.0)))) 1.0e-9)
                    (filter #(>= (first %) end-ms) frames))
            "every frame from the planned end shows the exact 16-bit target")
        (is (> (second (some #(when (= (- end-ms frame-ms) (first %)) %) frames)) 51.0)
            "the frame before the planned end has not arrived yet"))
      (testing (str "the timeline :shape is the sampled output, handover term included " context)
        (is (= 17 (count shape)))
        (doseq [i (range 17)
                :let [t (+ handover-ms (* 125 i))
                      sampled (/ (second (some #(when (= t (first %)) %) frames)) 255.0)
                      drawn (+ 0.5 (* (shape i) (- 0.2 0.5)))]]
          (is (< (Math/abs (- sampled drawn)) 2.0e-4) (pr-str {:i i :sampled sampled :drawn drawn})))
        (is (some #(< % 0.0) shape) "the carried velocity rises above the start before the ramp falls")))))

(deftest without-the-carried-velocity-the-same-handover-kinks
  ;; The control for the tolerance above: the position-only takeover from #893.
  (with-redefs [subscribers/takeover (fn [model previous _action _schema beat now]
                                       (when previous {:from (second (#'subscribers/sample-ramp model previous beat now))}))]
    (doseq [[old-unit new-unit curve] pairs]
      (is (> (kink (:frames (scenario old-unit new-unit curve))) 5.0) (pr-str [old-unit new-unit curve])))))

(deftest a-handover-replays-byte-identically-and-survives-a-backup
  (doseq [[old-unit new-unit curve] pairs]
    (let [one (scenario old-unit new-unit curve)
          two (scenario old-unit new-unit curve)
          fields [:from :to :curve :handover :handover-decay :unit :start :end]]
      (is (= (:packets one) (:packets two)) "replaying the same command log gives identical ArtDmx output")
      (let [restored (files/thaw (live-model) (:backup one))
            ramp (first (get-in restored [:event-subscribers :ramps]))
            sampled (overlay (update-in restored [:transport :beat] + 0.25)
                             (+ handover-ms 125) (get-in ramp [:destination :instance-id]) :level)
            captured (some #(when (= (+ handover-ms 125) (first %)) (/ (second %) 255.0)) (:frames one))]
        (is (= (select-keys (:ramp one) fields) (select-keys ramp fields))
            "the backup keeps the velocity and the span over which it decays")
        (is (< (Math/abs (- sampled captured)) (/ 1.0 65535)) "the restored ramp samples the same output")))))

(deftest saved-handover-state-rejects-invalid-decay-and-discrete-destinations
  (let [backup (:backup (scenario :beats :beats :linear))
        ramp-path [:model :event-subscribers :ramps 0]
        restore #(files/thaw (live-model) %)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid ramp handover velocity"
                          (restore (assoc-in backup (conj ramp-path :handover-decay) 1.00000001))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid ramp handover velocity"
                          (restore (assoc-in backup (conj ramp-path :origin) 0.5))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid ramp handover endpoints"
                          (restore (assoc-in backup (conj ramp-path :to) 2.0))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid ramp handover velocity"
                          (restore (update-in backup ramp-path merge {:from 1.0e308 :to 0.0 :curve :ease-out
                                                                       :handover 2.0e307
                                                                       :destination {:target :variable :variable :large}}))))
    (doseq [param [:steps :g]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid ramp handover destination"
                            (restore (assoc-in backup (into ramp-path [:destination :param]) param)))))))

(deftest saved-origins-belong-to-linear-integer-ramps
  (let [backup (:backup (scenario :beats :beats :linear))
        ramp-path [:model :event-subscribers :ramps 0]
        stepped (update-in backup ramp-path #(-> %
                                                 (dissoc :handover :handover-decay)
                                                 (assoc :from 4 :to 10 :origin 4.25 :curve :linear)
                                                 (assoc-in [:destination :param] :steps)))
        restore #(files/thaw (live-model) %)]
    (is (== 4.25 (get-in (restore stepped) [:event-subscribers :ramps 0 :origin])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid stepped ramp origin"
                          (restore (assoc-in stepped (conj ramp-path :origin) 3.25))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid stepped ramp destination"
                          (restore (assoc-in stepped (conj ramp-path :curve) :ease-out))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid stepped ramp destination"
                          (restore (assoc-in stepped (into ramp-path [:destination :param]) :level))))))

(defn- simple-scenario
  "A ramp on param to first-to over 4 beats on curve from beat 0.5, superseded
  at beat 2.5 by a ramp to second-to over 2 beats on second-curve. Returns the
  new ramp."
  [param first-to curve second-to & [second-curve]]
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
        (at! rt 250 {:op :param/ramp :event-id "a" :instance-id id :param param :to first-to
                     :over {:beats 4} :curve curve :source poster})
        (doseq [t (range 275 handover-ms frame-ms)] (show/tick! rt t))
        (at! rt handover-ms {:op :param/ramp :event-id "b" :instance-id id :param param :to second-to
                             :over {:beats 2} :curve (or second-curve :linear) :source poster})
        (first (ramps rt)))
      (finally (show/stop! rt)))))

(deftest colours-carry-velocity-per-component-and-integers-and-gradients-carry-none
  (let [ramp (simple-scenario :tint [1.0 0.5 0.0] :linear [0.0 0.0 1.0])]
    (is (every? true? (map #(< (Math/abs (- %1 %2)) 1.0e-9) [0.5 0.25 0.0] (:from ramp))))
    ;; Linear over 4 beats at [0.25 0.125 0] per beat, into a 2-beat ramp.
    (is (every? true? (map #(< (Math/abs (- %1 %2)) 1.0e-9) [0.5 0.25 0.0] (:handover ramp))) (pr-str (:handover ramp)))
    (is (= 1.0 (:handover-decay ramp)) "the outgoing span is longer than the incoming one"))
  (doseq [curve [:ease-out :linear]]
    (let [ramp (simple-scenario :steps 20 :linear 0 curve)]
      (is (= 10 (:from ramp)))
      (when (= :linear curve) (is (< (Math/abs (- 10.0 (:origin ramp))) 1.0e-9)))
      (is (not (contains? ramp :handover)) (str "an integer is a stepped destination: " curve))))
  (testing "a curve that cannot start with a finite slope keeps its authored start"
    (let [{:keys [rt]} (harness)]
      (try
        (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
          (at! rt 250 {:op :param/ramp :event-id "a" :instance-id id :param :level :to 1.0 :over {:beats 4} :source poster})
          (at! rt 750 {:op :param/ramp :event-id "b" :instance-id id :param :level :to 0.0 :over {:beats 4}
                       :curve {:type :power :exponent 0.5} :source poster})
          (is (not (contains? (first (ramps rt)) :handover))))
        (finally (show/stop! rt))))))

(deftest a-long-fade-sheds-the-carried-velocity-within-the-outgoing-span
  ;; A 1-beat rise is cut at its midpoint (0.5, rising 1 per beat) by an 8-beat
  ;; fade to black. The fade keeps the rise's velocity but sheds it within one
  ;; beat, the outgoing span: the light swings a little higher and is falling
  ;; well inside that beat, never pinned at full.
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            frame (fn [t] [t (/ (dmx-steps (peek @packets)) 255.0)])]
        (at! rt 250 {:op :param/ramp :event-id "rise" :instance-id id :param :level :to 1.0 :over {:beats 1} :source poster})
        (let [before (mapv (fn [t] (show/tick! rt t) (frame t)) (range 275 500 frame-ms))
              _ (at! rt 500 {:op :param/ramp :event-id "fade" :instance-id id :param :level :to 0.0 :over {:beats 8} :source poster})
              fade (first (ramps rt))
              handover (frame 500)
              after (mapv (fn [t] (show/tick! rt t) (frame t)) (range 525 4600 frame-ms))
              peak (apply max (map second (concat before [handover] after)))
              falling-from (some (fn [[[_ a] [t b]]] (when (< b a) t)) (partition 2 1 (cons handover after)))]
          (is (< (Math/abs (- 8.0 (:handover fade))) 1.0e-9) "the rise's 1 per beat over an 8-beat span")
          (is (= 0.125 (:handover-decay fade)) "shed within the 1-beat outgoing span")
          (is (< peak 0.7) (str "the swing stays near where the rise was cut, not at full: " peak))
          (is (<= falling-from 1000) (str "the light is falling within one outgoing span of the handover: " falling-from))
          (is (apply >= (map second (drop-while #(< (first %) 1000) after))) "and keeps falling")
          (is (= 0.0 (second (last after))) "it reaches black at its planned end")
          (is (<= (velocity-jump (mapv #(* 255.0 (second %)) (concat before [handover] after)) (count before))
                  step-tolerance)
              "and the handover has no velocity kink")))
      (finally (show/stop! rt)))))

(deftest a-gradient-takes-over-from-its-position-and-stays-valid
  (let [{:keys [rt]} (harness 3)
        schema (get-in effect [:params :g])
        white [{:position 0.0 :color [1.0 1.0 1.0]} {:position 1.0 :color [1.0 1.0 1.0]}]
        black [{:position 0.0 :color [0.0 0.0 0.0]} {:position 1.0 :color [0.0 0.0 0.0]}]
        g (fn [id] (get-in @(:state rt) [:model :instances id :params :g]))]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            ramp! (fn [t event-id to beats] (at! rt t {:op :param/ramp :event-id event-id :instance-id id :param :g
                                                       :to to :over {:beats beats} :source poster}))]
        (ramp! 250 "a" white 1)
        (doseq [t (range 275 500 frame-ms)] (show/tick! rt t))
        (is (= :accepted (:status (ramp! 500 "b" white 8))))
        (is (not (contains? (first (ramps rt)) :handover)) "a gradient carries no velocity")
        (doseq [t (range 525 1500 frame-ms)] (show/tick! rt t))
        (is (params/valid-value? schema (get-in (subscribers/frame-overlays (:model @(:state rt)) 1500) [:params id :g])))
        (is (= :accepted (:status (ramp! 1500 "c" black 2))) "a third ramp takes over a valid value")
        (doseq [t (range 1525 1750 frame-ms)] (show/tick! rt t))
        ;; A cancel holds the frame value through the same path a gesture takes over by.
        (is (= :accepted (:status (at! rt 1750 {:op :schedule/cancel :event-ids ["c"] :source poster}))))
        (is (params/valid-value? schema (g id)) (str "the hold commits a valid frame value: " (pr-str (g id))))
        (is (not= black (g id)) "where the ramp was, not its target"))
      (finally (show/stop! rt)))))

(deftest a-third-ramp-inherits-velocity-in-sorted-range-order
  (let [{:keys [rt]} (harness 3)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            ramp! (fn [t event-id to beats]
                    (at! rt t {:op :param/ramp :event-id event-id :instance-id id :param :window :to to
                               :over {:beats beats} :source poster}))]
        (is (= :accepted (:status (ramp! 250 "a" [0.8 0.8] 1))))
        (is (= :accepted (:status (ramp! 725 "b" [0.75 0.8] 8))))
        ;; The lower endpoint moved above the upper one. The emitted high
        ;; endpoint is now the one moving, at 0.25515 per beat.
        (is (= :accepted (:status (ramp! 825 "c" [0.7 0.9] 2))))
        (let [{[lo hi] :from [lo-velocity hi-velocity] :handover} (first (ramps rt))]
          (is (< (Math/abs (- lo 0.8)) 1.0e-9))
          (is (> hi 0.8))
          (is (== 0.0 lo-velocity))
          (is (< (Math/abs (- hi-velocity 0.5103)) 1.0e-9))))
      (finally (show/stop! rt)))))

(deftest rgb-overshoot-respects-intrinsic-bounds-and-inherits-no-velocity-at-clamp-exit
  (let [{:keys [rt]} (harness 3)
        schema (get-in effect [:params :tint])]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            ramp! (fn [t event-id to ms]
                    (at! rt t {:op :param/ramp :event-id event-id :instance-id id :param :tint :to to
                               :over {:ms ms} :source poster}))]
        (is (= :accepted (:status (ramp! 250 "a" [1.0 0.0 0.0] 400))))
        (is (= :accepted (:status (ramp! 600 "b" [0.875 0.2 0.0] 800))))
        (let [model (:model @(:state rt))
              tint #(overlay model % id :tint)]
          (is (params/valid-value? schema (tint 750)))
          (is (== 1.0 (first (tint 750))))
          (is (== 1.0 (first (tint 800))) "the underlying red channel crosses the upper bound here")
          (is (< (first (tint 801)) 1.0)))
        (is (= :accepted (:status (ramp! 800 "c" [0.0 0.4 0.0] 400))))
        (let [ramp (first (ramps rt))]
          (is (== 1.0 (first (:from ramp))))
          (is (== 0.0 (first (:handover ramp))) "red was held right up to the takeover"))
        (is (= :accepted (:status (at! rt 825 {:op :schedule/cancel :event-ids ["c"] :source poster}))))
        (is (params/valid-value? schema (get-in @(:state rt) [:model :instances id :params :tint]))))
      (finally (show/stop! rt)))))

(deftest same-frame-supersedes-pass-through-only-motion-already-in-progress
  (doseq [moving? [false true]]
    (let [{:keys [rt]} (harness (when moving? 3))]
      (try
        (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
              event (fn [event-id to] {:id event-id :op :param/ramp :instance-id id :param :level
                                       :to to :over {:beats 2} :at {:beat 1}})]
          (is (= :accepted (:status (at! rt 100 {:op :schedule/post :source poster
                                                 :events [(event "b" 0.75) (event "c" 0.25)]}))))
          (when moving?
            (is (= :accepted (:status (at! rt 250 {:op :param/ramp :event-id "a" :instance-id id :param :level
                                                   :to 1.0 :over {:beats 4} :source poster})))))
          (show/tick! rt 500)
          (let [ramp (first (ramps rt))]
            (is (= "c" (:event-id ramp)))
            (is (== (if moving? 0.125 0.0) (:from ramp)))
            (is (== (if moving? 0.5 0.0) (:handover ramp)))))
        (finally (show/stop! rt))))))

(deftest an-unrepresentable-correction-keeps-the-authored-easing
  (let [{:keys [rt]} (harness)]
    (try
      (let [ramp! (fn [t event-id to curve]
                    (at! rt t {:op :param/ramp :event-id event-id :target :variable :variable :large
                               :to to :over {:ms 500} :curve curve :source poster}))]
        (is (= :accepted (:status (at! rt 0 {:op :variable/set :variable :large :value 9.0e307 :source poster}))))
        (is (= :accepted (:status (ramp! 250 "a" 1.1e308 :linear))))
        (is (= :accepted (:status (ramp! 500 "b" 0.0 :ease-out))))
        (let [ramp (first (ramps rt))
              model (:model @(:state rt))
              value #(get-in (subscribers/frame-overlays model %) [:variables :large])]
          (is (not (contains? ramp :handover)))
          (is (< (Math/abs (- 1.0 (/ (value 500) 1.0e308))) 1.0e-9))
          (is (< (Math/abs (- 0.5625 (/ (value 625) 1.0e308))) 1.0e-9)))
        (show/tick! rt 1000)
        (is (== 0.0 (get-in @(:state rt) [:model :variables :large]))))
      (finally (show/stop! rt)))))

(deftest adding-a-finite-correction-keeps-the-emitted-value-finite
  (doseq [sign [1.0 -1.0]]
    (let [{:keys [rt]} (harness)]
      (try
        (let [ramp! (fn [t event-id to]
                      (at! rt t {:op :param/ramp :event-id event-id :target :variable :variable :large
                                 :to (* sign to) :over {:ms 1000} :source poster}))]
          (is (= :accepted (:status (at! rt 0 {:op :variable/set :variable :large :value (* sign 1.1e308) :source poster}))))
          (is (= :accepted (:status (ramp! 250 "a" 1.79e308))))
          (is (= :accepted (:status (ramp! 1200 "b" 1.75e308))))
          (is (Double/isFinite (:handover (first (ramps rt)))))
          (let [model (:model @(:state rt))
                value (get-in (subscribers/frame-overlays model 1500) [:variables :large])]
            (is (== (* sign Double/MAX_VALUE) value)))
          (show/tick! rt 2200)
          (is (== (* sign 1.75e308) (get-in @(:state rt) [:model :variables :large]))))
        (finally (show/stop! rt))))))

(deftest an-unobserved-terminal-ramp-does-not-sample-its-timeline-curve
  (let [{:keys [rt]} (harness)
        sample-shape subscribers/handover-shape
        sampled (atom [])]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            ramp! (fn [t event-id to]
                    (at! rt t {:op :param/ramp :event-id event-id :instance-id id :param :level :to to
                               :over {:beats 1} :source poster}))]
        (ramp! 250 "a" 1.0)
        (ramp! 700 "b" 0.95)
        (with-redefs [subscribers/handover-shape (fn [model ramp]
                                                   (swap! sampled conj (:event-id ramp))
                                                   (sample-shape model ramp))]
          (show/tick! rt 1200)
          (is (= 0.95 (get-in @(:state rt) [:model :instances id :params :level])))
          (is (empty? @sampled) "the owner committed with no timeline observer")
          (let [ramp (some #(when (= "b" (:event-id %)) %) (:ramps (show/timeline rt {:bars 2})))]
            (is (= :completed (:state ramp)))
            (is (= 2.0 (get (:shape ramp) 4)) "projection samples the clipped curve on demand")
            (is (= ["b"] @sampled)))))
      (finally (show/stop! rt)))))

(deftest a-ramp-to-its-own-position-swings-and-has-no-shape
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))]
        (at! rt 250 {:op :param/ramp :event-id "a" :instance-id id :param :level :to 1.0 :over {:beats 4} :source poster})
        (doseq [t (range 275 handover-ms frame-ms)] (show/tick! rt t))
        (at! rt handover-ms {:op :param/ramp :event-id "b" :instance-id id :param :level :to 0.5 :over {:beats 4} :source poster})
        (let [b (first (ramps rt))
              view (show/timeline rt {:bars 2})]
          (is (< (Math/abs (- 0.5 (:from b))) 1.0e-9))
          (is (pos? (:handover b)) "it keeps the rise's velocity, so it swings up and returns")
          (is (nil? (:shape (some #(when (= "b" (:event-id %)) %) (:ramps view))))
              "with :from equal to :to there is no direction to draw a shape along")))
      (finally (show/stop! rt)))))

(deftest a-value-held-at-its-bound-carries-no-velocity-and-the-shape-shows-the-clip
  ;; a rises 1 per beat; cut at 0.9 by b, to 0.95 over 1 beat, it swings past
  ;; 1.0, which the [0 1] bounds hold, and c takes over there: the held level
  ;; is not moving, so c starts at rest. b's timeline shape is clipped as the
  ;; output is.
  (let [{:keys [rt packets]} (harness 3)]
    (try
      (let [id (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}}))
            ramp! (fn [t event-id to beats]
                    (at! rt t {:op :param/ramp :event-id event-id :instance-id id :param :level :to to
                               :over {:beats beats} :source poster}))
            level (fn [] (/ (dmx-steps (peek @packets)) 255.0))
            b-shape (fn [view] (:shape (some #(when (= "b" (:event-id %)) %) (:ramps view))))]
        (ramp! 250 "a" 1.0 1)
        (doseq [t (range 275 700 frame-ms)] (show/tick! rt t))
        (ramp! 700 "b" 0.95 1)
        (let [b (first (ramps rt))
              shape (b-shape (show/timeline rt {:bars 2}))
              frames (into {700 (level)} (map (fn [t] (show/tick! rt t) [t (level)])) (range 725 1000 frame-ms))]
          (is (< (Math/abs (- 0.9 (:from b))) 1.0e-9))
          (is (< (Math/abs (- 1.0 (:handover b))) 1.0e-9))
          ;; b spans 500 ms, so samples 0, 4 and 8 land on frames 700, 825 and 950.
          (doseq [i [0 4 8]
                  :let [t (+ 700 (* i 125/4))]]
            (is (< (Math/abs (- (frames t) (+ 0.9 (* (shape i) 0.05)))) 2.0e-4) (pr-str {:i i :t t :shape (shape i)})))
          (is (= 1.0 (frames 825)) "the swing is held at the bound")
          (is (< (Math/abs (- 2.0 (shape 4))) 1.0e-9) "and drawn there")
          (ramp! 1000 "c" 0.0 2)
          (let [c (first (ramps rt))]
            (is (= 255.0 (dmx-steps (peek @packets))) "b is held at the upper bound")
            (is (== 1.0 (:from c)))
            (is (== 0.0 (:handover c)) (pr-str c)))
          (is (= :accepted (:status (at! rt 1025 {:op :instance/end :instance-id id :force? true}))))
          (is (nil? (get-in @(:state rt) [:model :instances id])))
          (is (= shape (b-shape (show/timeline rt {:bars 2}))) "history keeps the clipped shape after the instance ends")
          (let [committed @(:state rt)
                restored (files/thaw (live-model) (files/freeze (:model committed)))]
            (is (= shape (b-shape (show/timeline rt (assoc committed :model restored) {:bars 2})))
                "the history projection is still accurate after a backup"))))
      (finally (show/stop! rt)))))
