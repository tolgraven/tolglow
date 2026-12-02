(ns tolglow.knob-follower-test
  "A continuous linked-knob envelope that follows with bounded acceleration
  (#914), through the real show owner: a reversal keeps position and velocity,
  the move settles exactly on the plain value, replays at different frame
  rates commit the same values at the same beats, and the move freezes with
  the transport, keeps its musical time across a rebase and survives a backup."
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [clojure.test :refer [deftest is testing]]
            [tolglow.clock :as show-clock]
            [tolglow.composition.follower :as follower]
            [tolglow.knobs :as knobs]
            [tolglow.persistence :as files]
            [tolglow.show :as show]))

(def ^:private effect
  {:id :wash :version 1
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}
            :shape {:type :enum :values [:dot :bar :ring] :default :dot}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- base-model []
  (control/new-show {:show-id :follow :transport {:playing? true :beat 0.0 :bpm 120.0}
                     :registry {:effects {:wash effect} :cues {:wash {:id :wash :effect-id :wash :version 1}}}
                     :rig {:fixtures [{:id :head :universe 1 :address 1 :channels {:dimmer 1}}]}}))

(defn- running-model []
  (let [{:keys [model ack]} (control/apply-command (base-model)
                                                   {:op :cue/launch :cue-id :wash :launch {:mode :persistent}
                                                    :command-id "launch" :show-id :follow :epoch 0
                                                    :source {:adapter :test} :time-ms 0})]
    (assert (= :accepted (:status ack)) (pr-str ack))
    model))

(def ^:private studio {:adapter :studio :session-id "follow-test"})

(def ^:private envelope
  "The whole range in 1 beat either way, full speed reached in half a beat:
  an acceleration limit of 2 ranges per beat²."
  {:attack {:beats 1} :release {:beats 1} :accelerate {:beats 1/2}})

(def ^:private accel 2.0)

(defn- link [envelope]
  {:id "level" :destination {:kind :param :cue-id :wash :param :level} :range [0.0 1.0] :envelope envelope})

(defn- runtime [] (show/create-runtime {:model (running-model) :workspace-options nil}))

(defn- model-of [rt] (:model @(:state rt)))

(defn- submit! [rt time payload]
  (let [reply (show/submit! rt :command (merge {:source studio} payload))]
    (show/tick! rt time)
    (let [ack (deref reply 5000 ::missing)]
      (assert (= :accepted (:status ack)) (pr-str ack))
      ack)))

(defn- level [rt]
  (get-in (some #(when (= :wash (:cue-id %)) %) (vals (:instances (model-of rt)))) [:params :level]))

(defn- beat [rt] (get-in (model-of rt) [:transport :beat]))

(defn- turn! [rt t value] (submit! rt t {:op :knob/set :knob-id "k" :value (double value)}))

(defn- frame! [rt t] (show/tick! rt t) [t (beat rt) (level rt)])

(defn- reversal
  "Create the knob at 0, turn it to 1 at 100 ms and back to 0.1 at reverse-ms,
  ticking every period ms until 3000 ms. Returns [t beat committed-level] rows."
  [envelope period reverse-ms]
  (let [rt (runtime)]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link envelope)]})
      (turn! rt 20 0.0)
      (let [ticks (fn [from to] (mapv #(frame! rt %) (range from to period)))
            a (ticks 40 100)
            turned [(do (turn! rt 100 1.0) 100) (beat rt) (level rt)]
            b (ticks (+ 100 period) reverse-ms)
            _ (turn! rt reverse-ms 0.1)
            c [[reverse-ms (beat rt) (level rt)]]
            d (ticks (+ reverse-ms period) 3000)]
        (vec (concat a [turned] b c d)))
      (finally (show/stop! rt)))))

(defn- second-differences [rows]
  (let [xs (mapv #(nth % 2) rows)]
    (mapv (fn [a b c] (- (+ a c) (* 2.0 b))) xs (rest xs) (drop 2 xs))))

(deftest a-reversed-continuous-link-keeps-its-velocity
  (let [rows (reversal envelope 20 500)
        ;; 20 ms frames at 120 BPM are 0.04 beats.
        bound (+ (* accel 0.04 0.04) 1.0e-9)
        moving (drop-while #(< (first %) 100) rows)]
    (is (every? #(<= (Math/abs %) bound) (second-differences moving))
        (str "no first-difference jump beyond the acceleration limit: " (apply max (map #(Math/abs %) (second-differences moving)))))
    (is (> (apply max (map #(nth % 2) rows)) (nth (some #(when (= 500 (first %)) %) rows) 2))
        "turned back while rising, it carries on up a little before it turns")
    (is (= 0.1 (nth (peek rows) 2)) "it settles exactly on the plain value at the knob position")
    (is (every? #(<= 0.0 (nth % 2) 1.0) rows))
    (testing "the linear slew of the same envelope without :accelerate kinks at the reversal"
      (let [linear (reversal (dissoc envelope :accelerate) 20 500)]
        (is (> (apply max (map #(Math/abs %) (second-differences (drop-while #(< (first %) 100) linear)))) 0.07))))))

(deftest replays-at-25-and-40-ms-frames-commit-the-same-values-at-the-same-beats
  (let [at-25 (into {} (map (fn [[t b x]] [t [b x]])) (reversal envelope 25 500))
        at-40 (into {} (map (fn [[t b x]] [t [b x]])) (reversal envelope 40 500))
        shared (sort (filter #(contains? at-40 %) (keys at-25)))]
    (is (< 10 (count shared)))
    (doseq [t shared
            :let [[b1 x1] (at-25 t) [b2 x2] (at-40 t)]]
      (is (< (Math/abs (- b1 b2)) 1.0e-9))
      (is (< (Math/abs (- x1 x2)) 1.0e-9) (pr-str {:t t :at-25 x1 :at-40 x2})))
    (is (= 0.1 (second (at-25 2900)) (second (at-40 2900))))))

(deftest a-partial-envelope-edit-uses-the-current-link-and-keeps-motion-continuous
  (let [rt (runtime)
        original {:attack {:beats 1.0} :release {:bars 7/8} :accelerate {:beats 3/4}}
        link (assoc (link original) :range [1/8 7/8] :unit :dmx)
        repl-link (assoc link :range [1/4 7/8] :direction :down)
        studio-edit {:op :knob/link :knob-id "k" :link (select-keys link [:id :destination])
                     :expected-envelope (assoc original :attack {:beats 1})
                     :envelope-changes {:attack {:beats 9/2}}}
        knob #(get-in (model-of rt) [:knobs :knobs "k"])
        saved #(first (:links (knob)))
        position #(knobs/output-level (model-of rt) (knob) (saved))
        velocity #(knobs/output-velocity (model-of rt) (knob) (saved))]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [link]})
      (submit! rt 10 {:op :knob/link :knob-id "k" :link repl-link :source {:adapter :repl}})
      (turn! rt 20 0.0)
      (turn! rt 100 1.0)
      (show/tick! rt 300)
      (let [before (position)
            speed (velocity)
            dimmer (level rt)]
        (is (< 0.0 before 1.0))
        (is (pos? speed))
        (is (true? (:replaced? (submit! rt 300 studio-edit))))
        (is (< (Math/abs (- before (position))) 1.0e-12))
        (is (< (Math/abs (- speed (velocity))) 1.0e-12))
        (is (< (Math/abs (- dimmer (level rt))) 1.0e-12))
        (is (= (assoc original :attack {:beats 9/2}) (:envelope (saved))))
        (is (= (select-keys repl-link [:range :direction :destination :unit])
               (select-keys (saved) [:range :direction :destination :unit]))))
      (let [before (knob)
            reply (show/submit! rt :command (assoc studio-edit :envelope-changes {:attack {:beats 3}}))]
        (show/tick! rt 300)
        (let [ack (deref reply 5000 ::missing)]
          (is (= :rejected (:status ack)))
          (is (= :invalid-knob (:code ack)))
          (is (= before (knob)))))
      (submit! rt 300 (assoc studio-edit :expected-envelope (:envelope (saved))
                            :envelope-changes {:attack nil :release nil :accelerate nil}))
      (is (nil? (:envelope (saved))))
      (is (nil? (:motion (knob))))
      (is (== 1/4 (level rt)))
      (finally (show/stop! rt)))))

(deftest a-follower-freezes-on-stop-and-keeps-its-musical-time-across-a-rebase
  (let [rt (runtime)]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link envelope)]})
      (turn! rt 20 0.0)
      (turn! rt 100 1.0)
      (let [before (mapv #(frame! rt %) (range 120 400 20))
            step (- (nth (peek before) 2) (nth (peek (pop before)) 2))]
        (submit! rt 400 {:op :transport/set :transport {:playing? false}})
        (let [held (level rt) entry (get-in (model-of rt) [:knobs :knobs "k" :motion "level"])]
          (is (= #{:velocity :accel} (into #{} (filter #{:velocity :accel}) (keys entry))) "the move is a follower")
          (is (every? #(= held (nth % 2)) (mapv #(frame! rt %) (range 420 900 20))) "it holds while stopped")
          (submit! rt 900 {:op :transport/set :transport {:playing? true}})
          (let [[_ _ resumed] (frame! rt 920)
                resumed-step (- resumed held)]
            ;; The stop landed mid-frame, so the first step after it may be part of a frame.
            (is (<= 0.0 resumed-step (+ step (* accel 0.04 0.04) 1.0e-9))
                "it carries on without catching up")))
        (let [m (model-of rt) at (level rt)]
          (swap! (:state rt) update :model show-clock/rebase {:beat (+ (beat rt) 8.0) :time-ms (:time-ms m)})
          (is (< (Math/abs (- at (knobs/output-level (model-of rt) (get-in (model-of rt) [:knobs :knobs "k"])
                                                    (link envelope))))
                 1.0e-9)
              "a seek leaves the follower where it was")))
      (finally (show/stop! rt)))))

(deftest a-follower-move-survives-a-backup-and-malformed-moves-are-dropped
  (let [rt (runtime)]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link envelope)]})
      (turn! rt 20 0.0)
      (turn! rt 100 1.0)
      (mapv #(frame! rt %) (range 120 300 20))
      (turn! rt 300 0.2)
      (let [model (model-of rt)
            entry (get-in model [:knobs :knobs "k" :motion "level"])
            backup (files/freeze model)
            restored (files/thaw (base-model) backup)
            again (get-in restored [:knobs :knobs "k" :motion "level"])]
        (is (pos? (:velocity entry)) "the reversal took over a rising velocity")
        (is (= (select-keys entry [:from :beats :velocity :accel :start]) (select-keys again [:from :beats :velocity :accel :start])))
        (doseq [bad [{:accel -1.0} {:accel ##Inf} {:velocity "fast"} {:accel 1.0 :beats 0.0}]]
          (let [state (assoc-in (:knobs model) [:knobs "k" :motion "level"] (merge entry bad))]
            (is (nil? (get-in (knobs/restore state {} 1 (beat rt)) [:knobs "k" :motion "level"])) (pr-str bad))))
        (let [corrupt (assoc-in backup [:model :knobs :knobs "k" :motion "level" :velocity] 1.0e200)
              knob (get-in (files/thaw (base-model) corrupt) [:knobs :knobs "k"])]
          (is (= (get-in model [:knobs :knobs "k" :links]) (:links knob)))
          (is (nil? (:motion knob)) "a finite saved velocity can still produce an unrepresentable plan")))
      (finally (show/stop! rt)))))

(deftest owner-and-projection-sample-one-plan-per-move-and-rebuild-it-on-restore
  (let [rt (runtime)
        plan follower/plan
        plans (volatile! 0)
        motion-path [:model :knobs :knobs "k" :motion "level"]]
    (try
      (with-redefs [follower/plan (fn [& inputs] (vswap! plans inc) (apply plan inputs))]
        (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link envelope)]})
        (turn! rt 100 1.0)
        (doseq [t (range 120 300 20)]
          (show/tick! rt t)
          (knobs/knob-view (model-of rt) "k"))
        (is (= 1 @plans))
        (turn! rt 300 0.2)
        (is (= 2 @plans))
        (let [model (model-of rt)
              rebased (show-clock/rebase model {:beat (+ 8.0 (beat rt)) :time-ms (:time-ms model)})
              backup (files/freeze model)
              current (get-in (knobs/knob-view model "k") [:links 0 :moving :level])
              after (get-in (knobs/knob-view rebased "k") [:links 0 :moving :level])]
          (is (< (Math/abs (- current after)) 1.0e-9))
          (is (= 2 @plans))
          (is (empty? (meta (get-in backup motion-path))))
          (let [restored (files/thaw (base-model) backup)]
            (is (= 3 @plans))
            (knobs/knob-view restored "k")
            (is (= 3 @plans)))))
      (finally (show/stop! rt)))))

(deftest an-unrepresentable-follower-is-refused-without-changing-a-linear-move
  (let [rt (runtime)
        at! (fn [t payload]
              (let [reply (show/submit! rt payload)]
                (show/tick! rt t)
                (deref reply 5000 ::missing)))
        tiny {:attack {:beats 1.0e-200} :release {:beats 1} :accelerate {:beats 1.0e-200}}
        linear {:attack {:beats Double/MIN_VALUE} :release {:beats 1}}]
    (try
      (let [ack (at! 0 {:op :knob/create :knob-id "k" :name "K" :links [(link tiny)]})]
        (is (= :rejected (:status ack)))
        (is (re-find #"finite speed and acceleration" (str (:message ack)))))
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link linear)]})
      (turn! rt 100 1.0)
      (let [ack (at! 100 {:op :knob/link :knob-id "k" :link (link envelope)})]
        (is (= :rejected (:status ack)))
        (is (re-find #"finite motion plan" (str (:message ack)))))
      (show/tick! rt 101)
      (is (= 1.0 (level rt)))
      (finally (show/stop! rt)))))

(deftest follower-settle-writes-the-exact-value-even-if-the-takeover-was-within-tolerance
  (doseq [[env expected] [[envelope 1.0e-10] [(dissoc envelope :accelerate) 0.0]]]
    (let [rt (runtime)
          link (assoc (link env) :range [0.0 1.0e-10] :input [0.0 0.1])]
      (try
        (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [link]})
        (turn! rt 100 1.0)
        (show/tick! rt 300)
        (turn! rt 350 0.2)
        (is (= 0.0 (level rt)))
        (show/tick! rt 1000)
        (is (= expected (level rt)))
        (finally (show/stop! rt))))))

(deftest acceleration-is-refused-on-a-stepped-link
  (let [rt (runtime)]
    (try
      (let [reply (show/submit! rt :command {:source studio :op :knob/create :knob-id "k" :name "K"
                                             :links [{:id "shape" :destination {:kind :param :cue-id :wash :param :shape}
                                                      :range [:dot :ring] :envelope envelope}]})]
        (show/tick! rt 0)
        (let [ack (deref reply 5000 ::missing)]
          (is (= :rejected (:status ack)))
          (is (re-find #"(?i)acceleration" (str (:message ack))))))
      (finally (show/stop! rt)))))

(deftest a-quick-reversal-brakes-at-the-faster-envelope
  ;; Fast attack (a quarter beat), slow release (4 beats): the rising level is
  ;; turned back after 0.12 beats. Braking at the slow release's limit would
  ;; fling it to the top; it brakes at the attack's own limit and turns at once.
  (let [env {:attack {:beats 1/4} :release {:beats 4} :accelerate {:beats 1/2}}
        rt (runtime)]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link env)]})
      (turn! rt 20 0.0)
      (turn! rt 100 1.0)
      (mapv #(frame! rt %) (range 120 160 20))
      (turn! rt 160 0.0)
      (let [entry (get-in (model-of rt) [:knobs :knobs "k" :motion "level"])
            rows (mapv #(frame! rt %) (range 180 6000 20))
            peak (apply max (map #(nth % 2) rows))
            top (some #(when (= peak (nth % 2)) (first %)) rows)]
        (is (= 8.0 (:brake entry)) "the attack's limit, 1 / (1/4 x 1/2)")
        (is (< peak 0.15) (str "it turns near where it was reversed, not at the top: " peak))
        (is (< top 300) "within a few frames")
        (is (= 0.0 (nth (peek rows) 2)) "and settles at the bottom")
        (is (every? #(<= (Math/abs %) (+ (* 8.0 0.04 0.04) 1.0e-9)) (second-differences rows))
            "never accelerating beyond the faster limit"))
      (finally (show/stop! rt)))))

(defn- captured-runtime [model]
  (let [packet (volatile! nil)
        sink {:send! (fn [universes _] (vreset! packet (artnet/artdmx-packet 1 1 (get universes 1))))}]
    [(show/create-runtime {:model model :sink sink :workspace-options nil}) packet]))

(defn- motion [rt] (get-in (model-of rt) [:knobs :knobs "k" :motion "level"]))

(defn- dimmer-code [^bytes packet]
  (+ (* 256 (bit-and 255 (aget packet 18))) (bit-and 255 (aget packet 19))))

(deftest a-second-quick-retarget-keeps-the-active-braking-limit
  (let [env {:attack {:beats 1/4} :release {:beats 4} :accelerate {:beats 1/2}}
        model (assoc-in (running-model) [:rig :fixtures 0 :channels :dimmer] {:offset 1 :fine-offset 2})
        [rt packet] (captured-runtime model)
        repl! (fn [runtime t value]
                (submit! runtime t {:op :knob/set :knob-id "k" :value value :source {:adapter :repl}}))
        finish! (fn [runtime packet]
                  (repl! runtime 270 0.2)
                  {:motion (select-keys (motion runtime) [:from :velocity :brake])
                   :frames (mapv (fn [t]
                                   (show/tick! runtime t)
                                   [(level runtime) (dimmer-code @packet)])
                                 (range 280 2010 10))})]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link env)]})
      (repl! rt 100 1.0)
      (doseq [t (range 110 250 10)] (show/tick! rt t))
      (repl! rt 250 0.1)
      (show/tick! rt 260)
      (let [restored (files/thaw model (files/read-string (files/write-string (model-of rt))))
            [resumed resumed-packet] (captured-runtime restored)]
        (try
          (is (= 8.0 (:brake (motion rt)) (:brake (motion resumed))))
          (let [{:keys [frames motion] :as continued} (finish! rt packet)
                peak (apply max (map first frames))]
            (is (< (Math/abs (- 0.4496 (:from motion))) 1.0e-9))
            (is (< (Math/abs (- 2.08 (:velocity motion))) 1.0e-9))
            (is (= 8.0 (:brake motion)))
            (is (< (Math/abs (- 0.72 peak)) 1.0e-9) (str "peak: " peak))
            (is (= 0.2 (first (peek frames))))
            (is (every? (fn [[level code]] (= (Math/round (* 65535.0 level)) code)) frames))
            (is (= continued (finish! resumed resumed-packet))))
          (finally (show/stop! resumed)))
        (testing "once the inherited velocity has stopped, a later retarget uses the slow release's limit"
          (let [[later _packet] (captured-runtime restored)]
            (try
              (show/tick! later 540)
              (is (neg? (knobs/output-velocity (model-of later) (get-in (model-of later) [:knobs :knobs "k"]) (link env))))
              (repl! later 550 0.69)
              (is (= 0.5 (:brake (motion later))))
              (finally (show/stop! later))))))
      (finally (show/stop! rt)))))

(deftest a-follower-brakes-into-the-end-of-the-range
  ;; A fast linear move near the top is edited into a follower: it carries 4
  ;; per beat towards 1.0 with 0.2 to go, more than its limit can stop. It
  ;; brakes into the end instead of hitting it at speed.
  (let [fast {:attack {:beats 1/4} :release {:beats 1/4}}
        rt (runtime)]
    (try
      (submit! rt 0 {:op :knob/create :knob-id "k" :name "K" :links [(link fast)]})
      (turn! rt 20 0.0)
      (turn! rt 100 1.0)
      (mapv #(frame! rt %) (range 120 200 20))
      (let [before (level rt)
            _ (submit! rt 200 {:op :knob/link :knob-id "k" :link (link (assoc fast :accelerate {:beats 1/2}))})
            at-edit (level rt)]
        (let [rows (mapv #(frame! rt %) (range 220 800 20))
              xs (list* before at-edit (map #(nth % 2) rows))
              steps (map - (rest xs) xs)
              arrive (count (take-while #(< % 1.0) xs))]
          (is (< 0.75 at-edit 0.85) (str at-edit))
          (is (every? #(<= % 1.0) xs))
          (is (= 1.0 (last xs)))
          (is (apply > (take 3 (drop (- arrive 3) steps))) "the last steps before the end shrink: it decelerates")
          (is (< (apply max (map #(Math/abs %) (second-differences (map (fn [x] [nil nil x]) xs)))) 0.1)
              "no dead stop, which would drop 0.16 in one frame")))
      (finally (show/stop! rt)))))

(deftest acceleration-alone-is-refused
  (let [rt (runtime)]
    (try
      (let [reply (show/submit! rt :command {:source studio :op :knob/create :knob-id "k" :name "K"
                                             :links [(link {:accelerate {:beats 1/2}})]})]
        (show/tick! rt 0)
        (let [ack (deref reply 5000 ::missing)]
          (is (= :rejected (:status ack)))
          (is (re-find #"needs an attack or release" (str (:message ack))))))
      (finally (show/stop! rt)))))
