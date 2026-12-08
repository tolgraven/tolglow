(ns tolglow.demo-test
  "The built-in show's fog (#1531): a DMX fog machine, a Fog cue, and a room
  that opens hazed and stays hazed through the fog channel."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.demo :as demo]
            [tolglow.show :as show]))

(defn- air [rt] (get-in (show/snapshot rt) [:output :atmosphere]))

(defn- control [rt] (get-in (show/snapshot rt) [:output :fog-control]))

(defn- advance!
  "Tick the show clock from `from` to `to` ms in 50 ms frames. Return the mixed
  density of each frame, the frames in which the fog machine flowed, and the
  times in ms at which it started to."
  [rt from to]
  (dissoc (reduce (fn [seen t]
                    (show/tick! rt t)
                    (let [a (air rt)
                          flowing? (pos? (get-in a [:sources 0 :flow-m3-s] 0))]
                      (-> seen
                          (update :density conj (:mixed-density a))
                          (assoc :flowing? flowing?)
                          (cond-> flowing? (update :flowing inc)
                                  (and flowing? (not (:flowing? seen))) (update :bursts conj t)))))
                  {:density [] :flowing 0 :bursts [] :flowing? false} (range from to 50))
          :flowing?))

(deftest the-rig-has-one-profiled-fog-machine-on-its-own-channel
  (let [{:keys [rig registry pages]} (demo/built-in)
        heads (remove :fogger (:fixtures rig))
        [machine & more] (filter :fogger (:fixtures rig))]
    (is (= 8 (count heads)))
    (is (nil? more))
    (is (= {:id demo/fog-machine-id :universe 1 :address 97 :channels {:fog 1}}
           (select-keys machine [:id :universe :address :channels])))
    (testing "its channel follows the heads' footprints without overlapping them"
      (is (= 96 (apply max (map #(+ (:address %) 11) heads)))))
    (testing "only the Fog cue drives it"
      (is (= [:fog] (keep (fn [[id effect]] (when (contains? (:outputs effect) :fog) id)) (:effects registry))))
      (is (= [demo/fog-machine-id] (get-in registry [:effects :fog :targets])))
      (is (= :fog (get-in pages [:main :cells [4 1]])) "the first free cell after the twelve looks"))))

(deftest the-built-in-show-opens-hazed-and-holds-the-haze-through-fog-dmx
  (let [rt (show/create-runtime {})]
    (try
      (show/tick! rt 0)
      (is (= demo/standing-haze (:mixed-density (air rt))))
      (is (= :rendered-dmx (:basis (air rt))))
      (let [{:keys [density flowing bursts]} (advance! rt 50 (* 6 60000))]
        (testing "six minutes is two clearance half-lives: unattended haze would fall to a quarter"
          (is (< 0.13 (apply min density)) "the hold's band starts at 0.14")
          (is (> 0.215 (apply max density)) "and ends at 0.20"))
        (testing "the fog machine's DMX channel did that, in short automatic bursts"
          (is (= (* 10 (count bursts)) flowing) "each burst is half a second")
          (is (<= 6 (count bursts) 9) "a few bursts at the bottom of the band, not one on every dip")
          (is (every? #(or (< % 7000) (> % 100000)) (map - (rest bursts) bursts))
              "bursts come in short trains about two minutes apart")
          (is (> (first bursts) 45000) "the room opens inside the band: nothing is pumped for the first 45 s")
          (is (:enabled? (control rt)))
          (is (contains? (:pumps (control rt)) demo/fog-machine-id))))
      (finally (show/stop! rt)))))

(deftest the-fog-cue-fills-the-room-and-wins-over-the-automatic-hold
  (let [rt (show/create-runtime {})]
    (try
      (show/tick! rt 0)
      (let [reply (show/submit! rt {:op :cue/launch :cue-id :fog})]
        (show/tick! rt 50)
        (is (= :accepted (:status @reply)))
        (let [{:keys [density flowing]} (advance! rt 100 6100)]
          (is (= 120 flowing) "the machine ran for all six seconds")
          (is (= :manual (get-in (control rt) [:pumps demo/fog-machine-id :mode])))
          (is (= 35.0 (get-in (air rt) [:sources 0 :flow-m3-s])))
          (testing "about 210 m3 went in; what has mixed already shows in the room"
            (is (< 200.0 (get-in (air rt) [:sources 0 :emitted-m3]) 220.0))
            (is (> (peek density) (+ demo/standing-haze 0.05)))))
        (is (= :accepted (:status (let [r (show/submit! rt {:op :instance/remove :instance-id (:instance-id @reply)})]
                                    (show/tick! rt 6150) @r))))
        (let [{:keys [density flowing]} (advance! rt 6200 96200)]
          (testing "the cloud mixes in over the next seconds: the room peaks well above its standing haze"
            (is (> (apply max density) (+ demo/standing-haze 0.2))))
          (testing "the excess clears with the venue half-life, and the automatic hold stays off above its band"
            (is (< (peek density) (apply max density)))
            (is (zero? flowing)))))
      (finally (show/stop! rt)))))

(deftest a-physical-output-claims-no-haze-and-sends-no-fog-unasked
  (let [sent (atom []) wall (atom 0)
        rt (show/create-runtime {:sink {:send! (fn [packets _] (swap! sent conj (update-vals packets vec)))}
                                 :physical-now-ms #(deref wall)})]
    (try
      (doseq [t (range 0 40000 50)] (reset! wall t) (show/tick! rt t))
      (testing "the hold is set up for the operator to arm, and is not armed"
        (is (false? (get-in @(:state rt) [:model :settings :fog-control :enabled?])))
        (is (= [demo/fog-machine-id] (get-in @(:state rt) [:model :settings :fog-control :fog-fixture-ids]))))
      (testing "the venue estimate starts from clear air: nobody measured this room"
        (is (zero? (:mixed-density (air rt)))))
      (testing "forty seconds of frames went out and the fog channel stayed off in every one"
        (is (< 100 (count @sent)))
        (is (every? #(zero? (bit-and 255 (nth (get % 1) 96))) @sent)))
      (finally (show/stop! rt)))))

(deftest auto-never-picks-the-fog-cue
  (is (false? (get-in (demo/built-in) [:registry :cues :fog :auto?])))
  (is (not (contains? (get-in (demo/built-in) [:registry :effects :fog :params :level]) :random))
      "Vary is not offered the fog level"))

(deftest the-plain-model-has-no-fog-machine-and-models-no-venue-fog
  (is (not-any? :fogger (get-in (demo/model) [:rig :fixtures])))
  (is (not (contains? (get-in (demo/model) [:registry :cues]) :fog)))
  (let [rt (show/create-runtime {:model (demo/model)})]
    (try
      (show/tick! rt 0) (show/tick! rt 50)
      (is (nil? (air rt)))
      (is (nil? (control rt)))
      (finally (show/stop! rt)))))

(deftest the-fog-machine-alone-is-a-clear-unattended-room
  (let [rt (show/create-runtime {:model (demo/with-fog-machine (demo/model))})]
    (try
      (advance! rt 0 20000)
      (is (zero? (:mixed-density (air rt))))
      (is (not (:enabled? (control rt))))
      (finally (show/stop! rt)))))
