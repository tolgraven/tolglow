(ns tolglow.rig.signal-plan-test
  "The signal plan of a translation (#886): one decision per live signal with
  its ladder step and alternatives, against an asserted or derived target
  inventory; cue-launching signals wait for the operator; the plan survives
  choose, stale and refresh in the tolglow-xrig/1 record."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.audio.stem-routes :as stem-routes]
            [tolglow.json-schema :as schema]
            [tolglow.rig.signal-plan :as signal-plan]
            [tolglow.rig.translate-test :as tt]
            [tolglow.rig.xrig :as xrig]))

(def ^:private xrig-schema (delay (schema/load-schema "schemas/xrig-1.schema.json")))

(defn- errors [record]
  (schema/errors @xrig-schema @xrig-schema (json/read-str (json/write-str record)) []))

(defn- cue-param
  "A numeric parameter of a cue in the translate test show."
  [model]
  (first (for [[cue-id cue] (sort-by (comp str key) (get-in model [:registry :cues]))
               :let [effect (get-in model [:registry :effects (:effect-id cue)])
                     [param _] (first (filter (fn [[_ s]] (#{:number} (:type s))) (sort-by (comp str key) (:params effect))))]
               :when param]
           [cue-id param])))

(defn- source
  "The translate test show driven by a bass stem level, a kick stem onset
  gate, a MIDI fader, and kick stem onsets that launch a cue."
  []
  (let [model @tt/source
        [cue-id param] (cue-param model)
        spec (-> nil
                 (stem-routes/with-level-route :bass cue-id param {})
                 (stem-routes/with-level-route :kick cue-id param {:feature :onset})
                 (assoc-in [:sources "midi/fader-1"] {:kind :midi :range [0 127]})
                 (assoc-in [:destinations :fader] {:cue-id cue-id :param param :range [0.0 1.0]})
                 (update :routes conj {:id :fader-route :source "midi/fader-1" :destination :fader}))]
    (-> model
        (assoc-in [:routing :spec] spec)
        (assoc-in [:event-subscribers :subscribers]
                  [(stem-routes/onset-subscriber :kick cue-id)
                   {:id :energy-dim :match {:type :audio/energy} :actions [{:op :master/set :value 0.5}]}]))))

(defn- signal-decisions [record]
  (into {} (for [d (get record "decisions") :when (= "signal" (get d "kind"))] [(second (get d "subject")) d])))

(defn- candidates [d] (mapv #(get % "id") (get d "candidates")))

(deftest every-signal-is-one-decision-with-its-step-and-alternatives
  (let [s (source)
        record (xrig/record s :movers-pars {:signals ["audio/rms" "audio/low-rms" "audio/kick-rms"
                                                      "audio/energy" "audio/mid-rms"]})
        ds (signal-decisions record)]
    (is (empty? (errors record)))
    (is (= #{"stem/bass/level" "stem/kick/onset" "stem/kick" "midi/fader-1" "audio/energy"} (set (keys ds))))
    (is (= (count ds) (count (set (map #(get % "id") (vals ds))))) "one decision per signal")
    (testing "a mix feature the venue has is rebound"
      (is (= "deterministic" (get-in ds ["audio/energy" "class"])))
      (is (= "rebind:audio/energy" (get-in ds ["audio/energy" "chosen"]))))
    (testing "a stem level becomes the mix band of the same meaning, stand-in and base kept"
      (let [d (ds "stem/bass/level")]
        (is (= ["judgement" "XJ10" "substitute"] [(get d "class") (get d "rule") (get-in d ["detail" "ladder"])]))
        (is (= "substitute:audio/low-rms" (get d "chosen")))
        (is (= ["substitute:audio/low-rms" "stand-in:gated:audio/energy" "stand-in" "base"] (candidates d)))))
    (testing "a signal that launches cues waits for the operator and holds by default"
      (let [d (ds "stem/kick")]
        (is (= ["operator" "XO3" "blocked" "hold"] [(get d "class") (get d "rule") (get d "resolution") (get d "chosen")]))
        (is (= ["hold" "substitute:audio/kick" "stand-in:gated:audio/energy" "stand-in"] (candidates d))
            "mix kick events for the onset subscriber; no port in an event's candidates")
        (is (get-in d ["detail" "triggers_cues"]))))
    (testing "the same stem's onset port, routed to a parameter, gets its own port substitute"
      (is (= "substitute:audio/kick-rms" (get-in ds ["stem/kick/onset" "chosen"])))
      (is (not-any? #{"substitute:audio/kick"} (candidates (ds "stem/kick/onset")))))
    (testing "a controller with no other control of its kind gets a gated stand-in"
      (let [d (ds "midi/fader-1")]
        (is (= "stand-in:gated:audio/energy" (get d "chosen")))
        (is (= [{"signal" "midi/fader-1" "decision" "d-signal-midi.fader-1" "gate" "audio/energy"}]
               (get-in record ["report" "stand_ins"])))))
    (is (= (set (keys ds)) (set (map #(get % "signal") (get record "signals")))))
    (is (= {"asserted" true} (select-keys (get-in record ["target" "inventory"]) ["asserted"])))))

(deftest a-silent-venue-gets-stand-ins-and-no-substitutes
  (let [ds (signal-decisions (xrig/record (source) :movers-pars))]
    (is (= "stand-in" (get-in ds ["stem/bass/level" "chosen"])))
    (is (= ["stand-in" "base"] (candidates (ds "stem/bass/level"))))
    (is (= ["hold" "stand-in"] (candidates (ds "stem/kick"))))
    (is (= "stand-in" (get-in ds ["audio/energy" "chosen"])) "no mix: the energy event is missing too")))

(deftest a-second-control-of-the-same-kind-is-a-substitute
  (let [ds (signal-decisions (xrig/record (source) :movers-pars {:signals {"midi/fader-2" :midi "osc/x" :control}}))]
    (is (= "substitute:midi/fader-2" (get-in ds ["midi/fader-1" "chosen"])))
    (is (= ["substitute:midi/fader-2" "stand-in" "base"] (candidates (ds "midi/fader-1"))))))

(deftest the-inventory-comes-from-a-target-show-when-not-asserted
  (let [target (assoc-in @tt/source [:routing :ports "audio/low-rms"] {:kind :audio})
        inv (signal-plan/inventory target nil)]
    (is (= {:asserted? false :signals {"audio/low-rms" :audio}} inv))
    (is (= {:asserted? false :signals {}} (signal-plan/inventory :movers-pars nil)))))

(deftest choices-the-operator-makes-survive-and-only-their-decision-goes-stale
  (let [s (source)
        inventory ["audio/low-rms" "audio/kick-rms" "audio/energy"]
        record (xrig/record s :movers-pars {:signals inventory})
        id "d-signal-stem.kick"
        chosen (xrig/choose record id "substitute:audio/kick" "2026-12-07T15:00:00Z")]
    (is (empty? (errors chosen)))
    (is (= "substitute" (some #(when (= id (get % "decision")) (get % "step")) (get chosen "signals")))
        "choose rebinds the plan entry at once")
    (is (= [] (xrig/stale record s :movers-pars)) "the asserted inventory is read back from the record")
    (is (= [] (xrig/stale chosen s :movers-pars)))
    (let [refreshed (xrig/refresh chosen s :movers-pars)
          d (get (signal-decisions refreshed) "stem/kick")]
      (is (= ["substitute:audio/kick" "human"] [(get d "chosen") (get d "by")]))
      (is (= "substitute" (some #(when (= id (get % "decision")) (get % "step")) (get refreshed "signals")))))
    (testing "the plan does not change the translated show"
      (is (= (get-in record ["result" "digest"]) (:digest (xrig/apply-record s :movers-pars chosen)))))
    (testing "the same inputs give the same bytes"
      (is (= record (xrig/record s :movers-pars {:signals inventory}))))))

(deftest a-list-inventory-knows-controller-kinds-and-rebind-checks-kind
  (let [ds (signal-decisions (xrig/record (source) :movers-pars {:signals ["midi/fader-2"]}))]
    (is (= "substitute:midi/fader-2" (get-in ds ["midi/fader-1" "chosen"]))))
  (let [ds (signal-decisions (xrig/record (source) :movers-pars {:signals {"midi/fader-1" :control}}))]
    (is (= "stand-in" (get-in ds ["midi/fader-1" "chosen"])) "same ID, other kind: not a rebind")))

(deftest decision-ids-never-collide
  (is (= "d-signal-stem.kick.onset" (signal-plan/decision-id "stem/kick/onset")))
  (is (= 3 (count (set (map signal-plan/decision-id ["stem/kick/onset" "stem.kick.onset" "stem kick onset"]))))))

(deftest sensor-status-events-are-not-signals-and-a-family-change-goes-stale
  (let [s (assoc-in (source) [:event-subscribers :subscribers]
                    [{:id :wave-on-gesture :match {:type :sensor/gesture :emitter-id :phone-a}
                      :actions [{:op :param/set :value 1}]}
                     {:id :blackout-on-dropout :match {:type :sensor/dropout} :actions [{:op :blackout/set :value true}]}])
        sensor-ids (fn [r] (filter #(str/starts-with? % "sensor/") (keys (signal-decisions r))))
        none (xrig/record s :movers-pars {:signals []})
        some-sensor (xrig/record s :movers-pars {:signals ["sensor/phone-a/tilt"]})]
    (is (= ["sensor/phone-a/gesture"] (sensor-ids none)))
    (is (= "stand-in" (get-in (signal-decisions none) ["sensor/phone-a/gesture" "chosen"])))
    (is (= "rebind:sensor/phone-a/gesture" (get-in (signal-decisions some-sensor) ["sensor/phone-a/gesture" "chosen"])))
    (is (not= (get-in (signal-decisions none) ["sensor/phone-a/gesture" "inputs"])
              (get-in (signal-decisions some-sensor) ["sensor/phone-a/gesture" "inputs"])))
    (testing "an unrelated venue signal leaves a controller decision's inputs alone"
      (is (= (get-in (signal-decisions none) ["midi/fader-1" "inputs"])
             (get-in (signal-decisions some-sensor) ["midi/fader-1" "inputs"]))))))
