(ns tolglow.rig.translate-test
  "Deterministic cross-rig translation (#883). Shows built on the reference
  rigs and on scaled copies of them are translated and checked against the
  acceptance list: identity on the same rig, rig-box geometry, explicit
  targets that launch on the target, no source identifiers, stable digests."
  (:require [afterglow.render.frame :as render]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.integrations.live-runs :as live-runs]
            [tolglow.persistence :as persistence]
            [tolglow.automation.prediction :as prediction]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]
            [tolglow.rig.translate :as translate]
            [tolglow.show :as show]
            [tolglow.spatial :as spatial]
            [tolglow.spatial.cues :as spatial-cues]
            [tolglow.transport-pause-test :as pause]))

(defn- scale-rig
  "rig with every position and pixel layout point multiplied by k per axis."
  [rig [kx ky kz]]
  (let [scale (fn [[x y z]] [(* kx x) (* ky y) (* kz z)])]
    (cond-> (update rig :fixtures (fn [fs] (mapv #(cond-> % (:position %) (update :position scale)) fs)))
      (:pixel-layouts rig) (update :pixel-layouts (fn [ls] (mapv #(update % :points (partial mapv scale)) ls))))))

(def wave
  "A dimmer wave across the front pars: one cycle per :wavelength metres of x,
  centred on :centre."
  {:id :wave :version 1
   :params {:wavelength {:type :number :default 6.0 :bounds [0.5 20.0] :unit :m}
            :centre {:type :vector :size 3 :default [0.0 3.6 1.5] :bounds [-10.0 10.0]
                     :semantic/type :position :unit :m}
            :level {:type :number :default 0.8 :bounds [0.0 1.0]}}
   ;; The centre is a world point the effect carries for XR1; the wave reads x.
   :outputs {:dimmer {:op :multiply
                      :args [{:op :param :key :level}
                             {:op :add :args [0.5 {:op :multiply
                                                   :args [0.5 {:op :sin
                                                               :args [{:op :multiply
                                                                       :args [6.283185307179586
                                                                              {:op :divide
                                                                               :args [{:op :position :axis :x}
                                                                                      {:op :param :key :wavelength}]}]}]}]}]}]}}})

(defn- show-on
  "A reference show with the wave effect, a role cue, a cue on two named pars
  and a cue whose effect targets every other front par."
  [model]
  (-> model
      (update :registry registry/publish :effects wave)
      (update :registry registry/publish :effects
              {:id :odd-pars :version 1 :targets [:front-par-1 :front-par-3]
               :outputs {:dimmer 1.0 :color [1.0 0.0 0.0]}})
      (update :registry registry/publish :cues {:id :wave :effect-id :wave :selector (roles/selector :front.wash)})
      (update :registry registry/publish :cues {:id :pair :effect-id :wave
                                                :selector {:fixture-ids [:front-par-2 :front-par-3]}
                                                :params {:centre [1.0 3.6 1.5] :wavelength 4.0}})
      (update :registry registry/publish :cues {:id :odd :effect-id :odd-pars})))

(def source (delay (show-on (reference/model :pars-strip))))

(defn- tokens [x] (set (tree-seq coll? seq (edn/read-string (pr-str x)))))

(deftest same-rig-is-the-identity
  (let [{:keys [model record]} (translate/translate @source @source)]
    (is (:same-rig? record))
    (is (= (select-keys (:registry @source) [:effects :cues])
           (select-keys (:registry model) [:effects :cues])))
    (is (not= (:show-id @source) (:show-id model)))
    (is (= {} (:instances model)))
    (is (some #(= :XR16 (:rule %)) (:decisions record)))))

(deftest same-rig-output-is-byte-identical
  (let [{:keys [model]} (translate/translate @source @source)
        render (fn [m cue-id beat]
                 (let [cue (get-in m [:registry :cues cue-id])
                       frame (prediction/frame m (render/compile-patch (get-in m [:rig :fixtures]))
                                               [(assoc (select-keys cue [:id :effect-id]) :prediction-launch {:params {}})]
                                               beat)]
                   (update-vals (:universes frame) vec)))]
    (doseq [cue-id (sort (keys (get-in @source [:registry :cues]))) beat [0.0 0.25 1.5]]
      (is (= (render @source cue-id beat) (render model cue-id beat)) [cue-id beat]))
    (is (some #(not (zero? %)) (mapcat val (render model :odd 0.0))) "something is lit")))

(deftest repatching-addresses-is-still-the-same-rig
  (let [repatched (update-in @source [:rig :fixtures]
                             (fn [fs] (mapv #(cond-> % (:address %) (update :address inc)) fs)))]
    (is (= (translate/fingerprint (:rig @source)) (translate/fingerprint (:rig repatched))))
    (is (:same-rig? (:record (translate/translate @source repatched))))))

(def doubled (delay (update (reference/model :pars-strip) :rig scale-rig [2.0 1.0 2.0])))

(deftest scaled-geometry-keeps-rig-box-coordinates
  (let [{:keys [model record]} (translate/translate @source @doubled)
        effect (get-in model [:registry :effects :wave])
        pair (get-in model [:registry :cues :pair])]
    (is (not (:same-rig? record)))
    (testing "a metre length scales by the extent ratio, a point keeps its rig-box place"
      (is (= 12.0 (get-in effect [:params :wavelength :default])))
      (is (= [0.0 3.6 3.0] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0)
                                 (get-in effect [:params :centre :default]))))
      (is (= 8.0 (get-in pair [:params :wavelength])))
      (is (= [2.0 3.6 3.0] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0) (get-in pair [:params :centre])))))
    (testing "bounds widen to hold the translated range"
      (is (<= 12.0 (second (get-in effect [:params :wavelength :bounds])))))
    (testing "one cycle across the source group is one cycle across the target group (per-head phase)"
      (let [phase (fn [m] (let [e (get-in m [:registry :effects :wave])
                                wl (get-in e [:params :wavelength :default])
                                cx (first (get-in e [:params :centre :default]))]
                            (mapv (fn [id] (let [x (first (:position (some #(when (= id (:id %)) %) (get-in m [:rig :fixtures]))))]
                                             (/ (Math/round (* 1e6 (/ (- x cx) wl))) 1e6)))
                                  (roles/members (:rig m) :front.wash))))]
        (is (= (phase @source) (phase model))))
      (testing "and the captured front-par bytes are the same on both rigs"
        (let [render (fn [m] (let [cue (get-in m [:registry :cues :wave])
                                   frame (prediction/frame m (render/compile-patch (get-in m [:rig :fixtures]))
                                                           [(assoc (select-keys cue [:id :effect-id]) :prediction-launch {:params {}})]
                                                           0.0)]
                               (update-vals (:universes frame) vec)))]
          (is (some #(not (zero? %)) (mapcat val (render @source))) "the wave lights something")
          (is (= (render @source) (render model))))))
    (testing "the translated show validates"
      (is (= {} (translate/definition-errors model)))
      (is (some? (persistence/validate-model model))))))

(deftest explicit-targets-follow-the-assignment
  (let [{:keys [model record]} (translate/translate @source :pars)
        odd (get-in model [:registry :effects :odd-pars])
        pair (get-in model [:registry :cues :pair])]
    (testing "same front role, same count: an identity-like assignment"
      (is (= [:front-par-1 :front-par-3] (:targets odd)))
      (is (= {:fixture-ids [:front-par-2 :front-par-3]} (:selector pair))))
    (testing "back.wash 4 -> 2 and the 48-pixel strip with no role on :pars: unfollowed heads are counted"
      (is (= (+ 48 2) (:unfollowed-source-heads record))))
    (testing "every translated target exists on the target rig"
      (let [ids (set (map :id (get-in model [:rig :fixtures])))]
        (is (every? ids (:targets odd)))
        (is (every? ids (get-in pair [:selector :fixture-ids])))))))

(deftest a-bigger-role-fills-from-the-nearest-source-head
  (let [source (show-on (reference/model :pars))
        target (update (reference/model :pars-strip) :rig
                       roles/assign {:front.wash [:front-par-1 :front-par-2 :front-par-3 :front-par-4]
                                     :back.wash [:back-par-1 :back-par-2 :back-par-3 :back-par-4]
                                     :back.pixel [:strip]})
        back (-> source
                 (update :registry registry/publish :effects {:id :back-one :version 1 :targets [:back-par-1]
                                                             :outputs {:dimmer 1.0}})
                 (update :registry registry/publish :cues {:id :back-one :effect-id :back-one}))
        {:keys [model]} (translate/translate back target)]
    (is (= [:back-par-1 :back-par-2] (get-in model [:registry :effects :back-one :targets])))))

(deftest translated-shows-launch-without-incapable-targets
  (let [{:keys [model]} (translate/translate @source @doubled)
        patch (render/compile-patch (get-in model [:rig :fixtures]))]
    (doseq [cue-id [:wave :pair :odd]]
      (testing (name cue-id)
        (let [cue (get-in model [:registry :cues cue-id])
              frame (prediction/frame model patch [(assoc (select-keys cue [:id :effect-id]) :prediction-launch {:params {}})]
                                      0.0 nil)]
          (is (not (::prediction/failed? frame)) (pr-str (select-keys frame [::prediction/failed? ::prediction/reason]))))))))

(deftest no-source-identifiers-or-positions-remain
  (let [{:keys [model record]} (translate/translate @source @doubled)
        source-ids (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?))
                         (get-in @source [:rig :fixtures]))
        target-ids (into #{} (comp (mapcat (juxt :id :fixture-id :pixel-layout-id)) (remove nil?))
                         (get-in model [:rig :fixtures]))
        source-positions (set (keep :position (get-in @source [:rig :fixtures])))
        definitions (select-keys (:registry model) [:effects :cues :versions])]
    (testing "IDs are shared with the target rig here, so only positions are a leak"
      (is (= source-ids target-ids)))
    (is (not-any? (tokens definitions) source-positions))
    ;; The record names heads on purpose: each role decision keeps its
    ;; assignment so review and staleness (#887) can read it. Positions stay
    ;; out; a decision keeps only the digest of what it read.
    (is (not-any? (tokens record) source-positions))))

(deftest translating-twice-gives-the-same-digest
  (let [a (translate/translate @source @doubled)
        b (translate/translate @source @doubled)]
    (is (= (get-in a [:record :digest]) (get-in b [:record :digest])))
    (is (= (:model a) (:model b)))
    (is (not= (get-in a [:record :digest]) (get-in (translate/translate @source :pars) [:record :digest])))))

;; Slice 2: synchronized arrivals and run records ------------------------------------

(defn- with-motor-rates [model pan tilt]
  (update-in model [:rig :fixtures]
             (fn [fs] (mapv #(if (and (get-in % [:channels :pan]) (get-in % [:channels :tilt]))
                               (assoc-in % [:calibration :motor-rate-deg-per-sec] {:pan pan :tilt tilt})
                               %)
                            fs))))

(defn- movers [model] (roles/members (:rig model) :back.beam))

(defn- sweep-show
  "movers-pars with a synchronized two-point sweep across the movers."
  [model]
  (let [path (aim-paths/definition model {:id :sweep :points [[-2.0 0.0 1.0] [2.0 0.0 1.0]]
                                          :targets (movers model) :sync-arrival? true
                                          :duration {:beats 3}})]
    (-> model
        (update :registry registry/publish :effects path)
        (update :registry registry/publish :cues {:id :sweep :effect-id :sweep}))))

(deftest a-synchronized-arrival-is-solved-again-on-the-target
  (let [source (sweep-show (with-motor-rates (reference/model :movers-pars) 180 120))
        target (-> (reference/model :movers-pars) (update :rig scale-rig [1.5 1.0 1.5]) (with-motor-rates 60 40))
        {:keys [model record]} (translate/translate source target)
        effect (get-in model [:registry :effects :sweep])
        launch {:op :cue/launch :cue-id :sweep}
        at-bpm (fn [bpm] (assoc-in model [:transport :bpm] bpm))]
    (is (= :synchronized-aim-path (get-in effect [:editor :type])))
    (is (= (get-in source [:registry :effects :sweep :version]) (:version effect)) "cue pins keep resolving")
    (testing "the path's points keep their rig-box place"
      (is (= [[-3.0 0.0 1.5] [3.0 0.0 1.5]]
             (mapv (fn [p] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0) p)) (get-in effect [:editor :points])))))
    (testing "solved against the target heads: their fingerprints, slower rates, longer travel"
      (is (= (set (map name (movers model))) (set (map name (keys (get-in effect [:editor :rig-fingerprint]))))))
      (is (< (get-in source [:registry :effects :sweep :editor :minimum-travel-ms])
             (get-in effect [:editor :minimum-travel-ms]))))
    (testing "launches at 70 and 180 BPM are admitted; the faster one stretches instead of clamping"
      (doseq [bpm [70 180]]
        (is (nil? (aim-paths/launch-problem (at-bpm bpm) launch nil)) (str bpm " BPM")))
      (let [slow (aim-paths/launch-stretch (at-bpm 70) launch)
            fast (aim-paths/launch-stretch (at-bpm 180) launch)
            travel (get-in effect [:editor :minimum-travel-ms])]
        (is (or (nil? slow) (>= (:duration-ms slow) travel)))
        (is (some? fast))
        (is (= travel (:duration-ms fast)) "the move lasts its full travel time")
        (is (pos? (:stretched-by-ms fast)))))
    (is (some #(and (= :XR13 (:rule %)) (= :resolved (:resolution %))) (:decisions record)))))

(def run-record
  {:record-id "r" :serial 2 :take-order {1 "r.1" 2 "r.2"}
   :takes {"r.1" {:take-id "r.1" :cue-id :pair :start-beat 4 :release-beat 8 :end-beat 17/2
                  :launch {:mode :persistent :targets [:front-par-2] :params {:wavelength 4.0}}
                  :params {:wavelength 4.0}
                  :moves [{:beat 6 :param :centre :value [1.0 3.6 1.5]} {:beat 13/2 :param :level :value 0.5}]
                  :effect-id :wave :effect-version 1}
           "r.2" {:take-id "r.2" :cue-id :gone :start-beat 9 :release-beat 10 :end-beat 10
                  :launch {} :params {} :moves [] :effect-id :gone}}})

(deftest run-record-events-fall-on-the-same-beats
  (let [{translated :run-record :keys [decisions lost]} (translate/translate-run-record @source @doubled run-record)
        take (get-in translated [:takes "r.1"])
        beats (fn [t] [(:start-beat t) (:release-beat t) (:end-beat t) (mapv :beat (:moves t))])]
    (is (= (beats (get-in run-record [:takes "r.1"])) (beats take)))
    (is (= [:front-par-2] (get-in take [:launch :targets])) "same role and count: the same head")
    (is (= 8.0 (get-in take [:launch :params :wavelength])))
    (is (= 8.0 (get-in take [:params :wavelength])))
    (is (= [2.0 3.6 3.0] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0) (get-in take [:moves 0 :value]))))
    (is (= 0.5 (get-in take [:moves 1 :value])) "a level is not geometry")
    (testing "a take of a cue the show does not have is removed and listed"
      (is (nil? (get-in translated [:takes "r.2"])))
      (is (= {1 "r.1"} (:take-order translated)))
      (is (= [{:kind :take :id "r.2" :cue-id :gone :reason :cue-lost}] lost)))
    (is (= 1 (count decisions)))
    (testing "the translated take's replay launch renders on the target"
      (let [launch (live-runs/replay-launch take)
            frame (prediction/frame (:model (translate/translate @source @doubled))
                                    (render/compile-patch (get-in @doubled [:rig :fixtures]))
                                    [{:id :pair :effect-id :wave :prediction-launch launch}] 0.0)]
        (is (not (::prediction/failed? frame)))))))

(def swell
  "A beat-clock attack on the front pars, so a stop has something to hold."
  {:id :swell :version 1 :params {:level {:type :number :default 1.0 :bounds [0.0 1.0]}}
   :envelope {:attack {:beats 8}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- capture-runtime
  "A real show owner on model whose sink keeps the first front par's dimmer byte."
  [model]
  (let [dmx (atom nil)
        model (assoc model :transport {:playing? true :beat 0.0 :bpm 120.0})
        sink {:send! (fn [universes _] (reset! dmx (bit-and 255 (first (get universes 1)))))}]
    (assoc (show/create-runtime {:model model :sink sink :workspace-options nil}) ::dmx dmx)))

(deftest a-translated-recording-holds-on-transport-stop
  (let [source (-> @source
                   (update :registry registry/publish :effects swell)
                   (update :registry registry/publish :cues {:id :swell :effect-id :swell
                                                             :selector (roles/selector :front.wash)}))
        record {:record-id "s" :serial 1 :take-order {1 "s.1"}
                :takes {"s.1" {:take-id "s.1" :cue-id :swell :start-beat 0 :release-beat nil :end-beat nil
                               :launch {:mode :persistent} :params {:level 1.0} :moves [] :effect-id :swell}}}
        {:keys [model]} (translate/translate source @doubled)
        take (get-in (translate/translate-run-record source @doubled record) [:run-record :takes "s.1"])
        launch (live-runs/replay-launch take)
        setup! (fn [rt] (show/tick! rt 0)
                 (let [reply (show/submit! rt :command {:op :cue/launch :cue-id :swell :launch launch})]
                   (show/tick! rt 0)
                   (is (= :accepted (:status (deref reply 1000 ::missing))))))
        scenario {:setup! setup! :sample #(deref (::dmx %))}
        frames (pause/run-scenario (capture-runtime model) scenario)
        twin (pause/run-continuous (capture-runtime model) scenario)]
    (let [at (fn [t] (some (fn [[ft v]] (when (= ft t) v)) frames))]
      (is (< 0 (at 1000) (at 2000) (second (last twin))) "the swell is still rising when the stop comes"))
    (is (= :frozen (pause/classify frames)))
    (is (pause/resumes-exactly? frames twin))))

;; Volumes and literal aim points ------------------------------------------------------

(defn- setup-command
  "Apply one show command to model, as showcase setup does."
  [model payload now]
  (spatial/apply-command
   model (merge {:command-id (str "translate-test/" (:revision model)) :show-id (:show-id model)
                 :epoch (:epoch model) :source {:adapter :test :session-id "setup"} :time-ms now}
                payload)))

(deftest a-volume-moves-as-geometry
  (let [spawned (:model (spatial-cues/spawn @source {:op :spawn :id :orb :page-id :main :cell [2 1]
                                                     :volume {:shape :sphere :position [0.0 2.4 0.0] :radius 1.0
                                                              :selection #{:position}
                                                              :falloff {:inner-m 0.5 :outer-m 1.0 :curve :linear}}
                                                     :paint {:red 1.0}}
                                            0 setup-command))
        {:keys [model record]} (translate/translate spawned @doubled)
        volume (get-in model [:registry :effects :orb :spatial-volume :volume])
        round3 (fn [v] (if (number? v) (/ (Math/round (* 1000.0 (double v))) 1000.0) (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0) v)))
        uniform 2.0]
    (is (some? (get-in spawned [:registry :effects :orb])))
    (testing "centre keeps its rig-box place; radius and falloff scale uniformly"
      (is (= [0.0 2.4 0.0] (round3 (:position volume))))
      (is (= uniform (round3 (:radius volume))))
      (is (= [1.0 2.0] (mapv round3 [(get-in volume [:falloff :inner-m]) (get-in volume [:falloff :outer-m])]))))
    (testing "the volume's own parameters follow"
      (is (= uniform (round3 (get-in model [:registry :effects :orb :params :radius :default])))))
    (is (nil? (get-in model [:variables :spatial :members])) "membership is recomputed on the target")
    (is (some #(and (= :XR5 (:rule %)) (= :volume-geometry (:reason %))) (:decisions record)))
    (is (= {} (translate/definition-errors model)))))

(deftest a-literal-aim-point-keeps-its-rig-box-place
  (let [source (-> (reference/model :movers-pars)
                   (update :registry registry/publish :effects
                           {:id :point :version 1 :targets (movers (reference/model :movers-pars))
                            :outputs {:aim {:op :vec3 :args [2.0 0.0 1.5]}}})
                   (update :registry registry/publish :cues {:id :point :effect-id :point}))
        target (update (reference/model :movers-pars) :rig scale-rig [2.0 1.0 2.0])
        {:keys [model record]} (translate/translate source target)]
    (is (= [4.0 0.0 3.0] (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0)
                               (get-in model [:registry :effects :point :outputs :aim :args]))))
    (is (not-any? #(= :computed-aim-point (:reason %)) (:decisions record)))))
