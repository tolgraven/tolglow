(ns tolglow.integrations.live-devices-test
  "One Max for Live parameter device per effect on its run channel (#625).
  The device's slots read the same control projection as Studio's parameter
  rows; run clips carry a take's values as envelopes of those slots; Live
  automation playback and a performer's turns come back as commands with
  their origin, and Tolglow's own writes go to Live once without feeding
  back. A real show runtime plays against the simulated Set
  (tolglow.integrations.fake-live); no Live, Max or device is used."
  (:require [afterglow.control.model :as control]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.authoring.parameter-controls :as controls]
            [tolglow.integrations.fake-live :as fake]
            [tolglow.integrations.live-connection :as live]
            [tolglow.integrations.live-devices :as devices]
            [tolglow.integrations.live-runs :as runs]
            [tolglow.persistence :as persistence]
            [tolglow.show :as show]
            [tolglow.studio :as studio])
  (:import [java.io ByteArrayInputStream File]))

(def effect
  {:id :beam :version 1 :category :light
   :params {:level {:type :number :default 0.5 :bounds [0.0 1.0] :name "Level"}
            :period {:type :number :default 2.0 :bounds [0.5 32.0] :unit :beats}
            :steps {:type :integer :default 4 :bounds [1 16]}
            :mode {:type :enum :default :soft :values [:soft :hard :strobe]}
            :on {:type :boolean :default true}
            :tint {:type :color :default [1.0 0.5 0.0]}
            :aim {:type :vector :size 3 :default [0.0 0.0 1.0] :bounds [-1.0 1.0]}
            :band {:type :range :default [0.25 0.75] :bounds [0.0 1.0]}
            :fade {:type :gradient :default [{:position 0.0 :color [0.0 0.0 0.0]}]}
            :drift {:type :number :default 0.0}}
   :outputs {:dimmer {:op :param :key :level}}})

(def registry
  {:effects {:beam effect}
   :cues {:a {:id :a :effect-id :beam :version 1 :name "Beam"}}})

(defn- model-with [registry]
  (control/new-show {:show-id :devices :transport {:playing? true :beat 0.0 :bpm 120.0}
                     :registry registry
                     ;; A 16-bit dimmer: Studio shows five decimals for :level.
                     :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer [1 2]}}]}}))

(defn- slot-of [spec param component]
  (some #(when (and (= param (:param %)) (= component (:component %))) %) (:slots spec)))

(deftest the-device-reads-studios-control-projection
  (let [model (model-with registry)
        layout (devices/allocate nil (:keys (devices/slot-keys effect {} nil)))
        spec (devices/device-spec model :a layout nil)]
    (testing "a scalar slot has Studio's label, unit and decimals for this patch"
      (doseq [param [:level :period :steps]
              :let [schema (get-in effect [:params param])
                    annotated (cond-> schema (= :level param) (assoc :dmx-bits 16))
                    control (controls/control param annotated nil)
                    slot (slot-of spec param nil)]]
        (is (= (:label control) (:name slot)) param)
        (is (= (:unit control) (:unit slot)) param)
        (is (= (:places control) (:places slot)) param))
      (is (= 5 (:places (slot-of spec :level nil))) "16-bit dimmer: adjacent DMX codes stay distinguishable")
      (is (= {:type :float :min 0.5 :max 32.0 :unit "beats" :widget :rotary}
             (select-keys (slot-of spec :period nil) [:type :min :max :unit :widget])))
      (is (= {:type :int :min 1 :max 16 :steps 16} (select-keys (slot-of spec :steps nil) [:type :min :max :steps]))))
    (testing "choices and toggles are enumerations with Studio's labels"
      (is (= {:type :enum :choices ["soft" "hard" "strobe"] :widget :menu}
             (select-keys (slot-of spec :mode nil) [:type :choices :widget])))
      (is (= ["Off" "On"] (:choices (slot-of spec :on nil)))))
    (testing "compound values expose each component reversibly"
      (is (= ["tint hue" "tint saturation" "tint brightness"] (mapv #(:name (slot-of spec :tint %)) [0 1 2])))
      (is (= ["aim X" "aim Y" "aim Z"] (mapv #(:name (slot-of spec :aim %)) [0 1 2])))
      (is (= ["band low" "band high"] (mapv #(:name (slot-of spec :band %)) [0 1]))))
    (testing "unsupported parameters are listed, not dropped silently"
      (is (= #{{:param :fade :reason :gradient} {:param :drift :reason :unbounded}} (set (:unsupported spec)))))
    (testing "banks of eight follow Studio's parameter order"
      (is (= 1 (:devices spec)))
      (is (= [8 5] (mapv count (first (:banks spec))))))))

(deftest slots-stay-with-their-parameters-across-revisions
  (let [v1 (devices/allocate nil (:keys (devices/slot-keys effect {} nil)))
        level (get-in v1 [:slots [:level nil]])
        v2-effect (-> effect (update :params dissoc :period) (assoc-in [:params :gain] {:type :number :bounds [0.0 2.0]}))
        v2 (devices/allocate v1 (:keys (devices/slot-keys v2-effect {} nil)))
        v3 (devices/allocate v2 (:keys (devices/slot-keys effect {} nil)))
        model (model-with (assoc-in registry [:effects :beam] (assoc v2-effect :version 2)))
        spec (devices/device-spec model :a v2 nil)]
    (is (= level (get-in v2 [:slots [:level nil]]) (get-in v3 [:slots [:level nil]])) "recorded automation stays on its parameter")
    (is (= (:next v1) (get-in v2 [:slots [:gain nil]])) "a new parameter takes the next free slot")
    (is (= (get-in v1 [:slots [:period nil]]) (get-in v3 [:slots [:period nil]])) "a parameter re-added keeps its old slot")
    (is (:retired? (slot-of spec :period nil)) "a removed parameter's slot is shown as unused, not reused")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"256"
                          (devices/allocate nil (for [i (range 257)] [(keyword (str "p" i)) nil]))))))

(deftest native-values-round-trip-through-each-control-shape
  (let [schema #(get-in effect [:params %])
        round (fn [param current component value]
                (let [native (devices/native-value (schema param) value component nil)]
                  (devices/typed-value (schema param) current component native nil)))]
    (is (= 0.25 (round :level 0.5 nil 0.25)))
    (is (= 1.0 (devices/typed-value (schema :level) 0.5 nil 7.0 nil)) "clamped to the bounds")
    (is (= 12 (round :steps 4 nil 12)))
    (is (= :strobe (round :mode :soft nil :strobe)))
    (is (= 2 (devices/native-value (schema :mode) :strobe nil nil)))
    (is (= false (round :on true nil false)))
    (is (= [0.0 0.5 -0.25] (devices/typed-value (schema :aim) [0.0 0.0 -0.25] 1 0.5 nil)))
    (is (= [0.5 0.5] (devices/typed-value (schema :band) [0.25 0.5] 0 0.9 nil)) "range endpoints never cross")
    (testing "a colour round-trips through hue, saturation and brightness"
      (let [rgb [0.2 0.6 0.4]
            natives (mapv #(devices/native-value (schema :tint) rgb % nil) [0 1 2])
            back (devices/color-value (schema :tint) natives)]
        (is (every? true? (map #(< (Math/abs (- %1 %2)) 1e-9) rgb back)) (pr-str back))
        (is (= [0.0 0.0 0.0] (devices/color-value (schema :tint) [0.3 1.0 0.0])))))))

(deftest a-take-becomes-envelope-points-on-its-slots
  (let [model (model-with registry)
        layout (devices/allocate nil (:keys (devices/slot-keys effect {} nil)))
        spec (devices/device-spec model :a layout nil)
        take {:cue-id :a :params {:level 0.5}
              :moves [{:beat 3 :at 1 :param :level :value 0.75}
                      {:beat 4 :at 2 :param :aim :value [0.0 0.5 1.0]}
                      {:beat 9 :at 7 :param :level :value 0.1}]}
        envelopes (devices/take-envelopes model spec layout take 4 nil)
        by-slot (into {} (map (juxt :slot :points)) envelopes)]
    (is (= [[0 0.5] [1 0.75]] (by-slot (:slot (slot-of spec :level nil)))) "launch value at 0, moves at held offsets, none past the hold")
    (is (= [[0 0.5]] (by-slot (:slot (slot-of spec :aim 1)))) "a slot without a launch value starts at its first move")
    (is (= 3 (count (filter #(= :aim (:param (slot-of spec :aim (:component %)))) (map #(some (fn [s] (when (= (:slot s) (:slot %)) s)) (:slots spec)) envelopes)))))))

(deftest ownership-echo-and-holds
  (let [model (model-with registry)
        layout (devices/allocate nil (:keys (devices/slot-keys effect {} nil)))
        slot (get-in layout [:slots [:level nil]])
        record {:lanes {[:a 0] "r.1"} :open {"i1" "r.1"} :takes {"r.1" {:instance-id "i1" :cue-id :a :lane 0}}}
        model (assoc-in model [:instances "i1"] {:id "i1" :cue-id :a :params {:level 0.5}})
        ctx {:model model :record record :mirror {:tracks {[:lane :a 0] "track:1"}} :player {:playing {}}
             :envelope-fn (fn [] {:command-id "c"}) :catalog nil}
        state (assoc-in (devices/new-state) [:layouts :a] layout)
        value (fn [v automation serial] {:type :parameter-device-value :track-id "track:1" :slot slot :value v
                                         :automation-state automation :watch-session "w" :serial serial})
        step (fn [state events] (devices/ingest state ctx events))]
    (testing "automation playback and a performer's turn carry their origins"
      (let [{:keys [commands]} (step state [(value 0.75 1 1)])]
        (is (= [{:op :param/set :instance-id "i1" :param :level :value 0.75}]
               (mapv #(select-keys % [:op :instance-id :param :value]) commands)))
        (is (= :live-playback (get-in commands [0 :source :origin]))))
      (is (= :live-input (get-in (step state [(value 0.3 0 1)]) [:commands 0 :source :origin]))))
    (testing "one command per parameter: the last value wins, a repeated serial is dropped"
      (let [r (step state [(value 0.1 0 1) (value 0.2 0 2) (value 0.9 0 2)])]
        (is (= [0.2] (mapv :value (:commands r))))
        (is (= 1 (get-in r [:state :counts :repeat])))))
    (testing "a Tolglow write is mirrored once, its echo dropped, and Live automation held"
      (let [history {:history {"s1" {:command {:op :param/set :instance-id "i1" :param :level :value 0.25
                                               :source {:adapter :studio :origin nil}}
                                     :ack {:status :accepted}}
                               "s2" {:command {:op :param/set :instance-id "i1" :param :level :value 0.4
                                               :source {:adapter :live-device :origin :live-input}}
                                     :ack {:status :accepted}}}
                     :history-order ["s1" "s2"]}
            {:keys [state writes]} (devices/mirror-writes state (assoc-in ctx [:model :control] history))]
        (is (= [{:track-id "track:1" :cue-id :a :lane 0 :values [{:slot slot :device 0 :index slot :value 0.25 :seq 1}]}] writes)
            "only the Studio write; the value from Live is not written back")
        (is (empty? (:writes (devices/mirror-writes state (assoc-in ctx [:model :control] history)))) "each write is sent once")
        (let [r (step state [(value 0.25 2 1)])]
          (is (empty? (:commands r)) "Live's report of Tolglow's own value is an echo")
          (is (= 1 (get-in r [:state :counts :echo])))
          (let [held (step state [(value 0.8 1 2)])]
            (is (empty? (:commands held)) "automation is held while Tolglow owns the slot")
            (is (= 1 (get-in held [:state :counts :held]))))
          (let [resumed (step (:state (step (:state r) [(value 0.25 2 3)])) [(value 0.9 1 4)])]
            (is (= [0.9] (mapv :value (:commands resumed))) "re-enabled automation owns the slot again"))
          (let [restarted (step (:state r) [{:type :clip-started :track-id "track:1"} (value 0.6 1 5)])]
            (is (= [0.6] (mapv :value (:commands restarted))) "a run clip starting hands the slot back")))))
    (testing "values for an unknown track or slot, or with no running instance, are counted and dropped"
      (let [r (step state [(assoc (value 0.1 0 1) :track-id "track:9") (assoc (value 0.1 0 2) :slot 200)])]
        (is (empty? (:commands r)))
        (is (= {:unknown-track 1 :unknown-slot 1} (select-keys (get-in r [:state :counts]) [:unknown-track :unknown-slot]))))
      (is (= 1 (get-in (devices/ingest state (assoc ctx :record {}) [(value 0.1 0 1)]) [:state :counts :no-instance]))))))

;; Review of #769: fixtures shared by the regressions below.
(defn- owned [& {:keys [effect-def instance-def player record] :or {effect-def effect}}]
  (let [model (model-with (assoc-in registry [:effects :beam] effect-def))
        layout (devices/allocate nil (:keys (devices/slot-keys effect {} nil)))
        model (assoc-in model [:instances "i1"] (cond-> {:id "i1" :cue-id :a :params {:level 0.5 :aim [0.0 0.0 1.0] :tint [1.0 0.0 0.0]}}
                                                   instance-def (assoc :definition instance-def)))]
    {:layout layout
     :ctx {:model model :mirror {:tracks {[:lane :a 0] "track:1"}} :player (or player {:playing {}})
           :record (or record {:lanes {[:a 0] "r.1"} :open {"i1" "r.1"} :takes {"r.1" {:instance-id "i1" :cue-id :a :lane 0}}})
           :envelope-fn (fn [] {:command-id "c"}) :catalog nil :now-ms 1000}
     :state (assoc-in (devices/new-state) [:layouts :a] layout)}))

(defn- writes-of [state ctx values]
  (let [history (into {} (map-indexed (fn [i v] [(str "w" i) {:command {:op :param/set :instance-id "i1" :param :level :value v
                                                                       :source {:adapter :studio}}
                                                             :ack {:status :accepted}}])
                                      values))]
    (devices/mirror-writes state (assoc-in ctx [:model :control] {:history history :history-order (vec (sort (keys history)))}))))

(deftest every-outstanding-write-is-recognised-as-its-echo
  (let [{:keys [layout ctx state]} (owned)
        slot (get-in layout [:slots [:level nil]])
        value (fn [v serial] {:type :parameter-device-value :track-id "track:1" :slot slot :value v
                              :automation-state 0 :watch-session "w" :serial serial})
        ;; A drag: two owner cycles write 0.3 and 0.4 before Live echoes either.
        state (:state (writes-of state ctx [0.3]))
        state (:state (writes-of state ctx [0.3 0.4]))]
    (is (= [0.3 0.4] (mapv :value (get-in state [:echo ["track:1" slot]]))))
    (testing "two writes, then both echoes in order"
      (let [r (devices/ingest state ctx [(value 0.3 1) (value 0.4 2)])]
        (is (empty? (:commands r)) "neither echo is a performer move")
        (is (= 2 (get-in r [:state :counts :echo])))
        (is (empty? (get-in r [:state :echo])))))
    (testing "three writes, echoes out of order: a newer echo also retires the older writes"
      (let [state (:state (writes-of state ctx [0.3 0.4 0.5]))
            r (devices/ingest state ctx [(value 0.5 1) (value 0.3 2)])]
        (is (= [0.3 0.4 0.5] (mapv :value (get-in state [:echo ["track:1" slot]]))))
        (is (= 1 (get-in r [:state :counts :echo])))
        (is (= [0.3] (mapv :value (:commands r))) "a value after every write was echoed is Live's own")))
    (testing "an echo that never comes back expires; a failed send forgets only its own write"
      (let [later (devices/ingest state (assoc ctx :now-ms (+ 1000 devices/echo-timeout-ms 1)) [(value 0.3 1)])]
        (is (= [0.3] (mapv :value (:commands later)))))
      (let [[a b] (get-in state [:echo ["track:1" slot]])
            forgotten (devices/forget-writes state "track:1" {slot [(:seq a)]})]
        (is (= [b] (get-in forgotten [:echo ["track:1" slot]])))))
    (testing "an automation-state change alone moves nothing"
      (let [r (devices/ingest state ctx [(assoc (value 0.9 1) :value-changed? false :automation-state 2)])]
        (is (empty? (:commands r)))
        (is (= 1 (get-in r [:state :counts :state-only])))))))

(deftest retired-slots-never-reach-a-reshaped-parameter
  (testing "Level became a colour: old Level automation is dropped, and the batch survives"
    (let [colour-level (assoc-in effect [:params :level] {:type :color :default [1.0 1.0 1.0]})
          {:keys [layout ctx state]} (owned :effect-def (assoc colour-level :version 2))
          level (get-in layout [:slots [:level nil]])
          tint (get-in layout [:slots [:tint 0]])
          ctx (assoc-in ctx [:model :instances "i1" :params :level] [1.0 1.0 1.0])
          r (devices/ingest state ctx [{:type :parameter-device-value :track-id "track:1" :slot level :value 0.7 :automation-state 1}
                                       {:type :parameter-device-value :track-id "track:1" :slot tint :value 0.5 :automation-state 1}])]
      (is (= 1 (get-in r [:state :counts :retired])))
      (is (= [:tint] (mapv :param (:commands r))) "the other slot's value still applies")))
  (testing "aim shrank to two components: its third slot is retired"
    (let [two (assoc-in effect [:params :aim] {:type :vector :size 2 :default [0.0 0.0] :bounds [-1.0 1.0]})
          {:keys [layout ctx state]} (owned :effect-def (assoc two :version 2))
          z (get-in layout [:slots [:aim 2]])
          ctx (assoc-in ctx [:model :instances "i1" :params :aim] [0.0 0.0])
          r (devices/ingest state ctx [{:type :parameter-device-value :track-id "track:1" :slot z :value 0.9}])]
      (is (empty? (:commands r)))
      (is (= 1 (get-in r [:state :counts :retired])))))
  (testing "a running instance pinned to its own definition decodes through it"
    (let [{:keys [layout ctx state]} (owned :instance-def (assoc-in effect [:params :level :bounds] [0.0 0.5]))
          r (devices/ingest state ctx [{:type :parameter-device-value :track-id "track:1"
                                        :slot (get-in layout [:slots [:level nil]]) :value 0.9}])]
      (is (= [0.5] (mapv :value (:commands r))) "clamped to the instance's own bounds"))))

(deftest a-pinned-cue-gets-the-spec-of-the-revision-it-launches
  (let [v2 (-> effect (assoc :version 2) (assoc-in [:params :level :bounds] [0.0 100.0]))
        reg (-> registry (assoc-in [:effects :beam] v2) (assoc-in [:versions [:effects :beam 1]] effect)
                (assoc-in [:cues :a :effect-version] 1))
        model (model-with reg)
        layout (devices/allocate nil (:keys (devices/slot-keys effect {} nil)))
        spec (devices/device-spec model :a layout nil)]
    (is (= 1 (:effect-version spec)))
    (is (= [0.0 1.0] ((juxt :min :max) (slot-of spec :level nil))))))

(deftest values-wait-for-the-replay-they-belong-to
  (let [{:keys [layout ctx state]} (owned :player {:playing {"track:1" {:take-id "r.0" :command-id "launch-1"}}})
        slot (get-in layout [:slots [:level nil]])
        early (devices/ingest state ctx [{:type :parameter-device-value :track-id "track:1" :slot slot :value 0.8
                                          :automation-state 1 :watch-session "w" :serial 1}])]
    (is (empty? (:commands early)) "not the lane's open run: the replay has not launched yet")
    (is (devices/waiting? (:state early)))
    (let [model (assoc-in (:model ctx) [:instances "i2"] {:id "i2" :cue-id :a :params {:level 0.1}})
          bound (devices/ingest (:state early) (assoc ctx :model model :player {:playing {"track:1" {:instance-id "i2"}}}) [])]
      (is (= [["i2" 0.8 :live-playback]] (mapv (juxt :instance-id :value (comp :origin :source)) (:commands bound)))
          "the held envelope value applies to the replay once it exists")
      (is (not (devices/waiting? (:state bound)))))
    (let [stopped (devices/ingest (:state early) (assoc ctx :player {:playing {}}) [])]
      (is (empty? (:commands stopped)))
      (is (= 1 (get-in stopped [:state :counts :waiting-dropped])) "a clip stopped before its launch drops its values"))))

(deftest a-colour-changed-in-tolglow-is-not-overwritten-by-a-stale-live-hue
  (let [{:keys [layout ctx state]} (owned)
        hue (get-in layout [:slots [:tint 0]])
        turn (fn [state ctx v] (devices/ingest state ctx [{:type :parameter-device-value :track-id "track:1" :slot hue :value v}]))
        first-turn (turn state ctx 0.3)
        studio {:history {"c1" {:command {:op :param/set :instance-id "i1" :param :tint :value [0.0 0.0 0.25] :source {:adapter :studio}}
                                :ack {:status :accepted}}}
                :history-order ["c1"]}
        after-studio (:state (devices/mirror-writes (:state first-turn) (assoc-in ctx [:model :control] studio)))
        ctx2 (assoc-in ctx [:model :instances "i1" :params :tint] [0.0 0.0 0.25])
        r (turn after-studio ctx2 0.6)]
    (is (nil? (get-in after-studio [:hsv ["i1" :tint]])) "a Tolglow colour write drops the cached components")
    (is (< (Math/abs (- 0.25 (reduce max (:value (first (:commands r)))))) 1e-9) "Studio's brightness is kept")
    (is (empty? (:hsv (:state (turn (:state first-turn) (update ctx :model update :instances dissoc "i1") 0.4)))))
    "ended instances leave no cached colour"))

(deftest an-unknown-choice-is-not-shown-as-the-first
  (is (nil? (devices/native-value (get-in effect [:params :mode]) :nonexistent nil nil))))

;; ---------------------------------------------------------------------------
;; A real runtime against the simulated Set

(defn- request
  ([app uri] (request app :get uri nil))
  ([app method uri body]
   (app {:request-method method :uri uri :headers {"host" "localhost" "content-type" "application/json"}
         :body (ByteArrayInputStream. (.getBytes (if body (json/write-str body) "") "UTF-8"))})))

(defn- wait-for [pred]
  ;; A bounded wait: generous so a loaded runner is not a failure.
  (loop [n 0] (cond (pred) true (> n 2000) false :else (do (Thread/sleep 5) (recur (inc n))))))

(deftest run-clips-carry-parameter-moves-and-live-automation-steers-the-show
  (let [sent (atom [])
        rt (show/create-runtime
            {:model (model-with registry) :sink {:send! (fn [_ _])} :workspace-options nil :phrase-capture false
             :live-runs {:record-id "p"
                         :device-send! (fn [payload] (swap! sent conj payload) {:status :executed :result {:written (count (:values payload))}})}})
        app (studio/handler rt)
        tick! (fn [beat] (show/tick! rt (long (* 500 beat))))
        submit! (fn [beat payload]
                  (let [reply (show/submit! rt :command payload)]
                    (tick! beat)
                    (deref reply 1000 ::missing)))
        push {:adapter :push :session-id "pads"}
        level-slot #(get-in (show/live-parameter-devices rt) [:channels 0 :slots])]
    (try
      (tick! 0)
      (let [a (:instance-id (submit! 1 {:op :cue/launch :cue-id :a :source push :launch {:mode :persistent :params {:level 0.5}}}))]
        (submit! 2 {:op :param/set :instance-id a :param :level :value 0.75 :source push})
        (submit! 4 {:op :instance/end :instance-id a :source push :force? true})
        (tick! 5))
      (let [ls (fake/create {:companion? false :tracks [{:name "Tolglow run a"}]})
            device-id (fake/add-parameter-device! ls "Tolglow run a")
            result (show/sync-live-runs! rt (live/open (fake/transport ls) {}))
            projection (show/live-parameter-devices rt)
            slots (get-in projection [:channels 0 :slots])
            level (some #(when (= :level (:param %)) %) slots)
            track-id (get-in result [:tracks [:lane :a 0]])
            clip-id (get-in result [:clips "p.1" :clip-id])
            clip (some #(when (= clip-id (:clip-id %)) %) (vals (:slots (first (:tracks @ls)))))]
        (testing "sync configures the device and writes the take's values into its run clip"
          (is (:complete? result) (pr-str (:problems result)))
          (is (= {[:a 0] {:present [0] :missing [] :stale []}} (update-vals (:parameter-devices result) #(dissoc % :devices))))
          (is (= (mapv :name slots) (mapv :name (take (count slots) (:parameters (fake/parameter-device ls "Tolglow run a" 0)))))
              "the read-back names are the spec's")
          (is (= {[device-id (:index level)] [[0 0.5] [1 0.75]]} (select-keys (:envelopes clip) [[device-id (:index level)]]))
              "launch value at the clip start, the Push move one beat in, in Level's own units")
          (is (= {:status :executed :result {:watching 1 :watching-slots 32}} (:watch result)))
          (is (= [track-id] (:watched @ls))))
        (testing "Studio reads the REPL's projection"
          (let [ring (json/read-str (:body (request app "/api/live-parameter-devices")) :key-fn keyword)]
            (is (= (mapv :name slots) (mapv :name (get-in ring [:channels 0 :slots]))))
            (is (= [{:lane 0 :track-id track-id :track-name "Tolglow run a" :present [0] :missing [] :stale []}]
                   (get-in ring [:channels 0 :tracks])))))
        (testing "playing the clip launches the take; its moves come from Live automation, not a replay"
          (tick! 10)
          (show/live-run-clip! rt {:type :clip-started :track-id track-id :clip-id clip-id :watch-session "w" :serial 1})
          (tick! 10)
          (tick! 10)
          (let [[instance] (vals (:instances (:model @(:state rt))))]
            (is (= 0.5 (get-in instance [:params :level])))
            (tick! 11.25) (tick! 11.5)
            (is (= 0.5 (get-in (first (vals (:instances (:model @(:state rt))))) [:params :level])) "the player did not replay the move")
            (show/live-parameter-device-value! rt {:type :parameter-device-value :track-id track-id :slot (:slot level)
                                                   :value 0.75 :automation-state 1 :watch-session "w" :serial 2})
            (tick! 11.75) (tick! 12)
            (is (= 0.75 (get-in @(:state rt) [:model :instances (:id instance) :params :level])) "Live's envelope moved Level")
            (is (= 1 (count (runs/takes (show/live-runs-record rt)))) "playback made no take")
            (testing "a Studio move is mirrored into Live once and Live's echo is dropped"
              (submit! 12.25 {:op :param/set :instance-id (:id instance) :param :level :value 0.2 :source {:adapter :studio :session-id "b"}})
              (tick! 12.5)
              (is (wait-for #(seq @sent)))
              (is (= [{:track-id track-id :expected-name "Tolglow run a"
                       :parameter-layout-id (get-in result [:set :parameter-layout-id])
                       :values [{:device 0 :index (:index level) :value 0.2}]}] @sent)
                  "the payload names the inspected slot; sequence numbers stay on the host")
              (show/live-parameter-device-value! rt {:type :parameter-device-value :track-id track-id :slot (:slot level)
                                                     :value 0.2 :automation-state 2 :watch-session "w" :serial 3})
              (tick! 12.6) (tick! 12.7)
              (is (= 1 (get-in (show/live-parameter-devices rt) [:counts :echo])))
              (is (= 1 (count @sent)) "nothing that came from Live is written back"))))
        (testing "a performer's turn in Live is a performance the run record keeps"
          (show/live-run-clip! rt {:type :clip-stopped :track-id track-id :watch-session "w" :serial 4})
          (tick! 16) (tick! 16.5)
          (let [b (:instance-id (submit! 17 {:op :cue/launch :cue-id :a :source push :launch {:mode :persistent}}))]
            (show/live-parameter-device-value! rt {:type :parameter-device-value :track-id track-id :slot (:slot level)
                                                   :value 0.3 :automation-state 0 :watch-session "w" :serial 5})
            (tick! 17.5) (tick! 18)
            (is (= 0.3 (get-in @(:state rt) [:model :instances b :params :level])))
            (let [take (last (runs/takes (show/live-runs-record rt)))]
              (is (= b (:instance-id take)))
              (is (= [[:level 0.3]] (mapv (juxt :param :value) (:moves take))) "the turn is a take move"))
            (is (= 1 (count @sent)) "a Live input is not echoed back to Live")))
        (testing "the owner step does bounded work (time is reported, not gated)"
          (let [{:keys [cycles mean-us max-us values max-values values-per-cycle-cap]} (:cost (show/live-parameter-devices rt))]
            (println (format "live parameter devices owner step (report only): %d cycles, mean %.1f us, max %.1f us" cycles mean-us max-us))
            (is (pos? cycles))
            (is (= 4 values) "each queued entry (three slot values, one clip start) was decoded once")
            (is (<= max-values values-per-cycle-cap)))))
      (finally (show/stop! rt)))))

(deftest a-stale-device-is-reconfigured-and-a-device-that-ignores-it-stays-pending
  (let [rt (show/create-runtime {:model (model-with registry) :sink {:send! (fn [_ _])} :workspace-options nil
                                 :phrase-capture false :live-runs {:record-id "q"}})
        tick! (fn [beat] (show/tick! rt (long (* 500 beat))))]
    (try
      (tick! 0)
      (let [reply (show/submit! rt :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
        (tick! 1)
        (show/submit! rt :command {:op :instance/end :instance-id (:instance-id @reply) :force? true})
        (tick! 2) (tick! 3))
      (let [ls (fake/create {:companion? false :device-applies? false :tracks [{:name "Tolglow run a"}]})
            _ (fake/add-parameter-device! ls "Tolglow run a")
            result (show/sync-live-runs! rt (live/open (fake/transport ls) {}) {:watch? false})]
        (is (not (:complete? result)) "the read-back still differs from the spec")
        (is (= [{:op :configure-parameter-device :cue-id :a :lane 0 :device 0 :parameter-device? true}]
               (filterv :parameter-device? (:pending result))))
        (is (= [0] (get-in result [:parameter-devices [:a 0] :stale])))
        (is (empty? (filter #(= :watch-run-tracks (first %)) (:requests @ls))) "{:watch? false} skips the watch"))
      (finally (show/stop! rt)))))

(deftest an-indeterminate-device-configuration-is-read-back-on-the-next-sync
  (let [parameters (into {} (for [n (range 65)]
                              [(keyword (str "extra-slot-" n)) {:type :number :default 0.0 :bounds [0.0 1.0]}]))
        reg (update-in registry [:effects :beam :params] merge parameters)
        rt (show/create-runtime {:model (model-with reg) :sink {:send! (fn [_ _])} :workspace-options nil
                                 :phrase-capture false :live-runs {:record-id "configure-readback"}})
        track (runs/lane-track-name :a 0)
        remote (fake/create {:companion? false :tracks [{:name track}]})
        conn (live/open (fake/transport remote) {})
        configurations #(keep (fn [[op payload]] (when (= :configure-parameter-device op) payload)) (:requests @remote))]
    (try
      (doseq [ordinal (range 3)] (fake/add-parameter-device! remote track ordinal))
      (show/tick! rt 0)
      (let [launched (show/submit! rt :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
        (show/tick! rt 500)
        (let [instance-id (:instance-id (deref launched 5000 nil))
              ended (show/submit! rt :command {:op :instance/end :instance-id instance-id :force? true})]
          (show/tick! rt 1000)
          (is (= :accepted (:status (deref ended 5000 nil))))))
      (fake/inject-fault! remote :configure-parameter-device :lose-ack)
      (let [uncertain (show/sync-live-runs! rt conn {:watch? false})
            inspected-id (get-in uncertain [:set :parameter-layout-id])]
        (is (not (:complete? uncertain)))
        (is (nil? (:parameter-layout-id uncertain)) "no layout was bound after the uncertain write")
        (is (= [0] (mapv :ordinal (configurations))))
        (is (= [1 2] (get-in uncertain [:parameter-devices [:a 0] :stale])))
        (let [resynced (show/sync-live-runs! rt conn {:watch? false})
              [original pending-a pending-b] (configurations)]
          (is (:complete? resynced))
          (is (= [0 1 2] (mapv :ordinal (configurations))) "the device that already applied its layout is left alone")
          (is (= inspected-id (:parameter-layout-id pending-a)))
          (is (every? string? (map :parameter-layout-id [original pending-a pending-b resynced])))
          (is (apply distinct? (map :parameter-layout-id [original pending-a pending-b resynced])))
          (is (= [0 1 2] (get-in resynced [:parameter-devices [:a 0] :present])))))
      (finally (show/stop! rt)))))

(deftest slot-values-from-another-thread-never-hold-the-owner
  (let [sent (atom 0)
        levels (atom [])
        writers (atom 0)
        release-first-send (promise)
        writer-count #(count (filter (fn [^Thread t] (= "tolglow-live-parameter-devices" (.getName t))) (keys (Thread/getAllStackTraces))))
        rt (show/create-runtime {:model (model-with registry) :sink {:send! (fn [_ _])} :workspace-options nil :phrase-capture false
                                 :live-runs {:record-id "c"
                                             :device-send! (fn [payload]
                                                             (when (= 1 (swap! sent inc))
                                                               (when-not (deref release-first-send 30000 false)
                                                                 (throw (ex-info "Test writer was never released" {}))))
                                                             (swap! writers max (writer-count))
                                                             (swap! levels into (map :value (:values payload)))
                                                             ;; A slow Live: sends take longer than owner cycles.
                                                             (Thread/sleep (+ 20 (rand-int 60)))
                                                             {:status :executed})}})
        tick! (fn [beat] (show/tick! rt (long (* 500 beat))))]
    (try
      (tick! 0)
      (let [a (let [reply (show/submit! rt :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
                (tick! 1)
                (:instance-id (deref reply 1000 nil)))]
        (let [reply (show/submit! rt :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
          (tick! 1.5)
          (show/submit! rt :command {:op :instance/end :instance-id (:instance-id @reply) :force? true}))
        (tick! 2) (tick! 3)
        (let [ls (fake/create {:companion? false :tracks [{:name "Tolglow run a"} {:name "Tolglow run a · 2"}]})
              _ (fake/add-parameter-device! ls "Tolglow run a")
              _ (fake/add-parameter-device! ls "Tolglow run a · 2")
              result (show/sync-live-runs! rt (live/open (fake/transport ls) {}))
              track-id (get-in result [:tracks [:lane :a 0]])
              first-write (show/submit! rt :command {:op :param/set :instance-id a :param :level :value 0.0})
              _ (tick! 3.5)
              writer-started? (wait-for #(pos? @sent))
              running (atom true)
              owner (future (loop [beat 4.0 i 1]
                              (when @running
                                (when (and (even? i) (<= i 1000))
                                  (show/submit! rt :command {:op :param/set :instance-id a :param :level :value (* i 0.001)}))
                                (show/tick! rt (long (* 500 beat)))
                                (recur (+ beat 0.05) (inc i)))))
              callback (future (dotimes [i 500]
                                 (show/live-parameter-device-value! rt {:type :parameter-device-value :track-id track-id :slot (rand-int 13)
                                                                        :value (rand) :automation-state (rand-int 3)
                                                                        :watch-session "t" :serial i})
                                 (when (zero? (mod i 50)) (Thread/sleep 1))))]
          (try
            (is (not= ::timeout (deref callback 10000 ::timeout)) "the callback thread finished")
            (is (wait-for #(zero? (get-in (show/live-parameter-devices rt) [:inbox :queued]))) "the owner drained the inbox")
            (is (= :accepted (:status (deref first-write 1000 nil))))
            (is writer-started? "the writer started before the inbound callbacks")
            (is (wait-for #(> (get-in (show/live-parameter-devices rt) [:counts :mirrored] 0) 1))
                "the owner queued another value while the first send was held")
            (reset! running false)
            (is (not= ::timeout (deref owner 10000 ::timeout)) "the owner kept cycling")
            (is (nil? (.findDeadlockedThreads (java.lang.management.ManagementFactory/getThreadMXBean))))
            (deliver release-first-send true)
            ;; Every mirrored slot in this fresh session receives the next sequence.
            ;; Coalescing retains the newest sequence in the outbox.
            (let [last-seq (get-in (show/live-parameter-devices rt) [:counts :mirrored])]
              (is (and (pos-int? last-seq)
                       (wait-for #(= last-seq (get-in (show/live-parameter-devices rt) [:sends :last-seq]))))
                  "the final outbound sequence reached Live after the owner stopped"))
            (is (= 1 @writers) "one writer thread, however slow the sends")
            (is (zero? (get-in (show/live-parameter-devices rt) [:sends :failed] 0)) "the fake Live executed every send")
            (is (and (< 1 (count @levels)) (apply < @levels)) "values reach Live in the order Tolglow accepted them (coalesced, never reordered)")
            (let [{:keys [counts cost inbox]} (show/live-parameter-devices rt)]
              (is (= 500 (:values cost)) "every value dequeued once")
              (is (nil? (:repeat counts)) "no value was handed to the decoder twice")
              (is (= 500 (reduce + (vals (dissoc counts :mirrored))))
                  "every value has exactly one outcome (applied, held, echo, invalid ...)")
              (is (<= (:max-values cost) (:values-per-cycle-cap cost) 256) "no cycle decodes more than the cap")
              (println (format "live parameter devices under load: %d cycles, mean %.1f us, max %.1f us; %s; inbox %s"
                               (:cycles cost) (:mean-us cost) (:max-us cost) (pr-str counts) (pr-str inbox))))
            (finally (reset! running false)))))
      (finally
        (deliver release-first-send true)
        (show/stop! rt)))))

(deftest a-restarted-show-keeps-automation-on-its-parameter
  ;; Session one syncs Beam with all its parameters. The show restarts with a
  ;; revision that dropped `band`, which came before `level` in Studio's order.
  ;; The new session reads the slot names from the Set's device and keeps
  ;; Level on its old slot instead of shifting it.
  (let [ls (fake/create {:companion? false :tracks [{:name "Tolglow run a"}]})
        _ (fake/add-parameter-device! ls "Tolglow run a")
        session (fn [registry]
                  (let [rt (show/create-runtime {:model (model-with registry) :sink {:send! (fn [_ _])} :workspace-options nil
                                                 :phrase-capture false :live-runs {:record-id (str (gensym "r"))}})
                        tick! (fn [beat] (show/tick! rt (long (* 500 beat))))]
                    (try
                      (tick! 0)
                      (let [reply (show/submit! rt :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
                        (tick! 1)
                        (show/submit! rt :command {:op :instance/end :instance-id (:instance-id @reply) :force? true})
                        (tick! 2) (tick! 3))
                      (show/sync-live-runs! rt (live/open (fake/transport ls) {}) {:watch? false})
                      (into {} (map (juxt (juxt :param :component) (juxt :slot :name :retired?)))
                            (get-in (show/live-parameter-devices rt) [:channels 0 :slots]))
                      (finally (show/stop! rt)))))
        first-run (session registry)
        second-run (session (assoc-in registry [:effects :beam] (-> effect (assoc :version 2) (update :params dissoc :band))))]
    (is (= (first (first-run [:level nil])) (first (second-run [:level nil]))) "Level keeps its slot")
    (is (= (first (first-run [:tint 2])) (first (second-run [:tint 2]))))
    (is (not-any? #(and (= (first (first-run [:band 0])) (first %)) (not (last %))) (vals second-run))
        "band's old slots stay unused, not given to another parameter")
    (is (= "Level" (:name (nth (:parameters (fake/parameter-device ls "Tolglow run a" 0)) (first (second-run [:level nil]))))))))

(deftest show-backups-keep-each-run-channels-stable-slot-layout
  (let [two-cues (assoc-in registry [:cues :b] {:id :b :effect-id :beam :version 1 :name "Beam B"})
        revised (-> effect (assoc :version 2) (update :params dissoc :band))
        legacy-model (model-with (assoc-in two-cues [:effects :beam] revised))
        legacy-source (persistence/write-string legacy-model)
        runtime (fn [model id] (show/create-runtime {:model model :sink {:send! (fn [_ _])} :workspace-options nil
                                                    :phrase-capture false :live-runs {:record-id id}}))
        source (runtime (model-with two-cues) "source")
        target (runtime legacy-model "target")
        backup (File/createTempFile "live-device-layouts-" ".transit")
        fixture (fn []
                  (let [names (mapv #(runs/lane-track-name % 0) [:a :b])
                        set (fake/create {:companion? false :tracks (mapv #(hash-map :name %) names)})]
                    (doseq [name names] (fake/add-parameter-device! set name))
                    set))
        sync! (fn [rt set] (show/sync-live-runs! rt (live/open (fake/transport set) {})))
        submit! (fn [rt time type payload]
                  (let [reply (show/submit! rt type payload)]
                    (show/tick! rt time)
                    (deref reply 1000 ::missing)))
        record! (fn [rt cue-id time]
                  (let [launch (submit! rt time :command {:op :cue/launch :cue-id cue-id :launch {:mode :persistent}})]
                    (is (= :accepted (:status launch)))
                    (is (= :accepted (:status (submit! rt (+ time 500) :command
                                                      {:op :instance/end :instance-id (:instance-id launch) :force? true}))))))
        projection (fn [rt] (into {} (map (juxt :cue-id identity)) (:channels (show/live-parameter-devices rt))))]
    (try
      (record! source :a 500)
      (let [set (fixture)]
        (is (:complete? (sync! source set)))
        (is (= :accepted (:status (submit! source 1500 :definition {:kind :effects :definition revised}))))
        (record! source :b 2000)
        (is (:complete? (sync! source set))))
      (show/save-show! source backup)
      (let [expected (update-vals (projection source) :slots)
            established-slot (:slot (slot-of {:slots (:a expected)} :level nil))
            exported (:body (request (studio/handler source) "/api/export"))
            file (persistence/read-string (slurp backup))
            layouts (fn [document] (get-in (:model document) devices/saved-layouts-path))
            target-set (fixture)]
        (is (= #{:a :b} (set (keys (layouts file)))))
        (is (= (layouts file) (layouts (persistence/read-string exported))))
        (is (some :retired? (:a expected)))
        (is (not-any? :retired? (:b expected)))
        (record! target :a 500)
        (record! target :b 1500)
        (is (:complete? (sync! target target-set)))
        (is (not= established-slot (:slot (slot-of (:a (projection target)) :level nil))))
        (is (= :queued (:status (show/live-parameter-device-value! target {:type :parameter-device-value}))))
        (testing "an accepted restore immediately replaces the layouts and drops prior Live ownership"
          (let [reply (show/load-show! target backup)]
            (show/tick! target 2500)
            (is (= :accepted (:status (deref reply 1000 ::missing)))))
          (is (= expected (update-vals (projection target) :slots)))
          (is (every? empty? (map :tracks (vals (projection target)))))
          (is (zero? (get-in (show/live-parameter-devices target) [:inbox :queued])))
          (let [ring (json/read-str (:body (request (studio/handler target) "/api/live-parameter-devices")) :key-fn keyword)]
            (is (= (into {} (map (fn [[cue slots]] [(name cue) (mapv (juxt :slot :name) slots)])) expected)
                   (into {} (map (fn [{:keys [cue-id slots]}] [cue-id (mapv (juxt :slot :name) slots)])) (:channels ring))))))
        (testing "restored slots take precedence over a Set configured under a different layout"
          (is (:complete? (sync! target target-set)))
          (doseq [[cue slots] expected]
            (let [parameters (:parameters (fake/parameter-device target-set (runs/lane-track-name cue 0) 0))]
              (is (= (mapv :name slots) (mapv #(get-in parameters [(:slot %) :name]) slots))))))
        (testing "invalid layouts reject without changing the owner"
          (let [model (:model file)
                path (into devices/saved-layouts-path [:a :slots [:level nil]])
                bad-model (assoc-in model path (get-in model (into devices/saved-layouts-path [:a :slots [:period nil]])))
                result (submit! target 3000 :import {:source (pr-str {:schema-version 2 :model bad-model})})]
            (is (= :rejected (:status result)))
            (is (= expected (update-vals (projection target) :slots)))))
        (testing "an older file clears the old reservations and allows a new layout"
          (let [watching (promise)
                resume (promise)
                transport (fake/transport target-set)
                paused (assoc transport :request! (fn [handle id op payload]
                                                    (when (= :watch-run-tracks op)
                                                      (deliver watching true)
                                                      (deref resume 5000 nil))
                                                    ((:request! transport) handle id op payload)))
                pending (future (try (show/sync-live-runs! target (live/open paused {}))
                                     (catch clojure.lang.ExceptionInfo error (ex-data error))))]
            (try
              (is (true? (deref watching 5000 false)))
              (is (= :accepted (:status (submit! target 3500 :import {:source legacy-source}))))
              (finally (deliver resume true)))
            (is (= :stale-show (:code (deref pending 5000 ::missing)))))
          (is (not= established-slot (:slot (slot-of (:a (projection target)) :level nil))))
          (is (not-any? :retired? (:slots (:a (projection target)))))
          (is (every? empty? (map :tracks (vals (projection target)))))))
      (finally
        (show/stop! source)
        (show/stop! target)
        (io/delete-file backup true)))))

(deftest restored-layout-wins-over-a-sync-that-was-in-progress
  (doseq [parked-operation [:inspect-set :configure-parameter-device]]
    (testing (name parked-operation)
      (let [model (model-with registry)
            keys (:keys (devices/slot-keys effect {} nil))
            initial-layout (assoc (devices/allocate nil keys) :seeded? true)
            initial-slot (get-in initial-layout [:slots [:level nil]])
            restored-slot (if (zero? initial-slot) 4 0)
            restored-layout (assoc (devices/seed-layout {"Level" [:level nil]} {restored-slot "Level"} #{} keys) :seeded? true)
            source (persistence/write-string (assoc-in model devices/saved-layouts-path {:a restored-layout}))
            rt (show/create-runtime {:model (assoc-in model devices/saved-layouts-path {:a initial-layout})
                                     :sink {:send! (fn [_ _])} :workspace-options nil
                                     :phrase-capture false :live-runs {:record-id "restore-order"}})
            track (runs/lane-track-name :a 0)
            live-set (fake/create {:companion? false :tracks [{:name track}]})
            _ (fake/add-parameter-device! live-set track)
            base (fake/transport live-set)
            parked (promise)
            release (promise)
            requests (atom [])
            wait-for-release! (fn []
                                (deliver parked true)
                                (when-not (true? (deref release 10000 false))
                                  (throw (ex-info "Companion request was never released" {}))))
            connection (fn [id]
                         (live/open (assoc base :request!
                                           (fn [handle request-id op payload]
                                             (swap! requests conj [id op])
                                             (let [request! #((:request! base) handle request-id op payload)]
                                               (if (and (= :old id) (= parked-operation op))
                                                 (let [receipt (case op
                                                                 :inspect-set (let [snapshot (request!)] (wait-for-release!) snapshot)
                                                                 :configure-parameter-device (do (wait-for-release!) (request!)))]
                                                   (swap! requests conj [:old :settled])
                                                   receipt)
                                                 (request!)))))
                                    {:session-id (name id)}))
            submit! (fn [time type payload]
                      (let [receipt (show/submit! rt type payload)]
                        (show/tick! rt time)
                        (deref receipt 5000 ::missing)))
            sync! (fn [id]
                    (try (show/sync-live-runs! rt (connection id))
                         (catch clojure.lang.ExceptionInfo error (ex-data error))))
            remote-level-slot (fn []
                                (some #(when (= "Level" (:name %)) (:index %))
                                      (:parameters (fake/parameter-device live-set track 0))))]
        (try
          (show/tick! rt 0)
          (let [launch (submit! 500 :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
            (is (= :accepted (:status launch)))
            (is (= :accepted (:status (submit! 1000 :command {:op :instance/end :instance-id (:instance-id launch)
                                                            :force? true})))))
          (let [old (future (sync! :old))
                fresh-started (promise)]
            (is (true? (deref parked 5000 false)))
            (let [restore (future
                            (let [receipt (submit! 1250 :import {:source source})]
                              (show/tick! rt 1300)
                              (:status receipt)))
                  _ (is (= :accepted (deref restore 5000 ::missing)) "restore and the next tick proceed with Live parked")
                  fresh (future (deliver fresh-started true) (sync! :fresh))]
              (try
                (is (true? (deref fresh-started 5000 false)))
                (finally (deliver release true)))
              (is (= :stale-show (:code (deref old 5000 ::missing))))
              (is (:complete? (deref fresh 5000 ::missing)))
              (is (= restored-slot (remote-level-slot)))
              (is (= restored-slot (:slot (slot-of (first (:channels (show/live-parameter-devices rt))) :level nil))))
              (is (= [:old :settled] (last (take-while #(not= :fresh (first %)) @requests)))
                  "the fresh sync starts talking to Live after the old request settles")
              (is (= (cond-> [:inspect-set]
                       (= :configure-parameter-device parked-operation) (conj :configure-parameter-device))
                     (vec (for [[owner op] @requests :when (and (= :old owner) (not= :settled op))] op)))
                  "the old plan sends nothing after its parked request")))
          (finally (deliver release true) (show/stop! rt)))))))

(deftest a-restored-slot-refuses-delayed-values-and-callbacks
  (let [model (model-with registry)
        keys (:keys (devices/slot-keys effect {} nil))
        layout (assoc (devices/allocate nil keys) :seeded? true)
        level-key [:level nil]
        aim-key [:aim 0]
        old-slot (get-in layout [:slots level-key])
        new-slot (get-in layout [:slots aim-key])
        restored (-> layout (assoc-in [:slots level-key] new-slot) (assoc-in [:slots aim-key] old-slot))
        source (persistence/write-string (assoc-in model devices/saved-layouts-path {:a restored}))
        track (runs/lane-track-name :a 0)
        remote (fake/create {:companion? false :tracks [{:name track}]})
        _ (fake/add-parameter-device! remote track)
        conn (live/open (fake/transport remote) {})
        old-write (promise)
        fresh-write (promise)
        sent? (atom false)
        release (promise)
        rt (show/create-runtime {:model (assoc-in model devices/saved-layouts-path {:a layout})
                                 :sink {:send! (fn [_ _])} :workspace-options nil :phrase-capture false
                                 :live-runs {:record-id "callback-order"
                                             :device-send! (fn [payload]
                                                             (if (compare-and-set! sent? false true)
                                                               (do (deliver old-write payload) {:status :indeterminate})
                                                               (let [receipt (live/request! conn :set-parameter-values payload)]
                                                                 (deliver fresh-write [payload receipt])
                                                                 receipt)))}})
        submit! (fn [time type payload]
                  (let [receipt (show/submit! rt type payload)]
                    (show/tick! rt time)
                    (deref receipt 5000 ::missing)))
        launch! (fn [time] (:instance-id (submit! time :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})))
        level! (fn [time instance-id value]
                 (submit! time :command {:op :param/set :instance-id instance-id :param :level :value value}))
        slot (fn [index] (select-keys (get-in (fake/parameter-device remote track 0) [:parameters index]) [:name :value]))]
    (try
      (show/tick! rt 0)
      (let [recorded (launch! 500)]
        (is (= :accepted (:status (submit! 1000 :command {:op :instance/end :instance-id recorded :force? true})))))
      (let [original-sync (show/sync-live-runs! rt conn)
            track-id (get-in original-sync [:tracks [:lane :a 0]])
            clip-id (get-in original-sync [:clips "callback-order.1" :clip-id])
            original-instance (launch! 1500)
            {:keys [parameter-device! run-clip!]} (show/sync-callbacks rt)
            admitted-value (promise)
            admitted-clip (promise)
            old-event {:type :parameter-device-value :track-id track-id :slot old-slot :value 0.61
                       :automation-state 0 :watch-session "old-watch" :serial 17}
            clip-event {:type :clip-started :track-id track-id :clip-id clip-id :watch-session "old-watch" :serial 18}
            real-parameter! show/live-parameter-device-value!
            real-clip! show/live-run-clip!
            pause (fn [admitted queue!]
                    (fn [& args]
                      (deliver admitted true)
                      (when (true? (deref release 10000 false)) (apply queue! args))))]
        (is (:complete? original-sync))
        (is (= :accepted (:status (level! 2000 original-instance 0.83))))
        (let [pending-write (deref old-write 5000 ::missing)]
          (is (= (get-in original-sync [:set :parameter-layout-id]) (:parameter-layout-id pending-write)))
          (let [fresh-sync (with-redefs [show/live-parameter-device-value! (pause admitted-value real-parameter!)
                                         show/live-run-clip! (pause admitted-clip real-clip!)]
                             (let [pending-value (future (parameter-device! old-event))
                                   pending-clip (future (run-clip! clip-event))
                                   sync (try
                                          (is (true? (deref admitted-value 5000 false)))
                                          (is (true? (deref admitted-clip 5000 false)))
                                          (is (= :accepted (:status (submit! 2500 :import {:source source}))))
                                          (show/sync-live-runs! rt conn)
                                          (finally (deliver release true)))]
                               (is (= {:status :ignored :reason :stale-show} (deref pending-value 5000 ::missing)))
                               (is (= {:status :ignored :reason :stale-show} (deref pending-clip 5000 ::missing)))
                               (is (empty? (:inbox @(:live-runs rt))))
                               (is (empty? (:device-inbox @(:live-runs rt))))
                               sync))
                instance (launch! 3000)
                before (slot old-slot)
                late (live/request! conn :set-parameter-values pending-write)]
            (is (:complete? fresh-sync))
            (is (= "aim X" (:name before)))
            (is (= [:rejected :stale-parameter-layout] [(:status late) (:code late)]))
            (is (= before (slot old-slot)))
            (is (= :accepted (:status (level! 3500 instance 0.62))))
            (let [[payload receipt] (deref fresh-write 5000 [nil nil])]
              (is (= (get-in fresh-sync [:set :parameter-layout-id]) (:parameter-layout-id payload)))
              (is (= :executed (:status receipt)))
              (is (= {:name "Level" :value 0.62} (slot new-slot)))
              (is (= 0.0 (get-in @(:state rt) [:model :instances instance :params :aim 0])))))))
      (finally (deliver release true) (show/stop! rt)))))

(deftest restored-parameter-input-waits-for-the-device-layout
  (doseq [outcome [:indeterminate :rejected]]
    (testing (name outcome)
      (let [model (model-with registry)
            layout (assoc (devices/allocate nil (:keys (devices/slot-keys effect {} nil))) :seeded? true)
            level-key [:level nil]
            aim-key [:aim 0]
            prior-slot (get-in layout [:slots level-key])
            aim-slot (get-in layout [:slots aim-key])
            restored (-> layout (assoc-in [:slots level-key] aim-slot) (assoc-in [:slots aim-key] prior-slot))
            source (persistence/write-string (assoc-in model devices/saved-layouts-path {:a restored}))
            track (runs/lane-track-name :a 0)
            remote (fake/create {:companion? false :tracks [{:name track}]})
            _ (fake/add-parameter-device! remote track)
            unconfigured? (atom false)
            transport (fake/transport remote)
            conn (live/open (assoc transport :request! (fn [handle id op payload]
                                                          (if (and (= :configure-parameter-device op)
                                                                   (compare-and-set! unconfigured? true false))
                                                            {:id id :status outcome :code :configure-unavailable}
                                                            ((:request! transport) handle id op payload)))) {})
            rt (show/create-runtime {:model (assoc-in model devices/saved-layouts-path {:a layout})
                                     :sink {:send! (fn [_ _])} :workspace-options nil :phrase-capture false
                                     :live-runs {:record-id "settled-layout"}})
            submit! (fn [time type payload]
                      (let [receipt (show/submit! rt type payload)]
                        (show/tick! rt time)
                        (deref receipt 5000 ::missing)))
            instances #(vals (get-in @(:state rt) [:model :instances]))]
        (try
          (show/tick! rt 0)
          (let [launched (submit! 500 :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})]
            (is (= :accepted (:status (submit! 1000 :command {:op :instance/end :instance-id (:instance-id launched) :force? true})))))
          (is (:complete? (show/sync-live-runs! rt conn)))
          (is (= :accepted (:status (submit! 1500 :import {:source source}))))
          (reset! unconfigured? true)
          (let [partial (show/sync-live-runs! rt conn)
                track-id (get-in partial [:tracks [:lane :a 0]])
                clip-id (get-in partial [:clips "settled-layout.1" :clip-id])
                raw-layout-id (get-in partial [:set :parameter-layout-id])
                {:keys [parameter-device! run-clip!]} (show/sync-callbacks rt)
                turn! (fn [id value serial]
                        (parameter-device! {:type :parameter-device-value :track-id track-id :slot prior-slot :value value
                                            :automation-state 0 :watch-session "fresh-http" :serial serial :parameter-layout-id id}))]
            (is (not (:complete? partial)))
            (is (= [0] (get-in partial [:parameter-devices [:a 0] :stale])))
            (is (= "Level" (get-in (fake/parameter-device remote track 0) [:parameters prior-slot :name])))
            (is (= :executed (get-in partial [:watch :status])))
            (when (= :indeterminate outcome)
              (is (nil? (:parameter-layout-id partial)))
              (is (zero? (get-in partial [:watch :result :watching-slots]))))
            (is (= {:status :queued} (run-clip! {:type :clip-started :track-id track-id :clip-id clip-id})))
            (show/tick! rt 2000)
            (show/tick! rt 2010)
            (is (= 0.0 (get-in (first (instances)) [:params :aim 0]))
                "clip playback remains available while the parameter layout is pending")
            (run-clip! {:type :clip-stopped :track-id track-id})
            (show/tick! rt 2020)
            (show/tick! rt 2030)
            (let [launched (submit! 2040 :command {:op :cue/launch :cue-id :a :launch {:mode :persistent}})
                  aim-x #(get-in @(:state rt) [:model :instances (:instance-id launched) :params :aim 0])]
              (is (= :accepted (:status launched)))
              (is (= {:status :queued} (turn! raw-layout-id 0.61 1)))
              (show/tick! rt 2050)
              (show/tick! rt 2060)
              (is (= 0.0 (aim-x)) "a turn on the physical Level slot cannot move restored Aim X")
              (let [fresh (show/sync-live-runs! rt conn)]
                (is (:complete? fresh))
                (is (= "aim X" (get-in (fake/parameter-device remote track 0) [:parameters prior-slot :name])))
                (is (= {:status :queued} (turn! raw-layout-id 0.72 2)))
                (show/tick! rt 2070)
                (show/tick! rt 2080)
                (is (= 0.0 (aim-x)) "a delayed value stamped by the old watch stays stale after resync")
                (is (= 2 (get-in (show/live-parameter-devices rt) [:counts :unverified-layout])))
                (is (= {:status :queued} (turn! (:parameter-layout-id fresh) 0.8 3)))
                (show/tick! rt 2090)
                (show/tick! rt 2100)
                (is (= 0.8 (aim-x)) "a turn under the confirmed layout reaches Aim X"))))
          (finally (show/stop! rt)))))))

(deftest a-performer-picking-an-earlier-value-is-a-move-not-an-echo
  ;; Delta review of #769, finding A: without the companion's receipt the
  ;; queue still holds earlier writes; on a choice slot or at a range end only
  ;; the newest may be taken for an echo.
  (let [{:keys [layout ctx state]} (owned)
        writes (fn [state param values]
                 (let [history (into {} (map-indexed (fn [i v] [(str "w" (name param) i)
                                                                {:command {:op :param/set :instance-id "i1" :param param :value v :source {:adapter :studio}}
                                                                 :ack {:status :accepted}}])
                                                     values))]
                   (devices/mirror-writes state (assoc-in ctx [:model :control] {:history history :history-order (vec (sort (keys history)))}))))
        mode (get-in layout [:slots [:mode nil]])
        level (get-in layout [:slots [:level nil]])
        turn (fn [state slot v] (devices/ingest state ctx [{:type :parameter-device-value :track-id "track:1" :slot slot :value v}]))]
    (testing "Studio went soft -> hard -> strobe; the performer picks hard in Live"
      (let [state (:state (writes state :mode [:soft :hard :strobe]))
            r (turn state mode 1)]
        (is (= [[:mode :hard :live-input]] (mapv (juxt :param :value (comp :origin :source)) (:commands r))))))
    (testing "Studio wrote 1.0 then 0.6; the performer turns the dial to its maximum"
      (let [state (:state (writes state :level [1.0 0.6]))
            r (turn state level 1.0)]
        (is (= [1.0] (mapv :value (:commands r))))))
    (testing "the newest write's echo is still dropped"
      (let [state (:state (writes state :mode [:soft :strobe]))]
        (is (empty? (:commands (turn state mode 2))))))
    (testing "slots the companion reports as its own stop waiting for an echo"
      (let [{:keys [state writes]} (writes state :level [0.3])
            seqs (into {} (map (fn [{:keys [slot seq]}] [slot [seq]])) (:values (first writes)))
            confirmed (devices/writes-confirmed state "track:1" [{:device 0 :index level}] seqs)]
        (is (seq (get-in state [:echo ["track:1" level]])))
        (is (empty? (get-in confirmed [:echo ["track:1" level]])))))))

(deftest seeding-merges-every-lane-device-and-reports-conflicts
  ;; Delta review of #769, finding B.
  (let [configured {:ordinal 0 :parameters [{:index 0 :name "aim X"} {:index 1 :name "steps"} {:index 2 :name "Level"}]}
        fresh {:ordinal 0 :parameters [{:index 0 :name "slot 1"} {:index 1 :name "slot 2"} {:index 2 :name "slot 3"}]}
        other {:ordinal 0 :parameters [{:index 0 :name "aim X"} {:index 1 :name "mode"}]}]
    (testing "an unconfigured device inspected after a configured one does not erase its names"
      (is (= {:names {0 "aim X" 1 "steps" 2 "Level"} :conflicts []} (devices/merge-read-back [configured fresh])))
      (is (= (devices/merge-read-back [configured fresh]) (devices/merge-read-back [fresh configured]))))
    (testing "two configured devices naming one slot differently are reported and the slot is reserved"
      (let [{:keys [names conflicts]} (devices/merge-read-back [configured other])
            layout (devices/seed-layout {"aim X" [:aim 0] "Level" [:level nil] "mode" [:mode nil] "steps" [:steps nil]}
                                        names (set (map :slot conflicts)) [[:aim 0] [:level nil] [:mode nil] [:steps nil]])]
        (is (= [{:slot 1 :names ["mode" "steps"]}] conflicts))
        (is (= 0 (get-in layout [:slots [:aim 0]])))
        (is (= 2 (get-in layout [:slots [:level nil]])))
        (is (not-any? #{1} (map (:slots layout) [[:mode nil] [:steps nil]])) "neither guess takes the disputed slot")))
    (testing "shared labels are told apart by parameter ID, independent of order"
      (let [twins (-> effect (assoc-in [:params :gain] {:type :number :bounds [0.0 1.0] :name "Level"}))
            model (model-with (assoc-in registry [:effects :beam] twins))
            names (fn [keys] (let [spec (devices/device-spec model :a (devices/allocate nil keys) nil)]
                               (set (keep #(when (#{:level :gain} (:param %)) [(:param %) (:name %)]) (:slots spec)))))]
        (is (= #{[:level "Level [level]"] [:gain "Level [gain]"]}
               (names [[:level nil] [:gain nil]]) (names [[:gain nil] [:level nil]])))))))

(deftest a-burst-is-decoded-at-most-256-values-per-owner-cycle
  ;; 300 values queued before one owner cycle: 256 are decoded, the other 44
  ;; stay queued in order and drain on the next cycle.
  (let [rt (show/create-runtime {:model (model-with registry) :sink {:send! (fn [_ _])} :workspace-options nil
                                 :phrase-capture false :live-runs {:record-id "b"}})
        status #(show/live-parameter-devices rt)]
    (try
      (show/tick! rt 0)
      (dotimes [i 300]
        (show/live-parameter-device-value! rt {:type :parameter-device-value :track-id "track:9" :slot 0 :value 0.5
                                               :watch-session "burst" :serial i}))
      (is (= 300 (get-in (status) [:inbox :queued])))
      (show/tick! rt 10)
      (is (= 256 (get-in (status) [:cost :max-values])) "one cycle decodes the cap")
      (is (= 44 (get-in (status) [:inbox :queued])) "the rest waits")
      (show/tick! rt 20)
      (is (= 0 (get-in (status) [:inbox :queued])))
      (is (= {:values 300 :max-values 256} (select-keys (:cost (status)) [:values :max-values])))
      (is (= {:unknown-track 300} (:counts (status))) "each value decoded once, in its own cycle or the next")
      (finally (show/stop! rt)))))
