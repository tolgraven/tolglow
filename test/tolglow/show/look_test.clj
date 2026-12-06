(ns tolglow.show.look-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as frame]
            [afterglow.runtime.engine :as engine]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [tolglow.agent-observation :as observation]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.show :as show]
            [tolglow.show.look :as look]
            [tolglow.studio :as studio]))

(def ^:private rgb {:red 1 :green 2 :blue 3})

(def ^:private fixtures
  (vec (concat
        [{:id :left :position [-1 2 0] :universe 1 :address 1 :groups [:moving]
          :measured-relative-brightness 1.0
          :channels (assoc rgb :dimmer 4 :pan [5 6] :tilt [7 8] :zoom 9)}
         {:id :right :position [1 2 0] :universe 1 :address 10 :groups [:moving]
          :measured-relative-brightness 1.0 :rotation-deg [0 90 0]
          :channels (assoc rgb :dimmer 4 :pan [5 6] :tilt [7 8] :zoom 9)}
         {:id :par :position [0 1 2] :universe 1 :address 19 :groups [:wash]
          :measured-relative-brightness 0.5
          :channels (assoc rgb :dimmer 4 :shutter {:offset 5 :functions [{:type :shutter-closed :start 0 :end 31}]})}
         {:id :strip :position [0 0 0] :universe 1 :address 24 :groups [:strip] :channels {:dimmer 1}}
         {:id :fog :position [0 1 0] :universe 1 :address 25 :groups [:utility] :channels {:fog 1}}]
        (map (fn [i] {:id (keyword (str "pixel-" i)) :fixture-id :strip
                      :position [i 0 0] :universe 1 :address (+ 26 (* i 3)) :groups [:strip]
                      :channels rgb :emission-share 0.25})
             (range 140)))))

(defn- row [look id]
  (zipmap (get-in look ["groups" "legend"]) (get-in look ["groups" "rows" id])))

(defn- assignments [ids attributes]
  (for [id ids [field value] attributes]
    {:target-id id :attribute field :value value}))

(deftest measured-layers-read-the-whole-delivered-packet
  (let [model {:rig {:fixtures fixtures} :frame-number 42}
        output (frame/resolve-frame fixtures
                                    (vec (concat (assignments [:left :right] {:color [1 1 1] :pan 0.5 :tilt 0.5 :zoom 0.25})
                                                 (assignments [:par] {:color [1 0 0] :shutter 0.0})
                                                 (assignments [:strip] {:dimmer 0.5})
                                                 (assignments (map :id (drop 5 fixtures)) {:color [0 1 0]}))))
        look (observation/look-section model output :full)
        mover (row look "moving")
        strip (row look "strip")]
    (is (= [3 42] ((juxt #(get % "v") #(get % "frame")) look)))
    (is (= 140 (get strip "n")))
    (is (= 1.0 (get strip "lit")))
    (is (= [0.0 1.0 0.0] (get strip "rgb")))
    (is (< 0.08 (get strip "global_level") (get strip "level") 0.5)
        "The shared dimmer applies, and a pixel is weaker than the rig's brightest source")
    (is (= 0.0 (get (row look "wash") "level")) "The shutter closes even with full red drive")
    (is (nil? (get-in look ["groups" "rows" "utility"])))
    (is (= [1.0 1.0 1.0] (get mover "rgb")))
    (is (= [0.5 0.0 0.5] (get mover "aim")))
    (is (= 0.293 (get mover "spread")))
    (is (= 0.251 (get mover "zoom")))
    (is (contains? (get-in look ["fixtures" "rows"]) "pixel-139"))
    (is (= look (observation/look-section model (dissoc output :values) :full))
        "The packet and patch suffice even with no preview values")
    (is (nil? (get mover "motion")) "A single packet has no movement history")
    (is (< 0.0 (get-in look ["meters" "brightness"]) 1.0))
    (is (nil? (get-in look ["meters" "activity"])) "The temporal activity meter is optional")))

(defn- show-groups [fixtures]
  (let [output (frame/resolve-frame fixtures [])]
    (get-in (observation/look-section {:rig {:fixtures fixtures}} output :compact)
            ["groups" "rows"])))

(deftest spatial-look-groups-use-visible-fixture-bounds
  (let [fixtures [{:id :left-floor :position [-2 0 0] :channels rgb}
                  {:id :left-high :position [-2 1 -2] :channels (assoc rgb :dimmer 4)}
                  {:id :right-floor :position [2 0 0] :channels rgb}
                  {:id :right-high :position [2 1 2] :channels (assoc rgb :dimmer 4)}
                  {:id :plane :position [0 1 3] :channels rgb}
                  {:id :utility :position [80 80 0] :channels {:fog 1}}]
        fixtures (mapv (fn [i fixture] (assoc fixture :universe 1 :address (inc (* i 4))))
                       (range) fixtures)
        expected {"spatial-left-1" 1 "spatial-left-3" 1 "spatial-right-1" 1 "spatial-right-3" 2}
        counts (fn [fs] (update-vals (show-groups fs) first))]
    (is (= expected (counts fixtures)))
    (is (= expected (counts (vec (reverse fixtures)))))
    (is (= expected (counts (mapv #(update % :position (fn [p] (mapv + p [40 8 2]))) fixtures))))
    (is (= {"spatial-right-1" 5}
           (counts (mapv #(assoc % :position [0 0 0]) fixtures))))
    (is (= {} (counts [])))
    (is (= {"front" 1 "ungrouped" 4}
           (counts (assoc-in fixtures [0 :groups] [:front]))))))

(deftest spatial-look-height-bands-are-bounded
  (let [fixtures (mapv (fn [i [x y]]
                         {:id (str "emitter-" i) :position [x y 0] :channels {:dimmer 1}
                          :universe 1 :address (inc i)})
                       (range) (for [x [-1 1] y (range 10)] [x y]))
        groups (show-groups fixtures)
        with-missing (show-groups (conj fixtures {:id :missing :universe 1 :address 21
                                                  :channels {:dimmer 1}}))]
    (is (= 14 (count groups)))
    (is (= 20 (reduce + (map first (vals groups)))))
    (is (contains? groups "spatial-left-7"))
    (is (contains? groups "spatial-right-7"))
    (is (= 15 (count with-missing)))
    (is (= 21 (reduce + (map first (vals with-missing)))))
    (is (= groups (dissoc with-missing "spatial-unpositioned")))))

(deftest unpositioned-heads-stay-out-of-spatial-bounds
  (let [fixture {:channels {:dimmer 1} :universe 1}
        heads [(assoc fixture :id :left :address 1 :position [2 1 0])
               (assoc fixture :id :right :address 2 :position [4 1 0])
               (assoc fixture :id :unknown :address 3)]
        counts (fn [fs] (update-vals (show-groups fs) first))]
    (is (= {"spatial-left-1" 1 "spatial-right-1" 1 "spatial-unpositioned" 1}
           (counts heads)))
    (is (= {"spatial-left-1" 1 "spatial-right-3" 2}
           (counts (assoc-in heads [2 :position] [0 0 0]))))
    (is (= {"spatial-unpositioned" 3} (counts (mapv #(dissoc % :position) heads))))))

(def ^:private level {:type :number :default 0.7 :bounds [0.25 1.0]})

(defn- capture-model []
  (let [definitions [{:id :movers :version 1 :targets [:left :right] :params {:look-level level}
                      :outputs {:color [1 1 1] :dimmer {:op :param :key :look-level}
                                :pan {:op :param :key :look-level} :tilt 0.5 :zoom 0.25}}
                     {:id :wash :version 1 :targets [:par] :params {:look-level level}
                      :outputs {:color [0 0.25 1] :dimmer {:op :param :key :look-level} :shutter 1.0}}
                     {:id :strip :version 1 :targets [:strip] :outputs {:dimmer 1.0}}
                     {:id :pixels :version 1 :targets (mapv :id (drop 5 fixtures)) :outputs {:color [0 1 0]}}]]
    (control/new-show {:show-id :measured-look :rig {:fixtures fixtures}
                       :registry {:effects (into {} (map (juxt :id identity)) definitions)
                                  :cues (into {} (map (fn [{:keys [id]}] [id {:id id :effect-id id :version 1}])) definitions)}
                       :settings {:lighting-activity {:enabled? true}
                                  :lighting-budget {:enabled? true :unrated-watts 100.0 :global {:limit 0.25}}}})))

(defn- packet [universes]
  (into (sorted-map) (map (fn [[u bytes]] [u (mapv #(bit-and 255 %) bytes)])) universes))

(defn- capture-take [model workers check-parity?]
  (let [sent (atom nil)
        rt (show/create-runtime {:model model :workers workers :recovery false :workspace-options nil
                                 :sink {:send! (fn [universes _] (reset! sent (packet universes)))}})]
    (try
      (let [launches (mapv #(show/submit! rt :command {:op :cue/launch :cue-id % :command-id (name %)})
                           [:movers :wash :strip :pixels])]
        (show/tick! rt 0)
        (is (= (repeat 4 :accepted) (map #(:status (deref % 2000 nil)) launches))))
      (let [start (show/submit! rt :modulation-start {:id :measured-take :seed 850 :every {:beats 1/4} :params [:look-level]})]
        (show/tick! rt 1)
        (is (= :accepted (:status (deref start 2000 nil)))))
      (let [frames (mapv (fn [t]
                           (show/tick! rt t)
                           (let [state @(:state rt)
                                 sample (show/look rt)]
                             (is (= @sent (packet (get-in state [:output :universes]))))
                             {:dmx (observation/digest @sent) :look (observation/digest sample)
                              :value sample}))
                         (range 125 1126 125))]
        (when check-parity?
          (let [state @(:state rt)
                before @sent
                expect (:value (peek frames))
                fail (fn [& _] (throw (ex-info "A look read re-entered frame evaluation" {})))]
            (testing "the REPL and Studio use the same committed output and stage meters"
              (with-redefs [engine/advance fail
                            parameter-sources/sample fail
                            frame/resolve-contributions fail
                            look/prepare fail]
                (let [response ((studio/handler rt) {:request-method :get :uri "/api/agent/observation"
                                                     :query-string "profile=compact"
                                                     :headers {"host" "localhost" "accept" "application/json"}})]
                  (is (= 200 (:status response)))
                  (is (= (json/read-str (observation/canonical-json expect))
                         (get (json/read-str (:body response)) "look")))
                  (is (= expect (show/look rt)))
                  (is (= (get-in expect ["groups" "rows"])
                         (get (show/agent-observation-page rt ["look" "groups"] {}) "rows")))))
              (is (identical? state @(:state rt)))
              (is (= before @sent))
              (is (= before (packet (get-in @(:state rt) [:output :universes]))))
              (let [{:keys [scene]} (get-in state [:output :lighting-activity])
                    budget (get-in state [:output :lighting-budget :global])
                    meters (get expect "meters")]
                (is (< (abs (- (:brightness scene) (get meters "brightness"))) 0.001))
                (is (< (abs (- (:used-watts budget) (get meters "budget_use_w"))) 0.001))
                (is (< 0.0 (get meters "budget_use_w") (inc (get meters "budget_limit_w"))))))))
        frames)
      (finally (show/stop! rt)))))

(deftest seeded-capture-is-identical-across-replays-and-worker-counts
  (let [model (capture-model)
        serial (capture-take model 1 true)]
    (is (< 1 (count (distinct (map :dmx serial)))))
    (is (< 1 (count (distinct (map #(get-in % [:value "meters" "level"]) serial)))))
    (is (some #(pos? (get (row (:value %) "moving") "motion" 0.0)) serial))
    (is (= serial (capture-take model 1 false)) "Repeat with the same seed")
    (is (= serial (capture-take model 2 false)) "Parallel evaluation commits the same layers and bytes")))

(deftest spatial-look-is-stable-across-readers-replays-and-workers
  (let [patched (capture-model)
        model (update-in patched [:rig :fixtures] #(mapv (fn [f] (dissoc f :groups)) %))
        serial (capture-take model 1 true)
        authored (capture-take patched 1 false)
        groups (get-in (first serial) [:value "groups" "rows"])
        movement (mapv #(get (row (:value %) "spatial-left-5") "motion") serial)
        ids (keys groups)]
    (is (= 143 (reduce + (map first (vals groups)))))
    (is (= ["spatial-left-1" "spatial-left-3" "spatial-left-5" "spatial-right-1"] (vec ids)))
    (is (every? #(= ids (keys (get-in % [:value "groups" "rows"]))) serial))
    (is (= (mapv #(get-in % [:value "meters"]) authored) (mapv #(get-in % [:value "meters"]) serial)))
    (is (= (mapv #(row (:value %) "moving") authored)
           (mapv #(row (:value %) "spatial-left-5") serial)))
    (is (some #(and (number? %) (pos? %)) movement))
    (is (every? #(zero? (get (row (:value %) "spatial-right-1") "motion")) serial))
    (is (= serial (capture-take model 1 false)))
    (is (= serial (capture-take model 2 false)))))

(deftest a-failed-owner-cycle-cannot-meter-old-bytes-with-a-new-rig
  (let [rig {:fixtures [{:id :lamp :universe 1 :address 1 :channels {:dimmer 1} :groups [:wash]}]}
        rt (show/create-runtime {:model (control/new-show {:show-id :failed-look :rig rig})
                                 :workers 1 :workspace-options nil :recovery false
                                 :sink {:send! (fn [_ _])}})]
    (try
      (show/tick! rt 0)
      (is (= 1 (get (row (show/look rt) "wash") "n")))
      (let [before @(:state rt)
            edited (assoc-in rig [:fixtures 0 :universe] 2)
            reply (show/submit! rt :rig edited)]
        (with-redefs [engine/advance (fn [& _] (throw (ex-info "Injected frame failure after the rig edit" {})))]
          (show/tick! rt 25))
        (is (= :accepted (:status (deref reply 2000 nil))))
        (is (= 2 (get-in @(:state rt) [:model :rig :fixtures 0 :universe])))
        (is (identical? (:output before) (:output @(:state rt))))
        (is (some? (get-in @(:state rt) [:status :error])))
        (let [unavailable (show/look rt)
              response ((studio/handler rt) {:request-method :get :uri "/api/agent/observation"
                                             :query-string "profile=compact"
                                             :headers {"host" "localhost" "accept" "application/json"}})]
          (is (= "unavailable" (get unavailable "status")))
          (is (empty? (get unavailable "meters")))
          (is (empty? (get-in unavailable ["groups" "rows"])))
          (is (= 200 (:status response)))
          (is (= unavailable (get (json/read-str (:body response)) "look")))
          (is (empty? (get (show/agent-observation-page rt ["look" "groups"] {}) "rows")))))
      (show/tick! rt 50)
      (is (= [2] (vec (keys (get-in @(:state rt) [:output :universes])))))
      (is (nil? (get (show/look rt) "status")))
      (is (= 1 (get (row (show/look rt) "wash") "n")))
      (finally (show/stop! rt)))))
