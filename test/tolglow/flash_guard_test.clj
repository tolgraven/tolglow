(ns tolglow.flash-guard-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as render]
            [clojure.test :refer [deftest is]]
            [tolglow.effects :as fx]
            [tolglow.registry :as registry]
            [tolglow.rig.capability-substitution :as substitution]
            [tolglow.rig.pixel-layout :as layouts]
            [tolglow.show :as show]))

(def ^:private agent-source {:adapter :agent :session-id "capture-agent" :run-id "pulse"})

(def ^:private operator {:adapter :push-2 :session-id "capture-operator"})

(def ^:private frame-ms 25)

(def ^:private source-id :wash-1)

(def ^:private heads
  (mapv (fn [index]
          (let [id (keyword (str "wash-" (inc index)))]
            {:id id :fixture-id id :position [(double index) 1.0 0.0] :groups [:ambient]
             :universe 1 :address (+ 1 (* 3 index)) :footprint 3
             :channels {:red 1 :green 2 :blue 3}}))
        (range 8)))

(def ^:private layout
  {:id :strip :group :strip :shape :path :color-layout :rgb
   :points [[0 1 1] [8 1 1]] :pixels 32 :universe 2 :address 1})

(def ^:private authored-effect
  (fx/effect :capture-pulse {:targets [source-id]}
    (fx/color [1 1 1] {:targets [source-id]})
    (fx/intensity (fx/pulse {:period {:ms 200} :phase 0.5}) {:targets [source-id]})))

(def ^:private authored-cue
  {:id :capture-pulse :version 1 :effect-id :capture-pulse :effect-version 1 :priority 20
   :selector {:fixture-ids [source-id]}})

(def ^:private ambient-ids (mapv :id (rest heads)))

(def ^:private blue
  (fx/effect :ambient-blue {:targets ambient-ids}
    (fx/color [0 0 0.4]) (fx/intensity 0.5)))

(defn- add-cue [model effect cue]
  (update model :registry #(-> % (registry/publish :effects effect) (registry/publish :cues cue))))

(defn- start [runtime id source]
  (show/submit! runtime :command {:op :cue/launch :cue-id id :source source
                                 :launch {:mode :persistent}}))

(defn- capture [model effect cue ids {:keys [guard? source solo? scene?]}]
  (let [packets (atom [])
        events (atom [])
        operator-cue (assoc cue :id :operator-pulse :priority 10)
        model (cond-> (-> model (add-cue blue {:id :ambient-blue :effect-id :ambient-blue :version 1})
                         (add-cue effect cue))
                solo? (add-cue effect operator-cue))
        runtime (show/create-runtime {:model model :flash-guard? guard? :recovery false :workspace-options nil
                                      :worker-timeout-ms 10000
                                      :sink {:description {:type :capture :network false}
                                             :send! (fn [universes _]
                                                      (swap! packets conj (update-vals universes
                                                                                       #(mapv (fn [x] (bit-and 255 x)) %))))}
                                      :event-admit (fn [m xs] (swap! events into xs) {:model m :deliveries []})})
        patch (render/compile-patch (get-in model [:rig :fixtures]))
        first-pixel (get-in patch [:by-id (first ids) :compiled-channels :red :coarse])
        ambient (mapv #(get-in patch [:by-id % :compiled-channels :blue :coarse]) ambient-ids)]
    (try
      (let [blue-ack (start runtime :ambient-blue operator)
            pulse-ack (start runtime (:id cue) source)
            human-ack (when solo? (start runtime :operator-pulse operator))]
        (show/tick! runtime 0)
        (doseq [ack (cond-> [blue-ack pulse-ack] human-ack (conj human-ack))]
          (is (= :accepted (:status (deref ack 1000 {})))))
        (let [human-id (when human-ack (:instance-id (deref human-ack 1000 {})))
              solo-ack (when human-id
                         (show/submit! runtime :command {:op :effect-selection/toggle :control :solo
                                                        :selector {:instance-ids [human-id]} :source operator}))
              scene-ack (when scene?
                          (show/submit! runtime :lighting-scene {:op :apply :group-id :ambient
                                                               :effect-ids [] :target 0.45 :source operator}))
              reports (mapv (fn [t]
                              (show/tick! runtime t)
                              (get-in (show/snapshot runtime) [:output :flash-guard]))
                            (range frame-ms 4000 frame-ms))]
          (doseq [ack (remove nil? [solo-ack scene-ack])]
            (is (= :accepted (:status (deref ack 1000 {})))))
          (is (= solo? (boolean solo-ack)))
          (is (= 160 (count @packets)))
          {:bytes (mapv #(get-in % first-pixel) @packets)
           :ambient (mapv (fn [packet] (mapv #(get-in packet %) ambient)) @packets)
           :reports reports :events @events}))
      (finally (show/stop! runtime)))))

(defn- peak-rises [bytes]
  (let [times (into [] (keep-indexed (fn [i [before after]]
                                       (when (and (<= before 127) (> after 127)) (* frame-ms (inc i)))))
                    (partition 2 1 bytes))]
    (reduce max 0 (map (fn [t] (count (filter #(< (- t 1000) % (inc t)) times))) times))))

(def ^:private fixture
  (delay
    (let [small (assoc (control/new-show) :rig {:fixtures heads})
          large (assoc small :rig (layouts/materialize {:fixtures (vec (rest heads)) :pixel-layouts [layout]}))
          result (substitution/candidates large {:attribute :density :source-heads [(first heads)]
                                                 :target-layouts {source-id :strip}
                                                 :effect authored-effect :cue authored-cue})]
      {:small small :large large :candidate (first (:candidates result))})))

(deftest bounds-delivered-agent-pulses-on-the-translated-layout
  (let [{:keys [small large candidate]} @fixture
        {:keys [effect cue report]} candidate
        ids (:target-ids (first report))
        small-on (capture small authored-effect authored-cue [source-id] {:guard? true :source agent-source :solo? false})
        large-off (capture large effect cue ids {:source agent-source :solo? false :scene? true})
        large-on (capture large effect cue ids {:guard? true :source agent-source :solo? false :scene? true})
        human-on (capture large effect cue ids {:guard? true :source operator :solo? false :scene? true})]
    (is (= :blocks (:id candidate)))
    (is (= 32 (count ids)))
    (is (= 5 (peak-rises (:bytes small-on)) (peak-rises (:bytes large-off))))
    (is (= 3 (peak-rises (:bytes large-on))))
    (is (= (:bytes large-off) (:bytes human-on)))
    (is (= (:ambient large-off) (:ambient large-on) (:ambient human-on)))
    (is (not-any? :limiting? (:reports small-on)))
    (is (not-any? :limiting? (:reports human-on)))
    (is (some :limiting? (:reports large-on)))
    (is (some #(and (= :lighting/flash-guard (:type %)) (= :flash-guard (get-in % [:data :reason])))
              (:events large-on)))))

(deftest soloing-a-human-cue-on-the-same-patch-keeps-agent-light-out-of-the-guard
  (let [{:keys [large candidate]} @fixture
        {:keys [effect cue report]} candidate
        ids (:target-ids (first report))
        off (capture large effect cue ids {:source agent-source :solo? true})
        on (capture large effect cue ids {:guard? true :source agent-source :solo? true})]
    (is (= 5 (peak-rises (:bytes on))))
    (is (= (:bytes off) (:bytes on)))
    (is (not-any? :limiting? (:reports on)))))
