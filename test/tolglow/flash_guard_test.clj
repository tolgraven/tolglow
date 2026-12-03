(ns tolglow.flash-guard-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as render]
            [clojure.test :refer [deftest is]]
            [tolglow.effects :as fx]
            [tolglow.flash-guard :as guard]
            [tolglow.lighting-activity :as activity]
            [tolglow.lighting-capacity :as capacity]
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

(defn- capture-runtime [model options packets events]
  (show/create-runtime
   (merge {:model model :recovery false :workspace-options nil :worker-timeout-ms 10000
           :sink {:description {:type :capture :network false}
                  :send! (fn [universes _]
                           (swap! packets conj (update-vals universes #(mapv (fn [x] (bit-and 255 x)) %))))}
           :event-admit (fn [m xs] (swap! events into xs) {:model m :deliveries []})}
          options)))

(defn- capture [model effect cue ids {:keys [guard? source solo? scene?]}]
  (let [packets (atom [])
        events (atom [])
        operator-cue (assoc cue :id :operator-pulse :priority 10)
        model (cond-> (-> model (add-cue blue {:id :ambient-blue :effect-id :ambient-blue :version 1})
                         (add-cue effect cue))
                solo? (add-cue effect operator-cue))
        runtime (capture-runtime model {:flash-guard? guard?} packets events)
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

(def ^:private head-ids (mapv :id heads))

(defn- pulse [ms]
  (fx/pulse {:period {:ms ms} :phase 0.5}))

(defn- writer-capture [model launches options]
  (let [packets (atom [])
        model (reduce (fn [model [effect _ priority]]
                        (add-cue model effect {:id (:id effect) :version 1
                                              :effect-id (:id effect) :priority priority}))
                      model launches)
        patch (render/compile-patch (get-in model [:rig :fixtures]))
        runtime (capture-runtime model options packets (atom []))]
    (try
      (let [acks (mapv (fn [[effect source _]] (start runtime (:id effect) source)) launches)
            reports (mapv (fn [time]
                            (show/tick! runtime time)
                            (let [{:keys [status instances output]} (show/snapshot runtime)]
                              (assert (and (nil? (:error status)) (not-any? :fault instances)) (pr-str status))
                              (select-keys output [:flash-guard :lighting-budget])))
                          (range 0 1200 frame-ms))]
        (doseq [ack acks] (is (= :accepted (:status (deref ack 1000 {})))))
        (is (= 48 (count @packets)))
        {:packets @packets :reports reports :patch patch})
      (finally (show/stop! runtime)))))

(defn- bytes-at [{:keys [patch packets]} target attr]
  (let [address (get-in patch [:by-id target :compiled-channels attr :coarse])]
    (mapv #(get-in % address) packets)))

(deftest neutral-max-does-not-attribute-human-pulses-to-an-agent
  (let [model (assoc (control/new-show) :rig {:fixtures heads})
        human (fx/effect :human-white {:targets head-ids}
                (fx/color [1 1 1]) (fx/intensity (pulse 200)))
        neutral (fx/effect :agent-max-zero {:targets head-ids}
                  (fx/intensity 0 {:blend :max}))]
    (doseq [options [{:batch? false} {:batch? true} {:batch? true :compute-backend :distributed}]]
      (let [off (writer-capture model [[human operator 10]] options)
            on (writer-capture model [[human operator 10] [neutral agent-source 20]]
                               (assoc options :flash-guard? true))]
        (is (= 5 (peak-rises (bytes-at off source-id :red))))
        (is (= (:packets off) (:packets on)))
        (is (not-any? #(get-in % [:flash-guard :limiting?]) (:reports on)))
        (is (= #{0} (set (keep #(get-in % [:flash-guard :guarded-heads]) (:reports on)))))))))

(deftest shared-parent-dimmer-pulses-are-guarded-on-the-visible-children
  (let [fixtures (into [{:id :parent :universe 1 :address 25 :channels {:dimmer 1}}
                        {:id :bystander :universe 2 :address 1 :channels {:red 1 :green 2 :blue 3}}]
                       (map #(assoc % :fixture-id :parent) heads))
        model (-> (control/new-show)
                  (assoc :rig {:fixtures fixtures})
                  (assoc-in [:settings :lighting-budget]
                            {:enabled? true :global {:limit 1.0 :standby-level 0.1}}))
        constant (fx/effect :operator-colour {:targets (conj head-ids :bystander)} (fx/color [1 1 1]))
        driver (fx/effect :shared-parent-pulse {:targets [:parent]} (fx/intensity (pulse 200)))
        launches [[constant operator 10] [driver agent-source 20]]
        off (writer-capture model launches {})
        on (writer-capture model launches {:flash-guard? true})
        driver-off (bytes-at off :parent :dimmer)
        driver-on (bytes-at on :parent :dimmer)
        rgb-off (bytes-at off source-id :red)
        rgb-on (bytes-at on source-id :red)
        combined #(mapv (fn [parent red] (/ (* parent red) 255.0)) %1 %2)
        held (first (keep-indexed (fn [i report] (when (get-in report [:flash-guard :held-heads]) i)) (:reports on)))]
    (is (= 5 (peak-rises (combined driver-off rgb-off))))
    (is (= 3 (peak-rises (combined driver-on rgb-on))))
    (is (= driver-off driver-on))
    (is (= (bytes-at off :bystander :red) (bytes-at on :bystander :red)))
    (is (some? held))
    (when (some? held)
      (let [unheld (get-in off [:reports held :lighting-budget :global])
            limited (get-in on [:reports held :lighting-budget :global])
            child (nth (combined driver-on rgb-on) held)
            expected (+ 1.0 (* (count head-ids) (/ child 255.0)))]
        (is (= 8 (get-in on [:reports held :flash-guard :held-heads])))
        (is (= 9.0 (:requested-watts unheld) (:requested-watts limited) (:used-watts unheld)))
        (is (< (abs (- expected (:used-watts limited))) 1e-9))
        (is (= 1 (:active-count limited)))
        (is (= 8 (:shed-count limited)))))))

(deftest repeated-rises-on-one-small-head-do-not-increase-its-area
  (let [model (assoc (control/new-show) :rig {:fixtures heads})
        fast (fx/effect :small-fast-pulse {:targets [source-id]}
               (fx/color [1 1 1]) (fx/intensity (pulse 50)))
        launches [[fast agent-source 20]]
        off (writer-capture model launches {})
        on (writer-capture model launches {:flash-guard? true})]
    (is (> (peak-rises (bytes-at off source-id :red)) 3))
    (is (= (:packets off) (:packets on)))
    (is (not-any? #(get-in % [:flash-guard :limiting?]) (:reports on)))))

(deftest repatch-discards-partial-area-crossings-from-the-retired-plan
  (let [model {:instances {:launch {:source agent-source}}}
        replacement :replacement
        repatched (update heads 0 assoc :id replacement :fixture-id replacement)
        rise (fn [history fixtures id now]
               (let [patch (render/compile-patch fixtures)
                     blocks [{:kind :assignments :source {:instance-id :launch}
                              :assignments [{:target-id id :attribute :color :value [1 1 1]}]}]
                     frame (render/resolve-contributions patch blocks {})]
                 (guard/advance history model patch (capacity/prepare patch) nil frame blocks now)))
        before (rise nil heads source-id 25)
        after (rise (:state before) repatched replacement 50)]
    (is (= [[25 [source-id]]] (get-in before [:state :recent-crossings])))
    (is (= [[50 [replacement]]] (get-in after [:state :recent-crossings])))
    (is (= 0 (get-in after [:report :rate-hz])))))

(deftest only-the-guard-expands-parent-emission-ownership
  (let [source {:instance-id :launch}
        patch (render/compile-patch [{:id :parent :universe 1 :address 1 :channels {:dimmer 1}}
                                     {:id :child :fixture-id :parent :universe 1 :address 2 :channels {:red 1}}])
        blocks [{:kind :assignments :source source
                 :assignments [{:target-id :parent :attribute :dimmer :value 1.0}]}]
        ordinary (activity/emission-writer-targets patch blocks nil)
        guarded (activity/guard-writer-targets patch blocks nil)]
    (is (= #{:parent} (get-in ordinary [:targets source])))
    (is (identical? ordinary (activity/emission-writer-targets
                              patch (assoc-in blocks [0 :assignments 0 :value] 0.0) ordinary)))
    (is (= #{:parent :child} (get-in guarded [:targets source])))))
