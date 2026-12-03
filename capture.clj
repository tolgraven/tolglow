(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as render]
         '[clojure.string :as str]
         '[tolglow.effects :as fx]
         '[tolglow.lighting-capacity :as capacity]
         '[tolglow.registry :as registry]
         '[tolglow.rig.capability-substitution :as substitution]
         '[tolglow.show :as show]
         '[tolglow.showcase.rig :as showcase]
         '[tolglow.venues.gig-2023 :as gig])

(defn source-case [source-model id attribute code]
  {:model source-model
   :head (some #(when (= id (:id %)) %) (get-in source-model [:rig :fixtures]))
   :attribute attribute :expected-byte code
   :effect (fx/effect :xr8-strobe {:targets [id]}
             (fx/color [1 1 1])
             (fx/intensity 1)
             (fx/output attribute (/ code 255.0)))
   :cue {:id :xr8-strobe :effect-id :xr8-strobe :effect-version 1 :version 1
         :selector {:fixture-ids [id]}}})

(def slow-source (source-case (assoc (control/new-show) :rig (showcase/rig)) :beam-1 :shutter 131))
(def fast-source (source-case (gig/model) :wash-5 :strobe 250))
(def target-ids (mapv #(keyword (str "target-wash-" %)) (range 8)))
(def bystander (peek target-ids))
(def target-fixtures
  (mapv (fn [i id]
          {:id id :fixture-type-id :rgb-wash-without-strobe :position [i 1 0]
           :universe 1 :address (inc (* 3 i)) :footprint 3
           :channels {:red 1 :green 2 :blue 3}})
        (range) target-ids))
(def ambient-effect
  (fx/effect :bystander {:targets [bystander]} (fx/color [0 0 1]) (fx/intensity 0.5)))
(def ambient-cue {:id :bystander :effect-id :bystander :version 1})
(def agent {:adapter :agent :session-id "xr8-capture" :run-id "xr8"})
(def operator {:adapter :push-2 :session-id "xr8-capture"})
(def frame-rate 40)
(def frame-ms 25)
(def duration-ms 2400)

(defn require! [condition details]
  (when-not condition (throw (ex-info "XR8 capture assertion failed" details))))

(defn add-cue [model effect cue]
  (update model :registry #(-> % (registry/publish :effects effect) (registry/publish :cues cue))))

(defn capture [initial-model fixtures effect cue source guard? frame-times]
  (let [packets (atom [])
        events (atom [])
        model (add-cue initial-model effect cue)
        runtime (show/create-runtime {:model model :recovery false :flash-guard? guard? :frame-rate frame-rate
                                      :worker-timeout-ms 10000
                                      :sink {:description {:type :capture :network false}
                                             :send! (fn [universes _]
                                                      (swap! packets conj (update-vals universes
                                                                                       #(mapv (fn [byte] (bit-and byte 255)) %))))}
                                      :event-admit (fn [m xs] (swap! events into xs) {:model m :deliveries []})})
        launch! #(show/submit! runtime :command {:op :cue/launch :cue-id %1 :source %2
                                                :launch {:mode :persistent}})]
    (try
      (let [acks (cond-> []
                   (get-in model [:registry :cues :bystander]) (conj (launch! :bystander operator))
                   true (conj (launch! (:id cue) source)))
            reports (mapv (fn [time]
                            (show/tick! runtime time)
                            (let [snapshot (show/snapshot runtime)]
                              (require! (and (not-any? :fault (:instances snapshot))
                                             (nil? (get-in snapshot [:status :error])))
                                        {:time time :status (:status snapshot) :instances (:instances snapshot)})
                              (get-in snapshot [:output :flash-guard])))
                          frame-times)]
        (doseq [ack acks]
          (let [reply (deref ack 1000 {})]
            (require! (= :accepted (:status reply)) {:reply reply})))
        (require! (= (count frame-times) (count @packets)) {:packets (count @packets)})
        {:packets @packets :reports reports
         :events (into [] (comp (filter #(= :lighting/flash-guard (:type %))) (map :data)) @events)
         :patch (render/compile-patch fixtures)})
      (finally (show/stop! runtime)))))

(defn high-rises [values]
  (into [] (keep-indexed (fn [i [before after]]
                           (when (and (<= before 127) (> after 127)) (* frame-ms i))))
        (partition 2 1 (cons 0 values))))

(defn peak-rate [times]
  (reduce max 0 (map (fn [t] (count (filter #(and (< (- t 1000) %) (<= % t)) times))) times)))

(defn sample-source [{:keys [model head attribute effect cue expected-byte]}]
  (let [{:keys [packets patch]} (capture model (get-in model [:rig :fixtures]) effect cue operator false [0])
        slot (get-in patch [:by-id (:id head) :compiled-channels attribute :coarse])
        packet (first packets)
        observed (get-in packet slot)]
    (require! (= expected-byte observed) {:fixture (:id head) :expected-byte expected-byte :byte observed})
    {:fixture (:id head) :slot slot :attribute attribute :byte observed :packet packet}))

(defn request [{:keys [head effect cue]} ids]
  {:attribute :strobe :source-head head :target-ids ids :effect effect :cue cue})

(defn capture-target [model candidate ids source guard?]
  (let [times (range 0 duration-ms frame-ms)
        {:keys [packets reports events patch]}
        (capture model target-fixtures (:effect candidate) (:cue candidate) source guard? times)
        slot #(get-in patch [:by-id %1 :compiled-channels %2 :coarse])
        selected (mapv #(slot % :red) ids)
        values (mapv (fn [packet]
                       (let [bytes (mapv #(get-in packet %) selected)]
                         (require! (apply = bytes) {:target-red bytes})
                         (first bytes))) packets)
        bystanders (mapv #(get-in % (slot bystander :blue)) packets)
        rises (high-rises values)
        capacity (capacity/prepare patch)
        capacity-share (/ (reduce + (map #(get-in capacity [:source-capacities % :relative-capacity]) ids))
                          (:relative-capacity capacity))]
    {:packets packets :values values :bystander bystanders :reports reports :events events
     :rises-ms rises :peak-hz (peak-rate rises) :capacity-share capacity-share
     :held-packets (count (filter :held-heads reports))}))

(let [model (assoc (control/new-show) :rig {:fixtures target-fixtures})
      groups {:small [(first target-ids)] :large (pop target-ids)}
      requests (update-vals groups #(substitution/candidates model (assoc (request slow-source %) :target-frame-rate frame-rate)))
      candidates (update-vals requests #(first (:candidates %)))
      known-fast (substitution/candidates model (assoc (request fast-source (:small groups)) :target-frame-rate frame-rate))
      unknown-fast (substitution/candidates model (request fast-source (:small groups)))
      output-dir (first *command-line-args*)]
  (prn {:translation (update-vals requests #(select-keys % [:default :reason :rejected]))})
  (doseq [[key candidate] candidates]
    (require! (= :dimmer-pulse (:id candidate)) {:arm key :result (get requests key)})
    (require! (= (set (get groups key)) (set (keys (:predicted-look candidate)))) {:arm key :candidate candidate})
    (require! (= [10.0 :frame-quantized] ((juxt :pulse-rate-hz #(get-in % [:delivery :status])) (first (:report candidate))))
              {:arm key :report (:report candidate)}))
  (require! (= :insufficient-frame-rate (get-in known-fast [:rejected 0 :reason])) {:fast known-fast})
  (require! (nil? (:default known-fast)) {:fast known-fast})
  (require! (= :unknown-frame-rate (get-in unknown-fast [:candidates 0 :report 0 :delivery :status])) {:fast unknown-fast})
  (let [source-packets {:positive (sample-source slow-source) :fast (sample-source fast-source)}
        model (add-cue model ambient-effect ambient-cue)
        runs (assoc (into (array-map)
                          (map (fn [[arm size source guard?]]
                                 [arm (capture-target model (get candidates size) (get groups size) source guard?)]))
                          [[:small-off :small agent false]
                           [:small-on :small agent true]
                           [:large-off :large agent false]
                           [:large-on :large agent true]
                           [:large-operator :large operator true]])
                    :fast-unknown-off (capture-target model (first (:candidates unknown-fast)) (:small groups) agent false))
        {:keys [small-off small-on large-off large-on large-operator]} runs]
    (require! (= (:packets small-off) (:packets small-on)) {:scope :small-area})
    (require! (= (:values small-off) (:values large-off)) {:scope :translation-period})
    (require! (= (:packets large-off) (:packets large-operator)) {:scope :human-control})
    (require! (= (:bystander large-off) (:bystander large-on)) {:scope :bystander})
    (require! (every? pos? (:bystander large-on)) {:scope :bystander-lit})
    (require! (= [10 10 10 3 10] (mapv :peak-hz [small-off small-on large-off large-on large-operator]))
              {:peak-rates (update-vals runs :peak-hz)})
    (require! (<= 9 (get-in runs [:fast-unknown-off :peak-hz]) 11) {:fast-alias-rate (get-in runs [:fast-unknown-off :peak-hz])})
    (require! (some #(= :flash-guard (:reason %)) (:events large-on)) {:large-on-events (:events large-on)})
    (let [summary (update-vals runs #(select-keys % [:rises-ms :peak-hz :capacity-share :held-packets :events]))]
      (doseq [[arm result] summary] (prn arm (dissoc result :rises-ms)))
      (spit (str output-dir "/summary.edn")
            (str (pr-str {:sources (update-vals source-packets #(dissoc % :packet))
                          :fast-at-40 (:rejected known-fast)
                          :fast-cadence-unknown (get-in unknown-fast [:candidates 0 :report])
                          :candidates (update-vals candidates #(select-keys % [:id :report :effect :cue :predicted-look]))
                          :runs summary}) "\n")))
    (spit (str output-dir "/packet-trace.csv")
          (str (str/join "," (into ["time_ms"] (map name) (keys runs))) "\n"
               (str/join "\n" (map (fn [i time]
                                      (str/join "," (into [time] (map #(get-in % [:values i])) (vals runs))))
                                    (range) (range 0 duration-ms frame-ms))) "\n"))
    (spit (str output-dir "/packets.edn")
          (str (pr-str {:source-packets (update-vals source-packets :packet)
                        :targets (update-vals runs #(select-keys % [:packets :bystander :reports]))})
               "\n"))))
(shutdown-agents)
