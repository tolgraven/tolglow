(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as render]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.effects :as fx]
         '[tolglow.lighting-capacity :as capacity]
         '[tolglow.registry :as registry]
         '[tolglow.show :as show])

(def frame-ms 25)
(def duration-ms 4000)
(def agent-source {:adapter :agent :session-id "capture-fixture" :run-id "pulse"})
(def operator {:adapter :push-2 :session-id "capture-fixture"})

(def ambient-ids (mapv #(keyword (str "wash-" %)) (range 2 9)))

(def ambient-effect
  (fx/effect :ambient-blue {:targets ambient-ids}
    (fx/color [0 0 0.4]) (fx/intensity 0.5)))

(def ambient-cue {:id :ambient-blue :effect-id :ambient-blue :version 1})

(defn check! [condition context]
  (when-not condition (throw (ex-info "Capture check failed" context))))

(defn add-cue [model effect cue]
  (update model :registry #(-> % (registry/publish :effects effect) (registry/publish :cues cue))))

(defn byte-at [frame [universe index]]
  (get-in frame [universe index] 0))

(defn slot [patch id attribute]
  (get-in patch [:by-id id :compiled-channels attribute :coarse]))

(defn rising [bytes]
  (into [] (keep-indexed (fn [index [before after]]
                           (when (and (<= before 127) (> after 127)) (* frame-ms (inc index))))
                        (partition 2 1 bytes))))

(defn peak-hz [rise-ms]
  (reduce max 0 (map (fn [t] (count (filter #(< (- t 1000) % (inc t)) rise-ms))) rise-ms)))

(defn launch [runtime id source]
  (show/submit! runtime :command {:op :cue/launch :cue-id id :source source
                                 :launch {:mode :persistent}}))

(defn capture [{:keys [rig effect cue ids]} guard-setting source]
  (let [packets (atom [])
        events (atom [])
        model (-> (control/new-show) (assoc :rig rig) (add-cue ambient-effect ambient-cue)
                  (add-cue effect cue))
        runtime (show/create-runtime {:model model :recovery false :workspace-options nil
                                      :worker-timeout-ms 10000 :flash-guard? (true? guard-setting)
                                      :sink {:description {:type :capture :network false}
                                             :send! (fn [universes _]
                                                      (swap! packets conj (update-vals universes
                                                                                       #(mapv (fn [x] (bit-and 255 x)) %))))}
                                      :event-admit (fn [m xs] (swap! events into xs) {:model m :deliveries []})})
        patch (render/compile-patch (:fixtures rig))
        nominal (capacity/prepare patch)
        selected (mapv #(slot patch % :red) ids)
        bystander (mapv #(slot patch % :blue) ambient-ids)]
    (try
      (let [ambient (launch runtime :ambient-blue operator)
            pulse (launch runtime (:id cue) source)
            limiting (mapv (fn [t]
                             (show/tick! runtime t)
                             (let [snapshot (show/snapshot runtime)]
                               (check! (not-any? :fault (:instances snapshot)) {:time t :case :instance-fault})
                               (boolean (get-in snapshot [:output :flash-guard :limiting?]))))
                           (range 0 duration-ms frame-ms))
            accepted (mapv #(select-keys (deref % 1000 {}) [:status :details])
                           [ambient pulse])
            red (mapv (fn [frame] (mapv (partial byte-at frame) selected)) @packets)
            blue (mapv (fn [frame] (mapv (partial byte-at frame) bystander)) @packets)
            values (mapv first red)
            rises (rising values)]
        (check! (every? #(= :accepted (:status %)) accepted) {:acks accepted :guard guard-setting})
        (check! (= (count limiting) (count red)) {:ticks (count limiting) :packets (count red)})
        (check! (every? #(apply = %) red) {:case :equal-strip-pixels})
        (check! (= 255 (reduce max values)) {:case :full-peak-in-preserved-flashes :values values})
        (check! (every? #(every? (fn [x] (pos? x)) %) (rest blue)) {:case :ambient-remains-lit})
        {:frames (count red) :selected-count (count selected)
         :capacity-share (/ (reduce + (map #(get-in nominal [:source-capacities % :relative-capacity]) ids))
                            (:relative-capacity nominal))
         :peak-bright-rises-per-second (peak-hz rises) :rises-ms rises :red-bytes values
         :bystander-blue-bytes (mapv first blue) :limiting-frames (count (filter true? limiting))
         :guard-events (into [] (comp (filter #(= :lighting/flash-guard (:type %))) (map :data)) @events)})
      (finally (show/stop! runtime)))))

(defn replay [input output]
  (let [{:keys [authored mapped]} (edn/read-string (slurp input))
        master (edn/read-string (slurp (io/file (.getParentFile (io/file input)) "master-packet-rows.edn")))
        results {:small-off (capture authored false agent-source) :small-on (capture authored true agent-source)
                 :large-off (capture mapped false agent-source) :large-on (capture mapped true agent-source)
                 :human-on (capture mapped true operator)}
        equivalent (juxt :rises-ms :red-bytes :bystander-blue-bytes)]
    (check! (= (equivalent (:small master)) (equivalent (:small-off results)) (equivalent (:small-on results)))
            {:case :small-area-passes})
    (check! (= (equivalent (:large master)) (equivalent (:large-off results)) (equivalent (:human-on results)))
            {:case :ordinary-large-pulse-is-byte-identical})
    (check! (= 3 (get-in results [:large-on :peak-bright-rises-per-second])) {:case :large-area-limited})
    (check! (= 5 (get-in results [:large-off :peak-bright-rises-per-second])) {:case :uncut-translation})
    (check! (pos? (get-in results [:large-on :limiting-frames])) {:case :limiting-projection})
    (check! (some #(= :flash-guard (:reason %)) (get-in results [:large-on :guard-events]))
            {:case :owner-event :events (get-in results [:large-on :guard-events])})
    (check! (= (get-in results [:large-off :bystander-blue-bytes]) (get-in results [:large-on :bystander-blue-bytes]))
            {:case :bystander-unmodified})
    (spit output (str (pr-str results) "\n"))
    (doseq [[arm data] results]
      (prn (assoc (select-keys data [:frames :selected-count :capacity-share :peak-bright-rises-per-second :limiting-frames])
                  :arm arm :owner-guard-events (frequencies (map :status (:guard-events data))))))))

(let [[input output] *command-line-args*]
  (replay input output))
(shutdown-agents)
