(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as render]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.effects :as fx]
         '[tolglow.lighting-capacity :as capacity]
         '[tolglow.registry :as registry]
         '[tolglow.show :as show])

(def source-id :wash-1)
(def layout-id :large-strip)
(def frame-ms 25)
(def duration-ms 4000)
(def agent-source {:adapter :agent :session-id "capture-fixture" :run-id "pulse"})
(def operator {:adapter :push-2 :session-id "capture-fixture"})

(def source-fixtures
  (mapv (fn [index]
          (let [id (keyword (str "wash-" (inc index)))]
            {:id id :fixture-id id :position [(double index) 1.0 0.0]
             :universe 1 :address (+ 1 (* 3 index)) :footprint 3
             :channels {:red 1 :green 2 :blue 3}}))
        (range 8)))

(def layout {:id layout-id :group layout-id :shape :path :color-layout :rgb
             :points [[0 1 1] [8 1 1]] :pixels 32 :universe 2 :address 1})

(def authored-effect
  (fx/effect :capture-pulse {:targets [source-id]}
    (fx/color [1 1 1] {:targets [source-id]})
    (fx/intensity (fx/pulse {:period {:ms 200} :phase 0.5}) {:targets [source-id]})))

(def authored-cue
  {:id :capture-pulse :version 1 :effect-id :capture-pulse :effect-version 1
   :selector {:fixture-ids [source-id]}})

(def ambient-ids (mapv :id (rest source-fixtures)))

(def ambient-effect
  (fx/effect :ambient-blue {:targets ambient-ids}
    (fx/color [0 0 0.4]) (fx/intensity 0.5)))

(def ambient-cue {:id :ambient-blue :effect-id :ambient-blue :version 1})

(defn check! [condition context]
  (when-not condition (throw (ex-info "Capture check failed" context))))

(defn add-cue [model effect cue]
  (update model :registry #(-> % (registry/publish :effects effect) (registry/publish :cues cue))))

(defn prepare [path]
  (let [materialize (requiring-resolve 'tolglow.rig.pixel-layout/materialize)
        candidates (requiring-resolve 'tolglow.rig.capability-substitution/candidates)
        target-rig (materialize {:fixtures (vec (rest source-fixtures)) :pixel-layouts [layout]})
        target-model (assoc (control/new-show) :rig target-rig)
        request {:attribute :density :source-heads [(first source-fixtures)]
                 :target-layouts {source-id layout-id} :effect authored-effect :cue authored-cue}
        result (candidates target-model request)
        translated (first (:candidates result))
        strobe (candidates target-model (assoc request :attribute :strobe))
        strip-ids (:target-ids (first (:report translated)))]
    (check! (= [:blocks 32] [(:id translated) (count strip-ids)]) {:density-result result})
    (check! (= (mapv #(dissoc % :targets) (:outputs authored-effect))
               (mapv #(dissoc % :targets) (get-in translated [:effect :outputs])))
            {:case :preserved-pulse})
    (check! (= :unsupported-attribute (:reason strobe)) {:case :xr8 :result strobe})
    (spit path (pr-str {:authored {:rig {:fixtures source-fixtures} :effect authored-effect
                                   :cue authored-cue :ids [source-id]}
                        :mapped {:rig target-rig :effect (:effect translated) :cue (:cue translated)
                                 :ids strip-ids}
                        :translation {:id :blocks :report (:report translated)
                                      :same-authored-writes true :strobe-dispatch (:reason strobe)}}))
    (prn {:translation :blocks :source-heads 1 :mapped-heads (count strip-ids)
          :authored-writes-match true :strobe-dispatch (:reason strobe)})))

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

(defn capture [{:keys [rig effect cue ids]} guard-setting]
  (let [packets (atom [])
        events (atom [])
        model (-> (control/new-show) (assoc :rig rig) (add-cue ambient-effect ambient-cue)
                  (add-cue effect cue))
        runtime (show/create-runtime {:model model :recovery false :workspace-options nil
                                      :worker-timeout-ms 10000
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
      (let [setting (when (some? guard-setting)
                      (show/submit! runtime :settings {:scope :flash-guard :values {:enabled? guard-setting}
                                                       :source {:adapter :studio :session-id "capture-fixture"}}))
            ambient (launch runtime :ambient-blue operator)
            pulse (launch runtime (:id cue) agent-source)
            limiting (mapv (fn [t]
                             (show/tick! runtime t)
                             (let [snapshot (show/snapshot runtime)]
                               (check! (not-any? :fault (:instances snapshot)) {:time t :case :instance-fault})
                               (boolean (get-in snapshot [:output :flash-guard :limiting?]))))
                           (range 0 duration-ms frame-ms))
            accepted (mapv #(select-keys (deref % 1000 {}) [:status :details])
                           (cond-> [ambient pulse] setting (conj setting)))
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

(defn replay [mode input output]
  (let [{:keys [authored mapped]} (edn/read-string (slurp input))
        archived? (= mode "archive")
        results (if archived?
                  {:small-off (capture authored false) :small-on (capture authored true)
                   :large-off (capture mapped false) :large-on (capture mapped true)}
                  {:small (capture authored nil) :large (capture mapped nil)})
        equivalent (juxt :rises-ms :red-bytes :bystander-blue-bytes)]
    (if archived?
      (let [master (edn/read-string (slurp (io/file (.getParentFile (io/file input)) "master-packet-rows.edn")))]
        (check! (= (equivalent (:small master)) (equivalent (:small-off results))) {:case :master-matches-archive-small-control})
        (check! (= (equivalent (:large master)) (equivalent (:large-off results))) {:case :master-matches-archive-large-control})
        (check! (= (equivalent (:small-off results)) (equivalent (:small-on results))) {:case :small-area-passes})
        (check! (zero? (get-in results [:small-on :limiting-frames])) {:case :small-area-no-holds})
        (check! (= 5 (get-in results [:large-off :peak-bright-rises-per-second])) {:case :uncut-translation})
        (check! (<= 1 (get-in results [:large-on :peak-bright-rises-per-second]) 3) {:case :large-area-limited})
        (check! (pos? (get-in results [:large-on :limiting-frames])) {:case :limiting-projection})
        (check! (some #(= :flash-guard (:reason %)) (get-in results [:large-on :guard-events]))
                {:case :owner-event :events (get-in results [:large-on :guard-events])})
        (check! (= (get-in results [:large-off :bystander-blue-bytes]) (get-in results [:large-on :bystander-blue-bytes]))
                {:case :bystander-unmodified}))
      (do
        (check! (= (equivalent (:small results)) (equivalent (:large results))) {:case :master-mapping-keeps-pulse})
        (check! (= 5 (get-in results [:large :peak-bright-rises-per-second])) {:case :master-no-clip})
        (check! (empty? (get-in results [:large :guard-events])) {:case :master-no-guard-event})))
    (spit output (pr-str results))
    (doseq [[arm data] results]
      (prn (assoc (select-keys data [:frames :selected-count :capacity-share :peak-bright-rises-per-second :limiting-frames])
                  :arm arm :owner-guard-events (frequencies (map :status (:guard-events data))))))))

(let [[mode input output] *command-line-args*]
  (when (= mode "master") (prepare input))
  (replay mode input output))
(shutdown-agents)
