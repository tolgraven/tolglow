(require '[afterglow.control.model :as control]
         '[afterglow.output.artnet :as artnet]
         '[clojure.test :refer [is]]
         '[tolglow.knobs :as knobs]
         '[tolglow.show :as show])
(import '[java.lang.management ManagementFactory ThreadMXBean]
        '[java.security MessageDigest]
        '[java.util HexFormat])

(def phase (first *command-line-args*))
(def side (second *command-line-args*))
(def fixture-source (slurp (nth *command-line-args* 2)))
(load-string (subs fixture-source (.indexOf fixture-source "(def ^:private dimmer-schema")
                   (.indexOf fixture-source "(defn- outcome ")))

(def command @(ns-resolve 'tolglow.show 'command-with-budget))
(def knob-id "envelope-fixture")
(def frames [185 265 345 425 505 585])
(def sizes [0 256 4096])
(def scenarios [:agent :performer :idle :inactive])
(def sizes-for (fn [scenario] (if (#{:agent :performer} scenario) sizes [0 4096])))
(def ^ThreadMXBean thread-clock (ManagementFactory/getThreadMXBean))
(def blackhole (volatile! nil))

(defn check! [condition detail]
  (when-not condition (throw (ex-info "Frozen fixture does not match" {:detail detail}))))

(defn seed [scenario]
  (let [{:keys [runtime]} (harness 4)]
    (try
      (let [selected [(launch! runtime :left) (launch! runtime :right)]
            create (command-at! runtime 50 {:op :knob/create :knob-id knob-id :name "Frozen envelope"
                                           :source repl :value 0.0
                                           :links [{:id "level" :destination {:kind :param :cue-id :wash :param :level}
                                                    :range [0.0 1.0] :envelope {:attack {:beats 1} :release {:beats 1}}}]})
            turn (case scenario
                   :agent (tool-at! runtime 125 "benchmark-agent" "frozen-agent-turn" "knob"
                                    {:op "set" :knob-id knob-id :value 1.0})
                   :performer (command-at! runtime 125 {:op :knob/set :knob-id knob-id :value 1.0
                                                        :source repl :command-id "frozen-performer-turn"})
                   nil)
            model (-> (get @(:state runtime) :model)
                      (assoc-in [:registry :cues :background] {:id :background :effect-id :wash :version 1})
                      (assoc-in [:registry :cues :quiet] {:id :quiet :effect-id :wash :version 1}))
            model (cond-> model (= :inactive scenario)
                    (assoc-in [:knobs :knobs knob-id :links 0 :destination :cue-id] :quiet))]
        (check! (= :accepted (:status create)) [:create scenario create])
        (check! (or (nil? turn) (= :accepted (:status turn))) [:turn scenario turn])
        (check! (= 2 (count (distinct selected))) [:launches selected])
        {:selected selected :model model})
      (finally (show/stop! runtime)))))

(defn extra-instance [template id order cue]
  (-> template (assoc :id id :order order :cue-id cue :phase :running)
      (assoc-in [:params :level] 0.237)))

(defn populate [{:keys [selected model]} count]
  (let [template (get-in model [:instances (first selected)])]
    (update model :instances
            (fn [instances]
              (into instances (for [i (range count)
                                    :let [id (str "unrelated-" i)]]
                                [id (extra-instance template id (+ 100 i) :background)]))))))

(defn motion [model] (get-in model [:knobs :knobs knob-id :motion "level"]))
(defn level [model id] (get-in model [:instances id :params :level]))
(defn freeze [model ms] (assoc-in model [:transport :beat] (double (/ ms 500))))
(defn advance [model ms] (knobs/advance-envelopes model ms command))
(defn params [model]
  (into (sorted-map) (map (fn [[id instance]] [id (into (sorted-map) (:params instance))])) (:instances model)))
(defn digest [value]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") (.getBytes (pr-str value) "UTF-8"))))

(defn prepare [scenario n {:keys [selected] :as seed}]
  (let [initial (populate seed n)
        pinned? (and (= side "candidate") (= scenario :agent))
        active? (#{:agent :performer} scenario)]
    (check! (= (when pinned? selected) (:admitted-targets (motion initial))) [:pins scenario n (motion initial)])
    (check! (= (boolean active?) (boolean (motion initial))) [:motion-present scenario n])
    (loop [model initial times (conj frames 645) output []]
      (if-let [ms (first times)]
        (let [before (freeze model ms)
              after (advance before ms)
              projection (knobs/projection after)
              link (get-in projection [:knobs 0 :links 0])
              on? (and active? (< ms 625))
              expected (if active? (min 1.0 (/ (- ms 125) 500.0)) 0.0)]
          (check! (nil? (:diagnostics projection)) [:advance-diagnostics scenario n ms projection])
          (check! (= (boolean on?) (boolean (:moving link))) [:project-moving scenario n ms link])
          (check! (= (when (and on? pinned?) selected) (get-in link [:moving :targets]))
                  [:projection-pins scenario n ms link])
          (check! (= (if (= scenario :inactive) :inactive :ok) (:status link)) [:status scenario n ms link])
          (check! (= (when (not= scenario :inactive) selected) (:targets link)) [:cue-targets scenario n ms link])
          (check! (every? #(< (Math/abs (- (double (level after %)) expected)) 1.0e-12) selected)
                  [:target-values scenario n ms (mapv #(level after %) selected) expected])
          (check! (every? (fn [[id i]] (or (= :wash (:cue-id i)) (= 0.237 (level after id)))) (:instances after))
                  [:unrelated-instance-write scenario n ms])
          (when-not active? (check! (= before after) [:no-op-advanced scenario n ms]))
          (let [shared-projection (if (get-in link [:moving :targets])
                                    (update-in projection [:knobs 0 :links 0 :moving] dissoc :targets)
                                    projection)
                signature {:ms ms :selected (mapv #(level after %) selected) :params (digest (params after))
                           :projection shared-projection}]
            (recur after (next times) (conj output {:before before :after after :signature signature :ms ms}))))
        {:scenario scenario :unrelated n :frames output}))))

(defn related-later [scenario {:keys [model selected]}]
  (let [new-id "later-wash"
        model (assoc-in model [:instances new-id]
                        (assoc-in (extra-instance (get-in model [:instances (first selected)]) new-id 100 :wash)
                                  [:params :level] 0.0))
        before (freeze model 345)
        link (get-in (knobs/projection before) [:knobs 0 :links 0])
        after (advance before 345)
        expected (if (and (= side "candidate") (= scenario :agent)) 0.0 0.44)]
    (check! (= (conj selected new-id) (:targets link)) [:later-targets scenario link])
    (check! (= (when (and (= side "candidate") (= scenario :agent)) selected) (get-in link [:moving :targets]))
            [:later-moving-targets scenario link])
    (check! (< (Math/abs (- expected (double (level after new-id)))) 1.0e-12)
            [:later-write scenario (level after new-id) expected])
    (prn {:side side :scenario scenario :later-instance-level (level after new-id)
          :eligible (:targets link) :moving-targets (get-in link [:moving :targets])})))

(defn execute [op {:keys [before after ms]}]
  (case op :advance (advance before ms) :project (knobs/projection after)))

(defn block [op frames repeats]
  (let [start (.getCurrentThreadCpuTime thread-clock)]
    (dotimes [_ repeats] (doseq [frame frames] (vreset! blackhole (execute op frame))))
    (let [elapsed (- (.getCurrentThreadCpuTime thread-clock) start)]
      (/ (double elapsed) (* repeats (count frames))))))

(let [seeds (into {} (map (juxt identity seed)) scenarios)
      cells (vec (for [s scenarios n (sizes-for s)] (prepare s n (seeds s))))]
  (case phase
    "parity" (do
               (doseq [cell cells] (prn (update cell :frames #(mapv :signature %))))
               (with-open [writer (clojure.java.io/writer (nth *command-line-args* 3))]
                 (binding [*out* writer]
                   (doseq [s [:agent :performer]] (related-later s (seeds s))))))
    "measure"
    (do
      (check! (.isCurrentThreadCpuTimeSupported thread-clock) :cpu-clock)
      (when-not (.isThreadCpuTimeEnabled thread-clock) (.setThreadCpuTimeEnabled thread-clock true))
      (let [ops (vec (for [{:keys [scenario unrelated frames]} cells op [:advance :project]]
                       {:scenario scenario :unrelated unrelated :op op :frames (pop frames)}))
            warm 8 reps 10 rounds 16]
        (dotimes [i warm]
          (doseq [{:keys [op frames]} (if (even? i) ops (rseq ops))] (block op frames reps)))
        (let [rows (vec (for [i (range rounds)
                              {:keys [op frames] :as row} (if (even? i) ops (rseq ops))]
                          (-> row (dissoc :frames)
                              (assoc :round i :cpu-ns-per-frame (block op frames reps)))))]
          (prn {:side side :java (System/getProperty "java.version")
                :cpu (.availableProcessors (Runtime/getRuntime)) :repeats reps :rounds rounds :warmup warm})
          (run! prn rows))))))
(shutdown-agents)
