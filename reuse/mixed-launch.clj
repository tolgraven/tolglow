(load-file (str (.getParent (.getParentFile (java.io.File. *file*))) "/profile.clj"))
(require '[clojure.java.io :as io])
(def scratch (.getParent (io/file *file*)))
(load-file (str scratch "/../capture-baseline.clj"))

(def stock-launch @#'model/launch-instance)
(def stock-advance @#'timing/advance)
(def ^:dynamic *template* nil)
(def ^:dynamic *hits* nil)
(def ignored-launch-fields #{:targets :selector})

(defn static-fields-match? [old-launch launch]
  (and (= (- (count old-launch) (if (contains? old-launch :selector) 1 0))
          (- (count launch) (if (contains? launch :selector) 1 0)))
       (reduce-kv (fn [matched? key value]
                    (if (or (ignored-launch-fields key)
                            (and (contains? launch key) (identical? value (get launch key))))
                      matched?
                      (reduced false)))
                  true old-launch)))

(defn install-instance [model command launch template]
  (let [epoch (:epoch model)
        next-id (loop [candidate (inc (get-in model [:control :next-instance]))]
                  (if (contains? (:instances model) (str epoch ":" candidate))
                    (recur (inc candidate)) candidate))
        id (str epoch ":" next-id)
        instance (cond-> (assoc template :id id :order (get-in model [:control :next-order])
                                :source (:source command) :targets (:targets launch))
                   (:gesture-id command) (assoc :gesture-id (:gesture-id command)))]
    {:model (-> model (assoc-in [:instances id] instance)
                (assoc-in [:control :next-instance] next-id)
                (update-in [:control :next-order] inc))
     :events [{:type :instance/launched :instance instance}]
     :result {:instance-id id}}))

(defn reuse-launch [model command cue effect]
  (let [launch (:launch command)
        targets (:targets launch)
        transport (:transport model)
        time (:time-ms command)]
    (if (and *template* (map? launch) (vector? targets) (= 1 (count targets))
             (#'model/identifier? (nth targets 0)))
      (let [cached @*template*]
        (if (and cached
                 (identical? transport (:transport cached))
                 (identical? cue (:cue cached))
                 (identical? effect (:effect cached))
                 (identical? time (:time cached))
                 (>= time (:time-ms model))
                 (static-fields-match? (:launch cached) launch))
          (do (when *hits* (vswap! *hits* inc))
              (install-instance model command launch (:instance cached)))
          (let [{:keys [result] :as launched} (stock-launch model command cue effect)
                instance (get-in launched [:model :instances (:instance-id result)])]
            (vreset! *template* {:transport transport :cue cue :effect effect :time time :launch launch
                                 :instance (dissoc instance :id :order :source :targets :gesture-id)})
            launched)))
      (stock-launch model command cue effect))))

(defn advance-with-templates [model & args]
  (if (>= (count (get-in model [:control :tolglow.cue-timing/queue :state :pending])) 2)
    (binding [*template* (volatile! nil)]
      (apply stock-advance model args))
    (apply stock-advance model args)))

(defn replay [{:keys [inputs prepared committed expected]}]
  (let [installed (volatile! 0)
        start-alloc (.getCurrentThreadAllocatedBytes threads)
        start-cpu (.getCurrentThreadCpuTime threads)
        result (binding [spatial/*prepared-launches* {:lookup prepared :outcome (fn [_ outcome]
                                                                                 (assert (= outcome :installed))
                                                                                 (vswap! installed inc))}
                         aim/*committed-values* committed]
                 (apply timing/advance (conj inputs @#'show/command)))
        cpu (- (.getCurrentThreadCpuTime threads) start-cpu)
        bytes (- (.getCurrentThreadAllocatedBytes threads) start-alloc)]
    (assert (= 64 @installed))
    (assert (= expected result))
    {:cpu-ns cpu :allocated-bytes bytes}))

(def candidate-defs {#'timing/advance advance-with-templates #'model/launch-instance reuse-launch})

(defn launch-inputs [snapshot]
  (let [inputs (volatile! [])]
    (with-redefs-fn {#'model/launch-instance (fn [model command cue effect]
                                             (vswap! inputs conj [model command cue effect])
                                             (stock-launch model command cue effect))}
      #(replay snapshot))
    @inputs))

(defn identity-count [xs]
  (let [seen (java.util.IdentityHashMap.)]
    (doseq [x xs] (.put seen x true))
    (.size seen)))

(defn census [calls]
  {:calls (count calls)
   :cue-objects (identity-count (map #(nth % 2) calls))
   :definition-objects (identity-count (map #(nth % 3) calls))
   :transport-objects (identity-count (map (comp :transport first) calls))
   :time-objects (identity-count (map (comp :time-ms second) calls))
   :source-objects (identity-count (map (comp :source second) calls))
   :launch-shapes (count (into #{} (map #(apply dissoc (:launch (second %)) ignored-launch-fields)) calls))
   :targets-per-call (frequencies (map #(count (get-in (second %) [:launch :targets])) calls))})

(defn outcome [f input]
  (try (apply f input)
       (catch clojure.lang.ExceptionInfo error
         {:message (.getMessage error) :error (ex-data error)})))

(defn controls! [[model command cue effect :as initial]]
  (let [target (get-in command [:launch :targets 0])
        future-id (str (:epoch model) ":" (inc (get-in model [:control :next-instance])))
        replacement (assoc command :source {:adapter :studio :actor "related"} :gesture-id "updated")
        cases {:same-shape [model replacement cue effect]
               :different-target [model (assoc-in replacement [:launch :targets] [:distinct-head]) cue effect]
               :empty-targets [model (assoc-in command [:launch :targets] []) cue effect]
               :duplicate-targets [model (assoc-in command [:launch :targets] [target target]) cue effect]
               :invalid-target [model (assoc-in command [:launch :targets] [""]) cue effect]
               :unresolved-selector [model (update command :launch #(assoc (dissoc % :targets) :selector {:fixture-ids [target]})) cue effect]
               :new-launch-params [model (assoc-in command [:launch :params] {:level 0.2}) cue effect]
               :new-cue-params [model command (assoc cue :params {:level 0.4}) effect]
               :new-definition [model command cue (assoc-in effect [:params :level :default] 0.3)]
               :earlier-time [model (assoc command :time-ms (dec (:time-ms model))) cue effect]
               :different-number-class [model (update command :time-ms long) cue effect]
               :transport-seek [ (update-in model [:transport :beat] + 8.0) command cue effect]
               :time-signature [ (assoc-in model [:transport :meter :beats-per-bar] 7/2) command cue effect]
               :different-mode [model (assoc-in command [:launch :mode] :persistent) cue effect]
               :invalid-mode [model (assoc-in command [:launch :mode] :unknown) cue effect]
               :duration [model (assoc-in command [:launch :duration] {:beats 1}) cue effect]
               :system-envelope [model (assoc-in command [:launch :system] {:attack {:beats 1/8}}) cue effect]
               :id-collision [(assoc-in model [:instances future-id] {:id future-id}) command cue effect]}]
    (doseq [[key input] cases]
      (binding [*template* (volatile! nil)]
        (assert (= (outcome stock-launch initial) (outcome reuse-launch initial)) key)
        (assert (= (outcome stock-launch input) (outcome reuse-launch input)) key)))
    (vec (sort (keys cases)))))

(def grid-state [:control :tolglow.cue-timing/queue :state])

(defn set-overrides [snapshot levels]
  (let [[model identity at leases] (:inputs snapshot)
        ids (mapv :command-id (quantization/pending (get-in model grid-state)))
        proposed (reduce (fn [model [id overrides]]
                           (assoc-in model (into grid-state [:pending id :request :command :launch :params]) overrides))
                         model (map vector ids levels))
        inputs [proposed identity at leases]
        installed (volatile! 0)
        expected (binding [spatial/*prepared-launches* {:lookup (:prepared snapshot)
                                                        :outcome (fn [_ outcome]
                                                                   (assert (= outcome :installed))
                                                                   (vswap! installed inc))}
                           aim/*committed-values* (:committed snapshot)]
                   (apply stock-advance (conj inputs @#'show/command)))]
    (assert (= 64 (count ids) @installed))
    (assert (= 64 (count (timing/fired-outcomes expected))))
    (assoc snapshot :inputs inputs :expected expected)))

(defn hit-count [snapshot]
  (let [hits (volatile! 0)]
    (binding [*hits* hits]
      (with-redefs-fn candidate-defs #(replay snapshot)))
    @hits))

(let [snapshots (capture-due-frames)
      block-overrides (mapv #(hash-map :level (/ % 4.0)) (range 4))
      controls {:blocks (vec (mapcat #(repeat 16 %) block-overrides))
                :alternating (vec (take 64 (cycle (subvec block-overrides 0 2))))
                :unique (mapv #(hash-map :level (/ % 64.0)) (range 64))}
      sample (fn [arm snapshot]
               (case arm
                 :stock (replay snapshot)
                 :reuse (with-redefs-fn candidate-defs #(replay snapshot))))]
  (doseq [[control levels] controls]
    (let [captured (mapv #(set-overrides % levels) snapshots)
          census (mapv (comp census launch-inputs) captured)
          hits (mapv hit-count captured)
          pair (fn [index]
                 (let [beat (nth captured (mod index 3))
                       order (if (even? index) [:stock :reuse] [:reuse :stock])]
                   (into {} (map #(vector % (sample % beat))) order)))]
      (dotimes [i 12] (pair i))
      (prn {:control control :census census :hits hits :paired-common-launch (mapv pair (range 30))})
      (flush))))
(shutdown-agents)
