(require '[afterglow.render.frame :as render]
         '[afterglow.render.ir :as ir]
         '[afterglow.sync.session :as session]
         '[tolglow.connections :as connections]
         '[tolglow.bench-show :as bench]
         '[tolglow.show :as show]
         '[afterglow.sync :as sync]
         '[afterglow.runtime.reuse :as reuse]
         '[tolglow.compiler :as compiler]
         '[tolglow.compiler.batch :as batch]
         '[tolglow.showcase :as showcase]
         '[tolglow.showcase.looks :as looks])

(defn nodes [expression]
  (tree-seq #(and (map? %) (vector? (:args %))) :args expression))

(def archived-gate
  {:op :floor :args [{:op :add :args [{:op :fract :args [{:op :divide :args [{:op :beat :clock :absolute} {:op :const :value 2.0}]}]} {:op :const :value 0.5}]}]})

(defn expressions [definition]
  (keep :expression (:outputs (compiler/compile-plan definition))))

(def strobe-gate
  (let [constant (fn [value] {:op :const :value value})
        argument (fn [key] {:op :param :key key :type :number})
        node (fn [op & args] {:op op :args (vec args)})
        phase (node :fract (node :multiply {:op :beat :clock :absolute} (argument :rate)))]
    (node :floor (node :clamp (node :add (constant 1.0) (node :subtract (argument :duty) phase))
                       (constant 0.0) (constant 1.0)))))

(defn rewrite [root needle value]
  (cond
    (.equals ^Object needle root) {:op :const :value value}
    (vector? (:args root)) (update root :args #(mapv (fn [x] (rewrite x needle value)) %))
    :else root))

(defn matches? [needle expressions]
  (boolean (some #(.equals ^Object needle %) (mapcat nodes expressions))))

(defn program-audit [model]
  (let [fixtures (get-in model [:rig :fixtures])
        definitions (sort-by :id (vals (get-in model [:registry :effects])))
        source (some #(when (= :color (:attribute %)) (:expression %)) (:outputs (compiler/compile-plan looks/strobe)))
        registers (ir/compile-batch {:color source})]
    {:fixtures (count fixtures)
     :strobe-field-program {:constant-instructions (count (:constant-fields registers))
                            :per-head-instructions (count (:per-head registers))
                            :coordinates (count (filter #(#{[:position] [:surface-uv]} %) (ir/input-paths source)))}
     :definitions (count definitions)
     :archived-gate-ids (into [] (comp (filter #(matches? archived-gate (expressions %))) (map :id)) definitions)
     :strobe-gate-ids (into [] (comp (filter #(matches? strobe-gate (expressions %))) (map :id)) definitions)
     :strobe-gate strobe-gate
     :selected (mapv (fn [definition]
                       (let [plan (compiler/compile-plan definition)
                             program (batch/compile-effect definition fixtures {:bind-pure reuse/evaluator})]
                         {:id (:id definition)
                          :backend (:backend (meta program))
                          :arithmetic-integer-keys (into [] (keep (fn [[id schema]] (when (= :integer (:type schema)) id))) (:schemas plan))
                          :clock-and-parameter-paths (mapv #(ir/input-paths %) (expressions definition))
                          :coordinate-samples (:coordinate-samples (meta program))}))
                     (filter #(#{:strobe :run :matrix-chase} (:id %)) definitions))}))

(def group-var (ns-resolve 'tolglow.compiler.batch 'output-groups))

(defn groups-for [ordinary mode receipt]
  (fn [outputs {:keys [prepare-group bind-pure] :as options}]
    (let [edited (fn [value] (mapv #(update % :expression rewrite strobe-gate value) outputs))
          low-outputs (edited 0.0)
          candidate? (and bind-pure (nil? prepare-group) (matches? strobe-gate (map :expression outputs))
                          (every? #(#{:params :position :surface-uv} (first %))
                                  (mapcat (comp ir/input-paths :expression) low-outputs)))]
      (if-not candidate?
        (ordinary outputs options)
        (let [choose (ir/compile-expression strobe-gate)
              counted (fn [endpoint]
                        (assoc options :bind-pure
                               (fn [declaration calculate]
                                 (if (and (:shared-outputs? declaration)
                                          (if (= :ordinary endpoint) (some #{[:beat]} (:inputs declaration))
                                              (some #{[:params :level]} (:inputs declaration))))
                                   (bind-pure declaration (fn [inputs]
                                                            (swap! receipt update-in [:builds endpoint] (fnil inc 0))
                                                            (calculate inputs)))
                                   (bind-pure declaration calculate)))))
              groups (ordinary outputs (counted :ordinary))
              low (when (= mode :candidate) (ordinary low-outputs (counted :low)))
              high (when (= mode :candidate) (ordinary (edited 1.0) (counted :high)))]
          (mapv (fn [i plain]
                  (if-not (matches? strobe-gate (vals (:expressions plain)))
                    plain
                    (assoc plain :evaluate
                           (fn [env]
                             (let [value (choose env)
                                   selected (if (= mode :candidate)
                                              (condp = value 0.0 (nth low i) 1.0 (nth high i) plain)
                                              plain)]
                               (swap! receipt update :calls (fnil conj [])
                                      [(:time-ms env) (:beat env) value
                                       (select-keys (:params env) [:level :duty :rate :lightness]) (count (:target-ids plain))])
                               ((:evaluate selected) env))))))
                (range) groups))))))

(defn verify! [truth message context]
  (when-not truth (throw (ex-info message context))))

(defn intent-tick [runtime sink clock events time-ms]
  (vreset! clock (double time-ms))
  (vreset! (:latest sink) [])
  (let [receipts (mapv (fn [[kind event]] (show/submit! runtime kind event)) events)
        _ (show/tick! runtime time-ms)
        {:keys [model status output]} @(:state runtime)
        replies (mapv #(deref % 3000 {:status :timeout}) receipts)]
    (verify! (every? #(= :accepted (:status %)) replies) "An owner command was not accepted" {:replies replies})
    (verify! (seq @(:latest sink)) "Capture sink received no packets" {:time-ms time-ms})
    (verify! (and (nil? (:error status)) (nil? (:output-error status)) (not-any? :fault (vals (:instances model))))
             "Owner reported an error" {:status status :faults (keep :fault (vals (:instances model)))})
    {:model model :intents (:last-intents status) :receipts replies :packets @(:latest sink)
     :retained (set (show/retained-pure-bindings runtime))
     :presentation @(:presentation-clock runtime)
     :preview (when-let [compact (:compact output)]
                (render/project-compact compact (range (count (get-in model [:rig :fixtures])))))}))

(defn issue [id command]
  [:command (assoc command :command-id (str "periodic-509/" (name id)))])

(defn instance-id [frame id]
  (some #(when (= id (:cue-id %)) (:id %)) (vals (get-in frame [:model :instances]))))

(defn frame-run [mode]
  (let [receipt (atom {}) clock (volatile! 0.0) sink (bench/capture-sink)
        model (update (showcase/model) :registry tolglow.registry/publish :cues
                      (assoc (get-in (showcase/model) [:registry :cues :strobe]) :id :second-strobe :priority 82))]
    (with-redefs-fn {group-var (groups-for @group-var mode receipt)}
      (fn []
        (let [runtime (show/create-runtime {:model model :workspace-options nil :recovery false :sink sink
                                            :serial-effects? true :physical-now-ms #(deref clock)})
              manager (connections/sync (:connections runtime))
              stamp! (fn [beat at bpm discontinuity?]
                       (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms at
                                                          :beat beat :bpm bpm :playing? true :confidence 1
                                                          :discontinuity? discontinuity?}))
              frame (fn [label beat at bpm events]
                      (stamp! beat at bpm (= label :seek))
                      (let [previous-builds (:builds @receipt)
                            previous-calls (count (:calls @receipt))
                            result (intent-tick runtime sink clock events at)]
                        (assoc result :label label
                               :builds (merge-with - (:builds @receipt) (or previous-builds {}))
                               :calls (vec (drop previous-calls (:calls @receipt))))))
              launch (fn [id cue params]
                       (issue id {:op :cue/launch :cue-id cue
                                  :launch (cond-> {:params params}
                                            (= cue :second-strobe) (assoc :targets [:tube-1-head-1 :tube-2-head-1])
                                            (= cue :rolling-volume) (assoc :targets tolglow.showcase.rig/tubes))}))]
          (try
            (sync/select-source! manager :midi-clock)
            (let [start (frame :start 0.02 25 120 [(launch :first :strobe {}) (launch :volume :rolling-volume {})
                                                   (launch :chase :riser-chase {})])
                  low (frame :low 0.16 75 120 [])
                  again (frame :again 0.26 125 120 [])
                  reverse (frame :reverse 0.20 150 120 [])
                  second (frame :second 0.28 175 120 [(launch :second :second-strobe {:rate 2.0 :level 0.2})])
                  strobe (instance-id start :strobe)
                  knob (frame :knob 0.53 220 93 [(issue :knob {:op :param/set :instance-id strobe :param :level :value 0.35})])
                  changed (frame :registry 0.79 270 93 [(issue :registry {:op :registry/publish :kind :effects
                                        :definition (-> looks/strobe (assoc :version 2)
                                                        (update :outputs #(mapv (fn [output]
                                                                                    (if (= :color (:attribute output))
                                                                                      (update output :value (fn [value] (tolglow.effects/multiply value 0.5)))
                                                                                      output)) %)))})])
                  accepted (frame :registry-commit 0.81 295 93 [])
                  rig (get-in accepted [:model :rig])
                  fixture (get-in rig [:fixtures 0])
                  repatched (frame :repatch 1.03 350 93 [[:rig (assoc-in rig [:fixtures 0]
                                                                      (assoc fixture :position [1.2 2.3 3.4] :universe 200))]])
                  after-repatch (frame :repatch-commit 1.27 400 93 [])
                  seek (frame :seek 0.42 450 93 [])
                  restart (frame :restart 0.55 500 93 [(issue :restart {:op :show/restart})])
                  fresh (frame :fresh 0.76 550 93 [(launch :fresh :strobe {})])
                  final (frame :release 1.00 600 93 [(issue :release {:op :instance/end :instance-id (instance-id fresh :strobe)})])]
              {:frames [start low again reverse second knob changed accepted repatched after-repatch seek restart fresh final]
               :receipt @receipt})
            (finally (show/stop! runtime))))))))

(defn digest-packets [frames]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (doseq [^bytes packet (mapcat :packets frames)] (.update digest packet))
    (.formatHex (java.util.HexFormat/of) (.digest digest))))

(defn verify-frame-run []
  (let [a (frame-run :ordinary) b (frame-run :candidate) frames (:frames b)]
    (doseq [[reference candidate] (map vector (:frames a) frames)]
      (bench/check! reference candidate)
      (verify! (= (:preview reference) (:preview candidate)) "Compact projections differ" {:label (:label candidate)})
      (verify! (= (:receipts reference) (:receipts candidate)) "Command receipts differ" {:label (:label candidate)}))
    (let [by-label (into {} (map (juxt :label identity)) frames)]
      (verify! (and (> (get-in by-label [:again :model :transport :beat])
                       (get-in by-label [:reverse :model :transport :beat]))
                    (> (get-in by-label [:reverse :presentation]) (get-in by-label [:again :presentation])))
               "Reverse phase correction did not reach the owner" {})
      (verify! (= #{0.2 1.0} (set (map #(get (nth % 3) :level) (get-in by-label [:second :calls]))))
               "Two simultaneous, distinct resolved inputs were not observed" {})
      (verify! (= #{2} (into #{} (keep (fn [id] (get-in by-label [:repatch-commit :model :instances id :definition :version])))
                                 (keep #(instance-id (:repatch-commit by-label) %) [:strobe :second-strobe])))
               "The successor did not reach both instances" {:instances (get-in by-label [:repatch-commit :model :instances])})
      (verify! (= 200 (get-in by-label [:repatch :model :rig :fixtures 0 :universe])) "Repatch was not observed" {})
      (verify! (> (get-in by-label [:restart :model :epoch]) (get-in by-label [:seek :model :epoch])) "Epoch did not advance" {})
      (verify! (empty? (get-in by-label [:restart :retained])) "Restart retained retired arrays" {})
      (verify! (empty? (get-in by-label [:release :retained])) "Release retained retired arrays" {}))
    {:frames (count frames) :packets (reduce + (map #(count (:packets %)) frames))
     :command-receipts (reduce + (map #(count (:receipts %)) frames))
     :ordered-intents (reduce + (map #(count (:intents %)) frames))
     :packet-sha256 (digest-packets frames)
     :reference-builds (get-in a [:receipt :builds]) :candidate-builds (get-in b [:receipt :builds])
     :events (mapv (fn [{:keys [model retained calls] :as frame}]
                    (assoc (select-keys frame [:label :builds :presentation])
                           :beat (get-in model [:transport :beat]) :epoch (:epoch model)
                           :versions (into {} (map (juxt :cue-id (comp :version :definition))) (vals (:instances model)))
                           :intent-count (count (:intents frame))
                           :retained (count retained) :calls calls)) frames)}))

(defn showcase-run [mode]
  (let [receipt (atom {})]
    (let [result (with-redefs-fn {group-var (groups-for @group-var mode receipt)} showcase/replay)]
      {:result result :receipt @receipt})))

(defn verify-showcase []
  (let [{a :result a-calls :receipt} (showcase-run :ordinary)
        {b :result b-calls :receipt} (showcase-run :candidate)
        calls (:calls a-calls)]
    (verify! (= a b) "Showcase replay diverged" {:frames-a (count (:dmx a)) :frames-b (count (:dmx b))})
    (verify! (and (seq calls) (= calls (:calls b-calls))) "Showcase did not run the same gate inputs" {})
    {:frames (count (:dmx a)) :universes (reduce + (map #(count (:universes %)) (:dmx a)))
     :gate-calls (count calls) :gate-target-counts (frequencies (map peek calls))
     :beat-window [(apply min (map second calls)) (apply max (map second calls))]
     :distinct-field-params (count (distinct (map #(select-keys (nth % 3) [:level :lightness]) calls)))
     :ordinary-builds (:builds a-calls) :candidate-builds (:builds b-calls)}))

(try
  (case (first *command-line-args*)
    "showcase" (prn (verify-showcase))
    "frame" (prn (verify-frame-run))
    "all" (do (prn (program-audit (showcase/model)))
              (flush)
              (let [edited (try (verify-frame-run) (catch Exception error error))]
                (prn (if (instance? Exception edited) {:edited-replay-error (ex-message edited) :data (ex-data edited)} edited))
                (flush)
                (prn (verify-showcase))
                (when (instance? Exception edited) (throw edited))))
    (prn (program-audit (showcase/model))))
  (finally (shutdown-agents)))
