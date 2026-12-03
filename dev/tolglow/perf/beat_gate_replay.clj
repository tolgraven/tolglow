(ns tolglow.perf.beat-gate-replay
  "Capture-only proof of two-outcome effect-field reuse through the show owner."
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as render]
            [afterglow.render.ir :as ir]
            [afterglow.sync.session :as session]
            [tolglow.bench-show :as bench]
            [tolglow.compiler.batch]
            [tolglow.show :as show])
  (:import [java.security MessageDigest]
           [java.util Arrays HexFormat]))

(defn- node [op & args] {:op op :args (vec args)})

(defn- constant [value] {:op :const :value value})

(def ^:private gate
  (node :floor (node :add (node :fract (node :divide {:op :beat :clock :absolute} (constant 2.0)))
                     (constant 0.5))))

(def ^:private group-var (ns-resolve 'tolglow.compiler.batch 'output-groups))

(defn- replace-gate [expression endpoint]
  (cond
    (.equals ^Object gate expression) (constant endpoint)
    (vector? (:args expression)) (update expression :args #(mapv (fn [arg] (replace-gate arg endpoint)) %))
    :else expression))

(defn- reusable-input? [[root key]]
  (case root
    (:position :surface-uv) true
    :params (nil? (namespace key))
    false))

(defn- candidate-groups [ordinary trace]
  (fn [outputs prepare-group bind-pure]
    (let [literal-outputs (fn [endpoint] (mapv #(update % :expression replace-gate endpoint) outputs))
          low (literal-outputs 0.0)
          eligible? (and bind-pure (nil? prepare-group) (not= low outputs)
                         (every? reusable-input? (mapcat (comp ir/input-paths :expression) low)))]
      (if-not eligible?
        (ordinary outputs prepare-group bind-pure)
        (let [choose (ir/compile-expression gate)
              reference (ordinary outputs nil bind-pure)
              low (ordinary low nil bind-pure)
              high (ordinary (literal-outputs 1.0) nil bind-pure)]
          (mapv (fn [plain a b]
                  (assoc plain :evaluate
                         (fn [env]
                           (let [beat (:beat env)]
                             (if (and (or (double? beat) (float? beat)) (Double/isFinite (double beat)))
                               (let [high? (= 1.0 (choose env))]
                                 (when trace
                                   (swap! trace conj {:beat beat :time-ms (:time-ms env) :high? high?
                                                      :level (get-in env [:params :level])}))
                                 ((:evaluate (if high? b a)) env))
                               ((:evaluate plain) env))))))
                reference low high))))))

(defn- fixtures [pixels]
  (mapv (fn [i] {:id (str "p-" i) :universe (inc (quot i 128)) :address (inc (* 4 (mod i 128)))
                  :position [(* 0.05 i) 0.0 0.0] :channels {:red 1 :green 2 :blue 3 :white 4}})
        (range pixels)))

(defn- effect [forecast?]
  (cond-> {:id :beat-gated :version 1
           :params {:level {:type :number :default 0.6 :bounds [0.0 1.0]}}
           :outputs {:color (node :vec3 (node :multiply gate {:op :param :key :level}
                                               (node :add (constant 0.7)
                                                     (node :multiply (constant 0.1) (node :sin {:op :position :axis :x}))))
                                  (constant 0.1) (constant 0.25))}}
    forecast? (assoc :keyframes {:interval {:beats 0.75}})))

(defn- show-model [rig forecast?]
  (-> (control/new-show {:show-id "two-beat-capture" :rig {:fixtures rig}})
      (bench/command :publish {:op :registry/publish :kind :effects :definition (effect forecast?)})
      (bench/command :cue {:op :cue/put :cue {:id :beat-gated :effect-id :beat-gated}})))

(defn- host [rig forecast? batch?]
  (let [model (show-model rig forecast?)
        clock (volatile! 0.0)
        sink (bench/capture-sink)]
    {:clock clock :sink sink
     :runtime (show/create-runtime {:model model :workspace-options nil :recovery false :sink sink
                                    :workers 1 :worker-timeout-ms 10000 :batch? batch?
                                    :adaptive-keyframes {:enabled? false} :physical-now-ms #(deref clock)})}))

(defn- commands [model i]
  (let [id (:id (first (vals (:instances model))))]
    (case i
      0 [[:command {:op :cue/launch :cue-id :beat-gated}]]
      15 [[:command {:op :param/set :instance-id id :param :level :value 0.35}]]
      21 [[:command {:op :transport/set :transport {:bpm 93.0}}]]
      25 [[:command {:op :master/set :value 0.72}]]
      30 [[:rig (-> (:rig model) (assoc-in [:fixtures 0 :universe] 200)
                    (assoc-in [:fixtures 0 :position] [1.1 0.0 0.0]))]]
      35 [[:command {:op :blackout/set :value true}]]
      37 [[:command {:op :blackout/set :value false}]]
      44 [[:command {:op :transport/set :transport {:playing? false}}]]
      47 [[:command {:op :transport/set :transport {:playing? true}}]]
      54 [[:command {:op :show/restart}]]
      55 [[:command {:op :cue/launch :cue-id :beat-gated}]]
      61 [[:command {:op :instance/end :instance-id id}]]
      [])))

(defn- tick! [{:keys [clock sink runtime]} i]
  (let [now (* i 50.0)
        _ (vreset! clock now)
        _ (vreset! (:latest sink) [])
        queued (commands (:model @(:state runtime)) i)
        replies (mapv (fn [[type payload]]
                        (show/submit! runtime type (cond-> payload (= :command type) (assoc :command-id (str "cycle-" i)))))
                      queued)
        _ (show/tick! runtime now)
        {:keys [model status output]} @(:state runtime)
        receipts (mapv #(deref % 1000 :timeout) replies)
        packets @(:latest sink)]
    (when (or (:error status) (:output-error status) (some :fault (vals (:instances model)))
              (empty? packets) (some #(not= :accepted (:status %)) receipts))
      (throw (ex-info "Capture failed" {:tick i :status status :receipts receipts})))
    {:model model :packets packets :intents (:last-intents status) :receipts receipts
     :preview (if-let [compact (:compact output)]
                (render/project-compact compact [0 1])
                (mapv #(get (:values output) %) ["p-0" "p-1"]))}))

(defn- clock-with-seek [read-clock]
  (fn [manager now]
    (if (>= now 1350.0)
      (let [source-time (cond (< now 2200.0) now (< now 2350.0) 2200.0 :else (- now 150.0))]
        {:selected-source :ableton-link :selection-epoch 1 :follow-transport? true
         :clock {:beat (+ 5.20 (* (- source-time 1350.0) (/ 93.0 60000.0)))
                 :bpm 93.0 :playing? (not (<= 2200.0 now 2300.0))
                 :meter {:beats-per-bar 4 :bars-per-phrase 4} :source-epoch 1 :confidence 1.0}})
      (read-clock manager now))))

(defn- run-arm [rig forecast? batch? candidate?]
  (let [ordinary @group-var
        selection (atom [])
        evaluations (atom [])
        run ir/evaluate-batch
        group (if candidate? (candidate-groups ordinary selection) ordinary)]
    (with-redefs-fn {group-var group
                     #'session/clock-at (clock-with-seek session/clock-at)
                     #'ir/evaluate-batch (fn [plan env positions & args]
                                           (swap! evaluations conj (select-keys env [:beat :params]))
                                           (apply run plan env positions args))}
      (fn []
        (let [show (host rig forecast? batch?)
              runtime (:runtime show)]
          (try
            {:frames (mapv (fn [i]
                             (reset! selection [])
                             (reset! evaluations [])
                             (assoc (tick! show i) :gate-calls @selection :field-builds (count @evaluations)
                                    :retained (count (show/retained-pure-bindings runtime))))
                           (range 66))
             :retained-at-end (count (show/retained-pure-bindings runtime))}
            (finally (show/stop! runtime))))))))

(defn- verify! [pixels forecast?]
  (let [rig (fixtures pixels)
        reference (run-arm rig forecast? true false)
        candidate (run-arm rig forecast? true true)
        scalar (run-arm rig forecast? false false)
        digest (MessageDigest/getInstance "SHA-256")
        packet-count (volatile! 0)
        witnesses (into [] (mapcat :gate-calls) (:frames candidate))]
    (doseq [[index a b c] (map vector (range) (:frames reference) (:frames candidate) (:frames scalar))]
      (bench/check! a b)
      (when-not (and (= (:receipts a) (:receipts b) (:receipts c))
                     (= (count (:packets a)) (count (:packets c)))
                     (every? true? (map #(Arrays/equals ^bytes %1 ^bytes %2) (:packets a) (:packets c))))
        (throw (ex-info "Capture differs from scalar reference" {:frame index})))
      (vswap! packet-count + (count (:packets a)))
      (doseq [^bytes packet (:packets a)] (.update digest packet)))
    (let [builds #(reduce + (map :field-builds (:frames %)))
          frames (:frames candidate)
          epoch-at (fn [i] (get-in frames [i :model :epoch]))
          transition (fn [i]
                       (let [at (* i 50.0)
                             calls (get-in frames [i :gate-calls])]
                         {:field-builds (get-in frames [i :field-builds])
                          :current (mapv (juxt :beat :high? :level) (filter #(= at (:time-ms %)) calls))
                          :future (mapv (juxt :beat :high? :level) (filter #(> (:time-ms %) at) calls))}))
          transitions {:knob (transition 15) :phase-seek (transition 27) :repatch (transition 30)}
          future (into [] (comp (map-indexed vector)
                               (mapcat (fn [[i frame]] (filter #(> (:time-ms %) (* i 50.0)) (:gate-calls frame)))))
                       (:frames candidate))]
      (when-not (and (< (builds candidate) (builds reference))
                     (= #{true false} (set (map :high? witnesses)))
                     (some #(= 0.35 (:level %)) witnesses)
                     (pos? (get-in transitions [:knob :field-builds]))
                     (or (seq (get-in transitions [:phase-seek :current]))
                         (seq (get-in transitions [:phase-seek :future])))
                     (or (not forecast?) (seq (get-in transitions [:knob :future])))
                     (> (epoch-at 54) (epoch-at 53))
                     (zero? (get-in frames [54 :retained]))
                     (zero? (:retained-at-end candidate))
                     (if forecast? (seq future) (empty? future)))
        (throw (ex-info "The capture missed a required reuse or clock witness"
                        {:forecast? forecast? :candidate (builds candidate) :reference (builds reference)
                         :witness-count (count witnesses) :future future :transitions transitions})))
      {:mode (if forecast? :authored-forecast :direct) :pixels pixels
       :matched-frames (count (:frames reference)) :matched-packets @packet-count
       :packet-sha256 (.formatHex (HexFormat/of) (.digest digest))
       :reference-batch-builds (builds reference) :candidate-batch-builds (builds candidate)
       :gate-queries (count witnesses) :future-queries (count future) :transitions transitions
       :retained-after-restart (get-in frames [54 :retained])
       :retained-after-release (:retained-at-end candidate)})))

(defn -main [& [pixel-arg]]
  (try
    (let [pixels (parse-long (or pixel-arg "128"))]
      (prn {:tolglow (bench/revision ".") :afterglow (bench/revision (or (System/getenv "AFTERGLOW_ROOT") "../afterglow"))
            :environment {:java (System/getProperty "java.version") :os (System/getProperty "os.name")}
            :lanes [(verify! pixels false) (verify! pixels true)]}))
    (finally (shutdown-agents))))
