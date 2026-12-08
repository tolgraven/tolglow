(ns tolglow.bench-reload-takeover
  "Owner tick cost and adoption latency of hot-reload takeovers (#663, #774).

  Every probe cue has a waveform bound to its level, so a revision that changes
  the level's bounds makes the candidate and last-good samples differ and the
  owner supplies `::engine/reload-fallback`. Each round publishes a revision
  of 1, 8 or 32 probes in one owner cycle, whose outcome is:

  - :accepted  the engine adopts every candidate;
  - :evaluate  every candidate divides by zero (fallback pass);
  - :output    every candidate aims its head at its own position, which the
               renderer refuses after the engine accepted it (a second
               evaluation and render; one candidate per frame).

  On the mixed rig a further case revises one effect launched once per moving
  head with its own :targets (64 programs), as spatial actions launch.

  A rig edit case moves one fixture by a centimetre with every probe, base
  cue and fan instance running (#811). With a worker the owner holds the edit
  until the new patch and every running program for the new rig are compiled
  there, then applies it; :adoption-latency-frames counts frames after the
  first until it applied.

  Each rig runs in two modes: :inline compiles new programs inside the frame,
  as before #774; :background compiles them on the show's worker and adopts
  the revision once they are ready, and folds committed models into the run
  record and phrase capture on the show's observer thread (#810), and prepares
  each quantised launch's targets and capability verdict on the show's
  preparation thread (#918; the word `unprepared` turns that off for a paired
  comparison). Frames hold a 25 ms cadence with a spin.
  Publications arrive half a frame before the owner cycle, as an operator's
  do between frames; with a worker their checks run there first (#784), and
  :ack-latency-frames counts frames any of them still waited.
  Reported per case: the publication frame, the adoption frame (first frame
  that attempts the revision), adoption latency in frames, frames until every
  instance settled, and programs compiled on the owner inside those frames.

  Rigs: the showcase with five cues and their waveforms, and the mixed
  2,048-pixel/64-head corpus of `tolglow.bench-show`. Capture sink, two
  effect workers. No network output or devices.

    bin/repl run tolglow.bench-reload-takeover [rounds] [showcase|mixed ...] [inline|background ...] [bursts] [unprepared] [lookahead] [steps] [engine-steps]
    bin/repl run tolglow.bench-reload-takeover [rounds] capture [selector-bursts]
    bin/repl run tolglow.bench-reload-takeover [rounds] alternate [selector-bursts]

  `selector-bursts` launches each burst head through a fixture-ID selector,
  which admission resolves, instead of explicit targets.
  `lookahead` admits each burst over the 4 cycles before its beat (#918) and
  reports the costliest of those cycles as :pre-beat-frame; `steps` times the
  admission steps and `engine-steps` the Afterglow engine's steps on the owner
  thread (both under :admission-steps-ms).
    lein with-profile +dev run -m tolglow.bench-reload-takeover 20

  Stage timings come from wrapping `engine/advance`, `engine/reject-output`,
  command handling and modulation sampling during the run."
  (:require [afterglow.runtime.engine :as engine]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [tolglow.bench-show :as bench]
            [tolglow.compiler.batch :as batch]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.modulation :as modulation]
            [tolglow.cue-timing :as cue-timing]
            [tolglow.show :as show]
            [tolglow.show.launch-prep :as launch-prep]
            [tolglow.showcase :as showcase]
            [tolglow.showcase.looks :as looks]
            [tolglow.showcase.rig :as rig]))

(def probes
  "Probe cues running in every measured frame; a round reloads some of them."
  32)

(def reloading [1 8 32])

(def outcomes [:accepted :evaluate :output])

(def ^:private level-binding
  ;; Outside a [0 0.5] level, so a revision with that bound samples nothing.
  {:type :lfo :waveform :sine :period {:bars 2} :phase-reference :transport :from 0.6 :to 0.9})

(defn- probe-id [i] (keyword (str "probe-" i)))

(defn- probe-effect
  "Version `version` of probe `i` on `fixture`, with level bounds [0 upper],
  rejected at `outcome` (nil or :accepted for a healthy revision)."
  [i {:keys [id position]} version upper outcome]
  (cond-> {:id (probe-id i) :version version :name (str "Probe " i) :targets [id]
           :params {:level {:type :number :default 0.5 :bounds [0.0 upper]}}
           :outputs {:dimmer {:op :param :key :level}}}
    (= :evaluate outcome)
    (-> (assoc-in [:params :divisor] {:type :number :default 0.0 :bounds [0.0 1.0]})
        (assoc-in [:outputs :dimmer] {:op :divide :args [{:op :param :key :level} {:op :param :key :divisor}]}))
    (= :output outcome)
    (assoc-in [:outputs :aim] {:op :const :value position})))

(defn- with-probes [model heads]
  (reduce (fn [model i]
            (let [id (probe-id i) head (nth heads (mod i (count heads)))]
              (-> model
                  (bench/command [id :definition] {:op :registry/publish :kind :effects
                                                   :definition (probe-effect i head 1 1.0 nil)})
                  (bench/command [id :cue] {:op :cue/put :cue {:id id :effect-id id}}))))
          model (range probes)))

(defn- showcase-rig []
  (let [positions (into {} (map (juxt :id :position)) (rig/fixtures))
        ;; The mover-orbit cue aims the movers above a probe's priority, which
        ;; would hide a probe's refused aim from the renderer: use the beams.
        heads (mapv (fn [id] {:id id :position (get positions id)}) rig/beams)
        cues [:beam-shafts :strobe :can-can :mover-orbit :wash-tide]]
    {:rig :showcase :model (with-probes (showcase/model) heads) :heads heads
     :fixtures (count (rig/fixtures))
     :base-cues (mapv (fn [cue] {:cue-id cue :sources (get looks/sources cue)}) cues)}))

(defn- mixed-rig []
  (let [{:keys [model fixtures]} (bench/corpus 2048 64)
        heads (into [] (comp (filter #(str/starts-with? (:id %) "mover-")) (map #(select-keys % [:id :position])))
                    fixtures)]
    ;; The corpus launches its four effects in the model already.
    {:rig :mixed-2048-64 :model (with-probes model heads) :heads heads :fixtures (count fixtures) :base-cues []
     ;; One more effect launched once per moving head, as spatial actions do.
     :fan-heads heads}))

(defn- request!
  "Submit one payload, tick once, and return the accepted reply."
  [rt clock type payload]
  (let [reply (show/submit! rt type payload)]
    (show/tick! rt (vswap! clock + 25))
    (let [ack (deref reply 5000 {:status :timeout})]
      (when-not (= :accepted (:status ack))
        (throw (ex-info "Benchmark request rejected" {:payload payload :ack ack})))
      ack)))

(defn- launch! [rt clock cue-id sources]
  (let [ack (request! rt clock :command {:op :cue/launch :cue-id cue-id :launch {:reload-policy :preserve-state}})
        instance-id (:instance-id ack)]
    (doseq [[param binding] sources]
      (request! rt clock :modulation-bind {:instance-id instance-id :param param :binding binding}))
    instance-id))

(def ^:dynamic *lookahead*
  "With the `lookahead` argument, the runtime admits grid launches over the 4
  owner cycles before their beat, as `show/start!` does (#918)."
  0)

(def ^:dynamic *steps*
  "With the `steps` argument, the inclusive wall time of each step under grid
  admission, per frame: where a 64-launch beat's admission goes (#940)."
  false)

(def ^:private admission-steps
  '[tolglow.cue-timing/fire tolglow.cue-timing/emit tolglow.show/command tolglow.show/command-with-budget
    tolglow.show/command* tolglow.show/hold-manual-params tolglow.show/override-ramps tolglow.show/hold-human-writes
    tolglow.budget-policy/guard-result tolglow.cue-staging/prepare-launch tolglow.cue-staging/complete-launch
    tolglow.prefabs/prepare-command tolglow.operator-owned/refusal tolglow.spatial/apply-command
    tolglow.spatial/prepared-launch tolglow.aim-paths/launch-problem tolglow.spatial.targets/resolve-command
    afterglow.control.model/apply-command afterglow.control.model/launch-instance
    afterglow.control.quantization/settle afterglow.control.quantization/tick])

(def ^:dynamic *engine-steps*
  "With the `engine-steps` argument, the inclusive wall time of each Afterglow
  engine step on the owner thread, per frame: where a beat frame's first
  frame of new instances goes (#918)."
  false)

(def ^:private engine-steps
  '[afterglow.runtime.engine/advance* afterglow.runtime.engine/activate-waiting
    afterglow.runtime.engine/frame-inputs afterglow.runtime.engine/validate-render-inputs!
    afterglow.runtime.engine/validate-instance! afterglow.runtime.engine/reload-instance
    afterglow.runtime.engine/instance-lifecycle afterglow.runtime.engine/prepare-instance
    afterglow.runtime.engine/render-definition afterglow.runtime.engine/native-layer
    afterglow.runtime.engine/descriptor afterglow.runtime.engine/prepare-isolated
    afterglow.runtime.engine/compile-isolated afterglow.runtime.engine/migrate-prepared
    afterglow.runtime.engine/evaluate-isolated afterglow.runtime.engine/attempt
    afterglow.runtime.engine/settle afterglow.runtime.engine/assemble
    afterglow.runtime.engine/release-if-expired afterglow.runtime.engine/with-opacity])

(defn- step-redefs
  "Timed redefinitions of `syms` that count only while `active?` holds.
  Times are inclusive; a nested call of the same step counts twice."
  [add! syms active?]
  (into {}
        (keep (fn [sym]
                (when-let [v (resolve sym)]
                  (let [f @v k (keyword "step" (str sym))]
                    [v (fn [& args]
                         (if (active?)
                           (let [start (System/nanoTime)]
                             (try (apply f args) (finally (add! k (/ (- (System/nanoTime) start) 1e6)))))
                           (apply f args)))]))))
        syms))

(defn- stage-recorder
  "Wrap the runtime's compiler and record engine, renderer-rejection,
  compile, command-handling and modulation-sampling time for the frame being
  ticked. Commands include validating each published revision; sampling is
  waveform and controller sampling, done for both outcomes while a reload is
  pending. Grid admission is `cue-timing/advance`, where due grid launches
  are admitted, with the owner's CPU time in it besides wall time (#918)."
  [rt]
  (let [frame (volatile! nil)
        depth (volatile! 0)
        add! (fn [k ms] (when @frame (vswap! frame #(-> % (update-in [k :ms] (fnil + 0.0) ms) (update-in [k :calls] (fnil inc 0))))))
        admitting (volatile! false)
        timed (fn [k f] (fn [& args]
                          (let [start (System/nanoTime)
                                result (apply f args)]
                            (add! k (/ (- (System/nanoTime) start) 1e6))
                            (when (and (= k :engine) @frame) (vswap! frame assoc :reload-inputs (:reload-inputs result)))
                            (when (and (= k :reject-output) @frame) (vswap! frame assoc :final-inputs (:reload-inputs result)))
                            result)))]
    {:rt rt
     :frame frame
     :redefs (merge
              (when *steps* (step-redefs add! admission-steps #(deref admitting)))
              ;; Owner thread only: effect workers would race the frame's volatile.
              (when *engine-steps*
                (let [owner (Thread/currentThread)]
                  (step-redefs add! engine-steps #(identical? owner (Thread/currentThread)))))
              {#'cue-timing/advance (let [advance cue-timing/advance
                                         cpu-bean (java.lang.management.ManagementFactory/getThreadMXBean)]
                                     (fn [& args]
                                       (let [start (System/nanoTime) cpu (.getCurrentThreadCpuTime cpu-bean)
                                             result (try (vreset! admitting true) (apply advance args)
                                                         (finally (vreset! admitting false)))]
                                         (add! :grid-admission (/ (- (System/nanoTime) start) 1e6))
                                         (when @frame
                                           (vswap! frame update-in [:grid-admission :cpu-ms] (fnil + 0.0)
                                                   (/ (- (.getCurrentThreadCpuTime cpu-bean) cpu) 1e6)))
                                         result)))
              #'engine/advance (timed :engine engine/advance)
              #'engine/reject-output (timed :reject-output engine/reject-output)
              #'parameter-sources/sample (timed :sampling parameter-sources/sample)
              #'modulation/advance (timed :sampling modulation/advance)
              ;; Outermost command only: a command may apply nested ones.
              #'show/apply-message (let [apply-message @#'show/apply-message
                                         outer (timed :commands apply-message)]
                                     (fn [& args]
                                       (vswap! depth inc)
                                       (try (apply (if (= 1 @depth) outer apply-message) args)
                                            (finally (vswap! depth dec)))))})}))

(defn- spin-until! [deadline-ns]
  ;; A spin, not a sleep: a sleeping owner lets macOS move it to a slower core.
  (while (< (System/nanoTime) deadline-ns)))

(defn- mid-frame!
  "Spin half a frame after a frame boundary: operators publish between
  frames, so a show checks a publication on its worker before the owner
  cycle that commits it (#784)."
  []
  (spin-until! (+ (System/nanoTime) 12500000)))

(def ^:private ^com.sun.management.ThreadMXBean threads
  (java.lang.management.ManagementFactory/getThreadMXBean))

(defn- measured-tick!
  "Tick once and hold the 25 ms frame cadence, so the compile worker gets the
  wall time a scheduled show gives it between frames. Besides wall time, the
  owner's CPU time and the bytes it allocated, which other load on the
  machine disturbs far less (#810)."
  [{:keys [rt frame]} clock]
  (vreset! frame {})
  (let [thread (.getId (Thread/currentThread))
        start (System/nanoTime)
        cpu (.getCurrentThreadCpuTime threads)
        allocated (.getThreadAllocatedBytes threads thread)]
    (show/tick! rt (vswap! clock + 25))
    (let [ms (/ (- (System/nanoTime) start) 1e6)
          cpu-ms (/ (- (.getCurrentThreadCpuTime threads) cpu) 1e6)
          alloc-kb (/ (- (.getThreadAllocatedBytes threads thread) allocated) 1024.0)
          stages @frame]
      (vreset! frame nil)
      (spin-until! (+ start 25000000))
      (assoc stages :ms ms :cpu-ms cpu-ms :alloc-kb alloc-kb))))

(defn- count-frame-compiles!
  "Count programs the rig compiler builds on the owner thread inside a tick."
  [rt frame owner]
  (swap! (:compiler-context rt) update :compiler
         (fn [compiler]
           (fn [program]
             (when (and @frame (identical? owner (Thread/currentThread)))
               (vswap! frame update :frame-compiles (fnil inc 0)))
             (compiler program)))))

(defn- counting-compiler-for-rig
  "`batch/compiler-for-rig` whose compilers count calls on the owner thread
  inside a tick, as `count-frame-compiles!` does: a rig edit makes new ones."
  [frame owner]
  (let [make batch/compiler-for-rig]
    (fn [& args]
      (let [compiler (apply make args)]
        (fn [program]
          (when (and @frame (identical? owner (Thread/currentThread)))
            (vswap! frame update :frame-compiles (fnil inc 0)))
          (compiler program))))))

(defn- rig-edit!
  "Submit a rig edit moving the first fixture no probe aims by a centimetre
  (away and back on alternate rounds) half a frame before an owner cycle,
  tick until it applied, then two frames more (#811). Probe heads stay put,
  so an :output revision still aims a head at its own position."
  [{:keys [rt] :as recorder} clock heads round]
  (let [rig (get-in @(:state rt) [:model :rig])
        probed (set (map :id heads))
        index (first (keep-indexed #(when-not (probed (:id %2)) %1) (:fixtures rig)))
        edited (update-in rig [:fixtures index :position 0] + (if (even? round) 0.01 -0.01))
        reply (show/submit! rt :rig edited)
        _ (mid-frame!)
        frames (loop [frames []]
                 (let [frames (conj frames (measured-tick! recorder clock))]
                   (cond (realized? reply) frames
                         (> (count frames) 200) (throw (ex-info "Rig edit did not apply" {}))
                         :else (recur frames))))
        after (vec (repeatedly 2 #(measured-tick! recorder clock)))]
    (when-not (= :accepted (:status @reply)) (throw (ex-info "Rig edit was not accepted" {:ack @reply})))
    (when-not (= (:fixtures edited) (get-in @(:state rt) [:model :rig :fixtures]))
      (throw (ex-info "Rig edit did not reach the model" {})))
    {:edit (first frames) :adoption (peek frames) :adoption-frames (dec (count frames))
     :held (vec (butlast (rest frames))) :after after
     :frame-compiles (reduce + (keep :frame-compiles (into frames after)))}))

(defn- running [rt effect-id]
  (filter #(= effect-id (:effect-id %)) (vals (get-in @(:state rt) [:model :instances]))))

(defn- running-probe [rt i] (first (running rt (probe-id i))))

(defn- settled?
  "True when every instance of the revision's effect adopted it, or recorded
  its reload fault."
  [rt revision outcome]
  (every? (fn [instance]
            (if (= :accepted outcome)
              (= (:version revision) (:effect-version instance))
              (and (= (:version revision) (get-in instance [:reload-fault :effect-version]))
                   (= outcome (get-in instance [:reload-fault :stage])))))
          (running rt (:id revision))))

(defn- takeover!
  "Publish `revisions` in one owner cycle, then tick until every instance has
  adopted or refused them. The adoption frame is the first that attempted a
  candidate with the reload fallback."
  [{:keys [rt] :as recorder} clock revisions outcome label]
  (let [replies (mapv #(show/submit! rt :definition {:kind :effects :definition %}) revisions)
        _ (mid-frame!)
        acked (volatile! nil)
        frames (loop [frames [(measured-tick! recorder clock)]]
                 (when (and (nil? @acked) (every? realized? replies))
                   (vreset! acked (dec (count frames)))
                   (doseq [r replies]
                     (when-not (= :accepted (:status @r))
                       (throw (ex-info "Revision publication was not accepted" {:ack @r})))))
                 (cond
                   (and @acked (every? #(settled? rt % outcome) revisions)) frames
                   (> (count frames) 400) (throw (ex-info "Takeover did not settle" {:case label}))
                   :else (recur (conj frames (measured-tick! recorder clock)))))
        adoption (first (keep-indexed #(when (:reload-inputs %2) %1) frames))]
    (when-not adoption
      (throw (ex-info "No frame attempted the revisions with a reload fallback" {:case label})))
    {:case label :publication (first frames) :adoption (nth frames adoption) :adoption-frames adoption
     :ack-frames @acked
     :settle-frames (count frames) :frame-compiles (reduce + (keep :frame-compiles frames))
     :others (into [] (keep-indexed (fn [i f] (when-not (or (zero? i) (= i adoption)) f))) frames)}))

(defn- blackout-behind!
  "Publish 32 accepted revisions just before an owner cycle, with no time for
  the worker to check them, and send a blackout (to its current value, so the
  output does not change) right behind them. Ticks until every reply landed;
  frame counts start at 0 for the first cycle after submission (#784)."
  [{:keys [rt] :as recorder} clock revisions]
  (let [replies (mapv #(show/submit! rt :definition {:kind :effects :definition %}) revisions)
        blackout (show/submit! rt {:op :blackout/set :value (boolean (get-in @(:state rt) [:model :blackout?]))})
        frames (loop [frames []]
                 (let [frames (conj frames (assoc (measured-tick! recorder clock)
                                                  :blackout? (realized? blackout)
                                                  :published? (every? realized? replies)))]
                   (if (or (and (:blackout? (peek frames)) (:published? (peek frames))) (> (count frames) 20))
                     frames
                     (recur frames))))]
    (when-not (and (= :accepted (:status (deref blackout 0 nil)))
                   (every? #(= :accepted (:status (deref % 0 nil))) replies))
      (throw (ex-info "Blackout or publication behind it was not accepted" {})))
    {:blackout-frames (first (keep-indexed #(when (:blackout? %2) %1) frames))
     :publication-frames (first (keep-indexed #(when (:published? %2) %1) frames))
     :first-frame (first frames)}))

(defn- probe-revisions [rt heads k outcome]
  (let [model (:model @(:state rt))]
    (mapv (fn [i]
            (let [upper (if (= 1.0 (get-in (running-probe rt i) [:definition :params :level :bounds 1])) 0.5 1.0)]
              (probe-effect i (nth heads (mod i (count heads))) (inc (get-in model [:registry :effects (probe-id i) :version]))
                            upper outcome)))
          (range k))))

(defn- fan-effect [heads version upper]
  {:id :fan :version version :name "Fan" :targets (mapv :id heads)
   :params {:level {:type :number :default 0.5 :bounds [0.0 upper]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- fan-revision [rt heads]
  (let [model (:model @(:state rt))
        upper (if (= 1.0 (get-in (first (running rt :fan)) [:definition :params :level :bounds 1])) 0.5 1.0)]
    [(fan-effect heads (inc (get-in model [:registry :effects :fan :version])) upper)]))

(defn- burst-effect [heads version]
  {:id :burst :version version :name "Burst" :targets (mapv :id heads)
   :params {:level {:type :number :default (if (odd? version) 0.9 0.8) :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- burst!
  "Publish a revision of the burst effect, and in the same owner cycle
  schedule one launch of it per head for the next beat, each with its own
  targets, as firing a Live scene of per-fixture clips does. Tick until every
  launch has rendered. Launch latency counts frames from the frame that
  crosses the scheduled beat to the frame where all launches first render."
  ([recorder clock heads] (burst! recorder clock heads false))
  ([{:keys [rt] :as recorder} clock heads selector?]
  (let [model (:model @(:state rt))
        version (inc (get-in model [:registry :effects :burst :version]))
        publication (show/submit! rt :definition {:kind :effects :definition (burst-effect heads version)})
        replies (mapv (fn [[i fixture]]
                        (show/submit! rt :command {:op :cue/launch :cue-id :burst :grid {:beats 1}
                                                   :command-id (str "burst-" version "-" i)
                                                   :source {:adapter :repl :session-id "bench"}
                                                   ;; A fixture-ID selector makes admission resolve it.
                                                   :launch (assoc {:mode :one-shot :duration {:beats 1/2}}
                                                                  (if selector? :selector :targets)
                                                                  (if selector? {:fixture-ids [(:id fixture)]} [(:id fixture)]))}))
                      (map-indexed vector heads))
        _ (mid-frame!)
        rendered #(count (filter (fn [instance] (and (= :burst (:effect-id instance)) (= version (:effect-version instance))
                                                     (get-in instance [:system :last-frame-number])))
                                 (vals (get-in @(:state rt) [:model :instances]))))
        frames (loop [frames []]
                 (let [observed (assoc (measured-tick! recorder clock)
                                       :beat (get-in @(:state rt) [:model :transport :beat]) :rendered (rendered))]
                   (when (and (empty? frames) (not= :accepted (:status (deref publication 0 nil))))
                     (throw (ex-info "Burst revision was not accepted in its first frame" {})))
                   (cond
                     (= (count heads) (:rendered observed)) (conj frames observed)
                     (> (count frames) 200) (throw (ex-info "Burst did not render" {}))
                     :else (recur (conj frames observed)))))
        ;; The frame after the launches render: the steady cost of the new
        ;; instances, against the beat frame's first-frame cost.
        post-beat (measured-tick! recorder clock)
        due (some #(:due-beat (deref % 5000 nil)) replies)
        beat-frame (first (keep-indexed #(when (>= (:beat %2) due) %1) frames))
        landed (dec (count frames))]
    {:case [:grid-burst (count heads)] :publication (first frames) :beat-frame (nth frames beat-frame)
     ;; With lookahead admission moves here: the costliest frame before the beat.
     :post-beat-frame post-beat
     :pre-beat-frame (when (> beat-frame 1)
                       (apply max-key #(get-in % [:grid-admission :ms] 0.0) (subvec frames 1 beat-frame)))
     :launch-latency-frames (- landed beat-frame)
     :frame-compiles (reduce + (keep :frame-compiles frames))})))

(defn- summary [observations]
  (let [stage (fn [k] (let [xs (keep #(get-in % [k :ms]) observations)] (when (seq xs) (bench/distribution xs))))]
    (cond-> {:n (count observations) :tick-ms (bench/distribution (map :ms observations))
             :owner-cpu-ms (bench/distribution (map :cpu-ms observations))
             :owner-alloc-kb (bench/distribution (map :alloc-kb observations))
             :over-25-ms (count (filter #(> (:ms %) 25.0) observations))
             :engine-ms (stage :engine)
             :frame-compiles (bench/distribution (map #(:frame-compiles % 0) observations))}
      (stage :commands) (assoc :commands-ms (stage :commands))
      (stage :grid-admission) (assoc :grid-admission-ms (stage :grid-admission)
                                     :grid-admission-cpu-ms (bench/distribution (keep #(get-in % [:grid-admission :cpu-ms]) observations)))
      (stage :sampling) (assoc :sampling-ms (stage :sampling))
      (stage :reject-output) (assoc :reject-output-ms (stage :reject-output))
      (or *steps* *engine-steps*) (assoc :admission-steps-ms
                     (into (sorted-map)
                           (keep (fn [k] (when-let [d (stage k)] [k (select-keys d [:p50 :p95 :mean])])))
                           (distinct (mapcat #(filter (fn [k] (= "step" (namespace k))) (keys %)) observations))))
      (some :reload-inputs observations) (assoc :reload-inputs (frequencies (map #(or (:final-inputs %) (:reload-inputs %)) observations))))))

(defn- load-average []
  (.getSystemLoadAverage (java.lang.management.ManagementFactory/getOperatingSystemMXBean)))

(defn profile
  "Ordinary frames, then `rounds` takeover rounds for each case. `mode` is
  :background (compiles off the frame) or :inline (compiles in the frame, the
  behaviour before #774). With `bursts-only?` only the ordinary frames and
  the grid bursts are measured."
  ([rig rounds mode] (profile rig rounds mode false))
  ([rig rounds mode bursts-only?] (profile rig rounds mode bursts-only? true))
  ([rig rounds mode bursts-only? prepare?] (profile rig rounds mode bursts-only? prepare? false))
  ([{:keys [model heads base-cues fan-heads] :as rig} rounds mode bursts-only? prepare? selector?]
  (let [rt (show/create-runtime {:model (cond-> model
                                          fan-heads (-> (bench/command [:fan :definition]
                                                                       {:op :registry/publish :kind :effects
                                                                        :definition (fan-effect fan-heads 1 1.0)})
                                                        (bench/command [:burst :definition]
                                                                       {:op :registry/publish :kind :effects
                                                                        :definition (burst-effect fan-heads 1)})
                                                        (bench/command [:burst :cue] {:op :cue/put :cue {:id :burst :effect-id :burst}})))
                                 :workers 2 :sink (bench/capture-sink) :background-compile (= :background mode)
                                 :background-observers (= :background mode)
                                 :prepare-launches (and prepare? (= :background mode))
                                 :grid-lookahead-frames *lookahead*
                                 :workspace-options nil :effect-log! (fn [_]) :worker-timeout-ms 60000})
        clock (volatile! 0)
        {:keys [redefs frame] :as recorder} (stage-recorder rt)
        cases (when-not bursts-only?
                (concat (for [k reloading outcome outcomes] {:label [k outcome] :outcome outcome :revise #(probe-revisions rt heads k outcome)})
                        (when fan-heads [{:label [:per-fixture (count fan-heads)] :outcome :accepted :revise #(fan-revision rt fan-heads)}])))]
    (try
      (count-frame-compiles! rt frame (Thread/currentThread))
      (doseq [{:keys [cue-id sources]} base-cues] (launch! rt clock cue-id sources))
      (doseq [i (range probes)] (launch! rt clock (probe-id i) {:level level-binding}))
      (doseq [fixture fan-heads]
        (let [ack (request! rt clock :command {:op :effect/launch :effect-id :fan
                                                :launch {:reload-policy :preserve-state :targets [(:id fixture)]}})]
          (request! rt clock :modulation-bind {:instance-id (:instance-id ack) :param :level :binding level-binding})))
      (with-redefs-fn (assoc redefs #'batch/compiler-for-rig (counting-compiler-for-rig frame (Thread/currentThread)))
        (fn []
          (dotimes [_ 200] (measured-tick! recorder clock))
          ;; One untimed round of every case compiles the code paths first.
          (doseq [{:keys [label outcome revise]} cases]
            (takeover! recorder clock (revise) outcome label)
            (dotimes [_ 8] (measured-tick! recorder clock)))
          (when fan-heads
            (burst! recorder clock fan-heads selector?)
            (dotimes [_ 30] (measured-tick! recorder clock)))
          (rig-edit! recorder clock heads 0)
          (dotimes [_ 8] (measured-tick! recorder clock))
          (let [gc-before (bench/gc-snapshot)
                ordinary (mapv (fn [_] (measured-tick! recorder clock)) (range 240))
                takeovers (vec (for [_ (range rounds) {:keys [label outcome revise]} cases]
                                 (let [observed (takeover! recorder clock (revise) outcome label)]
                                   (dotimes [_ 8] (measured-tick! recorder clock))
                                   observed)))
                bursts (when fan-heads
                         (vec (for [_ (range rounds)]
                                (let [observed (burst! recorder clock fan-heads selector?)]
                                  (dotimes [_ 30] (measured-tick! recorder clock))
                                  observed))))
                edits (vec (for [round (range (if bursts-only? 0 rounds))]
                             (let [observed (rig-edit! recorder clock heads (inc round))]
                               (dotimes [_ 8] (measured-tick! recorder clock))
                               observed)))
                behind (vec (for [_ (range (if bursts-only? 0 rounds))]
                              (let [observed (blackout-behind! recorder clock (probe-revisions rt heads 32 :accepted))]
                                (dotimes [_ 8] (measured-tick! recorder clock))
                                observed)))
                gc-after (bench/gc-snapshot)
                status (:status @(:state rt))]
            (when (:error status) (throw (ex-info "Show error during the benchmark" {:error (:error status)})))
            {:rig (:rig rig) :mode mode :fixtures (:fixtures rig) :probes probes
             :instances (count (get-in @(:state rt) [:model :instances]))
             :rounds rounds
             :ordinary (summary ordinary)
             :takeover (into (sorted-map-by #(compare (pr-str %1) (pr-str %2)))
                             (for [[label xs] (group-by :case takeovers)]
                               [label (cond-> {:publication-frame (summary (map :publication xs))
                                               :adoption-frame (summary (map :adoption xs))
                                               :adoption-latency-frames (bench/distribution (map :adoption-frames xs))
                                               ;; Frames after the first until every publication was acknowledged.
                                               :ack-latency-frames (bench/distribution (map :ack-frames xs))
                                               :frames-to-settle (bench/distribution (map :settle-frames xs))
                                               :compiles-in-frames-per-takeover (bench/distribution (map :frame-compiles xs))}
                                        (seq (mapcat :others xs)) (assoc :other-frames (summary (mapcat :others xs))))]))
             :grid-burst (when (seq bursts)
                           {:heads (count fan-heads) :launch-targets (if selector? :fixture-id-selector :explicit)
                            ;; How beat admission used launches prepared off the frame (#918).
                            :prepared-launches (some-> (:launch-prep rt) launch-prep/counts)
                            :launch-latency-frames (bench/distribution (map :launch-latency-frames bursts))
                            :publication-frame (summary (map :publication bursts))
                            :beat-frame (summary (map :beat-frame bursts))
                            :pre-beat-frame (summary (keep :pre-beat-frame bursts))
                            :post-beat-frame (summary (map :post-beat-frame bursts))
                            :compiles-in-frames-per-burst (bench/distribution (map :frame-compiles bursts))})
             :rig-edit (when (seq edits)
                        {:running-programs (count (distinct (map (juxt :effect-id :effect-version :targets)
                                                                (vals (get-in @(:state rt) [:model :instances])))))
                        :edit-frame (summary (map :edit edits))
                        :adoption-frame (summary (map :adoption edits))
                        :adoption-latency-frames (bench/distribution (map :adoption-frames edits))
                        :compiles-in-frames-per-edit (bench/distribution (map :frame-compiles edits))
                        :after-frames (summary (mapcat :after edits))})
             ;; 32 publications sent just before a cycle, a blackout behind them.
             :blackout-behind-publication
             (when (seq behind)
              {:blackout-latency-frames (bench/distribution (map :blackout-frames behind))
              :publication-latency-frames (bench/distribution (map :publication-frames behind))
              :first-frame (summary (map :first-frame behind))})
             :gc {:before gc-before :after gc-after} :load-average-after (load-average)})))
      (finally (show/stop! rt))))))

(defn- with-selector-cues
  "Add `n` cues on the corpus effects, each selecting its own 64-fixture slice."
  [model n]
  (let [fixtures (mapv :id (get-in model [:rig :fixtures]))
        effects (vec (sort (keys (get-in model [:registry :effects]))))]
    (reduce (fn [model i]
              (let [id (keyword (str "sel-" i))]
                (bench/command model [id :cue]
                               {:op :cue/put :cue {:id id :effect-id (nth effects (mod i (count effects)))
                                                   :selector {:fixture-ids (vec (take 64 (drop (* 16 i) (cycle fixtures))))}}})))
            model (range n))))

(defn selector-profile
  "Owner ticks on the mixed corpus with `n` selector cues: the frame that
  publishes a revision (a full warm rebuild), the frame that schedules a grid
  launch of one selector cue (a pad press), and the beat frame it fires on,
  with the launch latency in frames from the beat."
  [n rounds mode]
  (let [rt (show/create-runtime {:model (with-selector-cues (:model (bench/corpus 2048 64)) n)
                                 :workers 2 :sink (bench/capture-sink) :background-compile (= :background mode)
                                 :background-observers (= :background mode)
                                 :workspace-options nil :effect-log! (fn [_]) :worker-timeout-ms 60000})
        clock (volatile! 0)
        {:keys [redefs frame] :as recorder} (stage-recorder rt)
        accent (fn [version] {:id :accent :version version :targets (vec (take 16 (map :id (get-in @(:state rt) [:model :rig :fixtures]))))
                              :outputs {:dimmer {:op :tween :spec {:keyframes [{:at-ms 0 :value 0.3}
                                                                              {:at-ms 10000 :value (if (odd? version) 0.7 0.6)}]}}}})]
    (try
      (count-frame-compiles! rt frame (Thread/currentThread))
      (with-redefs-fn redefs
        (fn []
          (dotimes [_ 200] (measured-tick! recorder clock))
          (let [rounds-data
                (vec (for [round (range (inc rounds))]
                       (let [version (inc (get-in @(:state rt) [:model :registry :effects :accent :version]))
                             _ (show/submit! rt :definition {:kind :effects :definition (accent version)})
                             _ (mid-frame!)
                             publication (measured-tick! recorder clock)
                             _ (dotimes [_ 40] (measured-tick! recorder clock))
                             cue (keyword (str "sel-" (mod (* 7 round) n)))
                             reply (show/submit! rt :command {:op :cue/launch :cue-id cue :grid {:beats 1}
                                                              :command-id (str "pad-" round) :source {:adapter :repl :session-id "bench"}
                                                              :launch {:mode :one-shot :duration {:beats 1/4}}})
                             press (measured-tick! recorder clock)
                             due (:due-beat (deref reply 5000 nil))
                             rendered? #(some (fn [instance] (and (= cue (:cue-id instance)) (get-in instance [:system :last-frame-number])))
                                              (vals (get-in @(:state rt) [:model :instances])))
                             frames (loop [frames []]
                                      (let [observed (assoc (measured-tick! recorder clock) :beat (get-in @(:state rt) [:model :transport :beat]))]
                                        (if (or (rendered?) (> (count frames) 120)) (conj frames observed) (recur (conj frames observed)))))
                             beat-frame (first (keep-indexed #(when (>= (:beat %2) due) %1) frames))]
                         (dotimes [_ 20] (measured-tick! recorder clock))
                         {:publication publication :press press :beat (nth frames beat-frame)
                          :latency (- (dec (count frames)) beat-frame)})))
                rounds-data (rest rounds-data)]
            {:selector-cues n :mode mode :rounds rounds
             :publication-frame (summary (map :publication rounds-data))
             :pad-press-frame (summary (map :press rounds-data))
             :beat-frame (summary (map :beat rounds-data))
             :launch-latency-frames (bench/distribution (map :latency rounds-data))
             :load-average-after (load-average)})))
      (finally (show/stop! rt)))))

(defn- burst-runtime
  "A mixed-rig show in background mode with the probes, per-head fan
  launches and burst cue of `profile`, ready for grid bursts."
  [prepare?]
  (let [{:keys [model fan-heads]} (mixed-rig)
        rt (show/create-runtime {:model (-> model
                                            (bench/command [:fan :definition] {:op :registry/publish :kind :effects
                                                                               :definition (fan-effect fan-heads 1 1.0)})
                                            (bench/command [:burst :definition] {:op :registry/publish :kind :effects
                                                                                 :definition (burst-effect fan-heads 1)})
                                            (bench/command [:burst :cue] {:op :cue/put :cue {:id :burst :effect-id :burst}}))
                                 :workers 2 :sink (bench/capture-sink) :background-compile true :background-observers true
                                 :prepare-launches prepare?
                                 :workspace-options nil :effect-log! (fn [_]) :worker-timeout-ms 60000})
        clock (volatile! 0)]
    (doseq [i (range probes)] (launch! rt clock (probe-id i) {:level level-binding}))
    (doseq [fixture fan-heads]
      (let [ack (request! rt clock :command {:op :effect/launch :effect-id :fan
                                              :launch {:reload-policy :preserve-state :targets [(:id fixture)]}})]
        (request! rt clock :modulation-bind {:instance-id (:instance-id ack) :param :level :binding level-binding})))
    {:rt rt :clock clock :heads fan-heads}))

(defn alternate
  "An inline and a preparing show side by side in one JVM, bursting in turn
  `rounds` times each, so load and JIT state fall on both alike (#918).
  Reports each one's beat frame, including the owner's CPU time inside grid
  admission (`cue-timing/advance`). The timing wrappers' own cost is
  included in every figure."
  [rounds selector?]
  (let [inline (burst-runtime false)
        prepared (burst-runtime true)
        {:keys [redefs frame] :as recorder} (stage-recorder (:rt inline))
        recorders {:inline recorder :prepared (assoc recorder :rt (:rt prepared))}
        clocks {:inline (:clock inline) :prepared (:clock prepared)}
        burst (fn [k] (burst! (recorders k) (clocks k) (:heads inline) selector?))
        rest! (fn [k] (dotimes [_ 30] (measured-tick! (recorders k) (clocks k))))]
    (try
      (with-redefs-fn redefs
        (fn []
          (doseq [k [:inline :prepared]] (dotimes [_ 100] (measured-tick! (recorders k) (clocks k))))
          (dotimes [_ 3] (doseq [k [:inline :prepared]] (burst k) (rest! k)))
          (let [beats (reduce (fn [acc _]
                                (reduce (fn [acc k] (let [observed (burst k)] (rest! k) (update acc k conj (:beat-frame observed))))
                                        acc [:inline :prepared]))
                              {:inline [] :prepared []} (range rounds))]
            {:benchmark :alternate-grid-bursts :rounds rounds :heads (count (:heads inline))
             :launch-targets (if selector? :fixture-id-selector :explicit)
             :inline (summary (:inline beats)) :prepared (summary (:prepared beats))
             :prepared-launches (launch-prep/counts (:launch-prep (:rt prepared)))
             :load-average-after (load-average)})))
      (finally (show/stop! (:rt inline)) (show/stop! (:rt prepared))))))

;; Admission modes the capture check compares (#918).
(def ^:private capture-modes
  {:inline nil
   ;; Every preparation finishes as soon as it is scheduled.
   :prepared-ahead (fn [task] (task))
   ;; The show's own preparation thread, racing the manual ticks.
   :prepared-thread true})

(defn- frame-digest [packets]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (doseq [^bytes packet packets] (.update digest packet))
    (format "%064x" (BigInteger. 1 (.digest digest)))))

(defn capture
  "Grid bursts of 64 launches on the mixed rig with manual ticks, compiling
  on the owner so every frame is deterministic. Returns the SHA-256 of each
  frame's captured Art-Net packets and how admission used prepared work, for
  one :prepare-launches mode (#918). With `selector?` each launch names its
  head through a fixture-ID selector."
  [rounds mode selector?]
  (let [{:keys [model fan-heads]} (mixed-rig)
        sink (bench/capture-sink)
        rt (show/create-runtime {:model (-> model
                                            (bench/command [:fan :definition] {:op :registry/publish :kind :effects
                                                                               :definition (fan-effect fan-heads 1 1.0)})
                                            (bench/command [:burst :definition] {:op :registry/publish :kind :effects
                                                                                 :definition (burst-effect fan-heads 1)})
                                            (bench/command [:burst :cue] {:op :cue/put :cue {:id :burst :effect-id :burst}}))
                                 :workers 2 :sink sink :prepare-launches (get capture-modes mode)
                                 :workspace-options nil :effect-log! (fn [_]) :worker-timeout-ms 60000})
        clock (volatile! 0)
        digests (volatile! [])
        tick! (fn [] (show/tick! rt (vswap! clock + 25)) (vswap! digests conj (frame-digest @(:latest sink))))]
    (try
      (doseq [i (range probes)] (launch! rt clock (probe-id i) {:level level-binding}))
      (doseq [fixture fan-heads]
        (let [ack (request! rt clock :command {:op :effect/launch :effect-id :fan
                                                :launch {:reload-policy :preserve-state :targets [(:id fixture)]}})]
          (request! rt clock :modulation-bind {:instance-id (:instance-id ack) :param :level :binding level-binding})))
      (dotimes [_ 20] (tick!))
      (dotimes [round rounds]
        (let [version (inc (get-in @(:state rt) [:model :registry :effects :burst :version]))]
          (show/submit! rt :definition {:kind :effects :definition (burst-effect fan-heads version)})
          (doseq [[i fixture] (map-indexed vector fan-heads)]
            (show/submit! rt :command {:op :cue/launch :cue-id :burst :grid {:beats 1}
                                       :command-id (str "burst-" version "-" i) :source {:adapter :repl :session-id "bench"}
                                       :launch (assoc {:mode :one-shot :duration {:beats 1/2}}
                                                      (if selector? :selector :targets)
                                                      (if selector? {:fixture-ids [(:id fixture)]} [(:id fixture)]))}))
          (dotimes [_ 40] (tick!))))
      (when-let [error (get-in @(:state rt) [:status :error])] (throw (ex-info "Show error during the capture" {:error error})))
      {:mode mode :frames (count @digests) :digests @digests
       :prepared-launches (some-> (:launch-prep rt) launch-prep/counts)}
      (finally (show/stop! rt)))))

(defn- capture-report [rounds selector?]
  (let [runs (mapv #(capture rounds % selector?) (keys capture-modes))
        reference (:digests (first runs))
        all (frame-digest (map #(.getBytes ^String %) reference))]
    {:check :prepared-launch-capture :rounds rounds :launches-per-round 64
     :launch-targets (if selector? :fixture-id-selector :explicit)
     :runs (mapv (fn [{:keys [digests] :as run}]
                   (assoc (dissoc run :digests) :identical-to-inline? (= reference digests)
                          :first-different-frame (first (keep-indexed #(when (not= %2 (nth reference %1 nil)) %1) digests))))
                 runs)
     :inline-digest-of-all-frames all}))

(defn -main [& args]
  (let [rounds (or (some-> (first args) parse-long) 20)
        words (map keyword (rest args))
        rigs (or (seq (filter #{:showcase :mixed :selectors} words)) [:showcase :mixed :selectors])
        bursts-only? (some #{:bursts} words)
        prepare? (not (some #{:unprepared} words))
        capture? (some #{:capture} words)
        alternate? (some #{:alternate} words)
        selector? (boolean (some #{:selector-bursts} words))
        modes (or (seq (filter #{:inline :background} words)) [:inline :background])
        build {:showcase showcase-rig :mixed mixed-rig}]
    (pprint/pprint {:benchmark :reload-takeover :measured-at (str (java.time.Instant/now))
                    :source-revisions {:tolglow (bench/revision ".")
                                       :afterglow (bench/revision ((requiring-resolve 'tolglow.build-manifest/fork-path)))}
                    :environment {:java (System/getProperty "java.version") :cpu-model (bench/cpu-model)
                                  :processors (.availableProcessors (Runtime/getRuntime))
                                  :heap-bytes (.maxMemory (Runtime/getRuntime))
                                  :load-average (load-average)}})
    (binding [*steps* (boolean (some #{:steps} words))
              *engine-steps* (boolean (some #{:engine-steps} words))
              *lookahead* (if (some #{:lookahead} words) 4 0)]
    (cond
      capture? (pprint/pprint (capture-report rounds selector?))
      alternate? (binding [pprint/*print-right-margin* 160] (pprint/pprint (alternate rounds selector?)))
      :else
    (doseq [rig rigs mode modes]
      (binding [pprint/*print-right-margin* 160]
        (if (= :selectors rig)
          (doseq [n [100 500]] (pprint/pprint (selector-profile n rounds mode)))
          (pprint/pprint (profile ((get build rig)) rounds mode bursts-only? prepare? selector?)))))))))
