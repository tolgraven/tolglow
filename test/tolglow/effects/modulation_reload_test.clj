(ns tolglow.effects.modulation-reload-test
  "Modulation around a hot reload that the engine accepts or rejects.
  A rejected revision must leave captured DMX and controller state exactly as
  they are in a twin show where that revision was never published."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.demo :as demo]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.show :as show]))

(def level {:type :number :default 0.5 :bounds [0.0 1.0]})

(defn- param [key] {:op :param :key key})

(def wash
  {:id :wash :version 1 :name "Wash" :targets [:head-2]
   :params {:level level}
   :outputs {:dimmer (param :level)}})

(def owner
  {:id :modulator :version 1 :name "Modulator" :targets [:head-1]
   :params {:level level}
   :outputs {:dimmer (param :level)}
   :modulation {:seed 7 :every {:beats 1/4} :params [:level] :select {:cue-ids [:wash]} :mode :glide}})

(def changed-modulation
  {:seed 23 :every {:beats 1/8} :params [:level] :select {:cue-ids [:wash]} :mode :glide
   :ranges {:level [0.6 1.0]}})

(defn- model [policies effects]
  (reduce (fn [model {:keys [id] :as effect}]
            (-> model
                (assoc-in [:registry :effects id] effect)
                (assoc-in [:registry :cues id] {:id id :version 1 :effect-id id :priority 20
                                               :reload-policy (get policies id :preserve-state)})))
          (demo/model) effects))

(defn- runtime
  ([output show-model] (runtime output show-model {}))
  ([output show-model {:keys [workers failing-compile audition] :or {workers 2}}]
   (cond-> (show/create-runtime {:model show-model :workspace-options nil :effect-log! (fn [_]) :workers workers
                                 ;; These offline comparisons need completed logical frames on loaded test hosts.
                                 :worker-timeout-ms 10000 :audition audition
                                 :sink {:send! (fn [universes _]
                                                (swap! output conj (mapv #(bit-and 255 %) (get universes 1))))}})
     ;; The compiler stage is driven at its owned boundary, as the renderer
     ;; rejection test in tolglow.effects.faults-test does.
     failing-compile
     (update :compile (fn [compile-effect]
                        (fn [{:keys [id version] :as definition}]
                          (if (= failing-compile [id version])
                            (throw (ex-info "Compiler rejected this revision" {:effect-id id}))
                            (compile-effect definition))))))))

(defn- apply! [runtime payload t]
  (let [reply (if (contains? payload :op) (show/submit! runtime payload)
                  (show/submit! runtime :definition payload))]
    (show/tick! runtime t)
    (deref reply 2000 ::timeout)))

(defn- instance-id [runtime cue-id]
  (some #(when (= cue-id (:cue-id %)) (:id %)) (vals (get-in @(:state runtime) [:model :instances]))))

(defn- instance [runtime cue-id]
  (get-in @(:state runtime) [:model :instances (instance-id runtime cue-id)]))

(defn- observed
  "What one committed frame leaves behind, apart from its captured universe.
  Ramps are compared without their runtime-specific event identity."
  [runtime]
  (let [{:keys [model status resolved-param-overrides]} @(:state runtime)]
    {:controllers (get-in model [:modulation :controllers])
     :ramps (mapv #(select-keys % [:destination :from :to :base :curve :unit :start :end])
                  (get-in model [:event-subscribers :ramps]))
     :committed (into {} (map (juxt :cue-id (juxt :effect-version :params))) (vals (:instances model)))
     :overrides resolved-param-overrides
     :error (:error status)}))

(defn- publish!
  "Publish every definition in one owner cycle and render that frame."
  [runtime definitions t]
  (let [replies (mapv #(show/submit! runtime :definition {:kind :effects :definition %}) definitions)]
    (show/tick! runtime t)
    (mapv #(:status (deref % 2000 ::timeout)) replies)))

(defn- capture!
  "Launch the cues, publish the revisions scheduled in `publications`
  ({time-ms [definition ...]}), and return the captured universe and the
  controller state of every later frame."
  [runtime output cues publications times]
  (doseq [cue cues] (apply! runtime {:op :cue/launch :cue-id cue} 0))
  (reset! output [])
  (mapv (fn [t]
          (let [acks (if-let [definitions (get publications t)]
                       (publish! runtime definitions t)
                       (do (show/tick! runtime t) nil))]
            (merge (observed runtime) {:time-ms t :acks acks :dmx (peek @output)})))
        times))

(def times (vec (range 50 651 50)))

(def head-2-dimmer
  "Index of head-2's dimmer in the captured universe."
  12)

(defn- differing
  "Frame times at which `field` differs between a control run and another run."
  [field control actual]
  (vec (keep (fn [[expected frame]] (when (not= (field expected) (field frame)) (:time-ms frame)))
             (map vector control actual))))

(defn- frames-match [control broken]
  (is (= (count control) (count broken)))
  (is (= [] (differing :dmx control broken)) "Captured DMX differs at these frame times")
  (is (= [] (differing :controllers control broken)) "Controller seed, schedule or cells differ at these frame times")
  (is (every? nil? (map :error broken))))

(defn- twin-run
  "Run a show with `publications` beside a twin that never publishes them, or
  publishes only :control-publications."
  [show-model cues publications options]
  (let [broken-output (atom []) control-output (atom [])
        broken (runtime broken-output show-model options)
        control (runtime control-output show-model (dissoc options :failing-compile))]
    (try
      (let [control-frames (capture! control control-output cues (:control-publications options {}) times)
            broken-frames (capture! broken broken-output cues publications times)]
        {:control control-frames :broken broken-frames
         :owner (instance broken :modulator) :wash (instance broken :wash) :plain (instance broken :plain)
         :events (get-in @(:state broken) [:model :variables :runtime :events])
         :snapshot-error (try (show/snapshot broken) nil (catch Exception error (ex-message error)))})
      (finally (show/stop! broken) (show/stop! control)))))

(def migration {:from {1 []}})

(defn- rejected-revision
  "A version 2 of `effect` that the engine rejects at `stage`."
  [effect stage]
  (let [next (assoc effect :version 2)]
    (case stage
      :reload (assoc-in next [:params :level] {:type :number :default 2.5 :bounds [2.0 3.0]})
      :compile next
      :migrate (assoc next :state-migration {:from {1 [{:op :scale :path [:missing] :by 2}]}})
      :evaluate (-> next
                    (assoc-in [:params :divisor] {:type :number :default 0.0 :bounds [0.0 1.0]})
                    (assoc-in [:outputs :dimmer] {:op :divide :args [(param :level) (param :divisor)]}))
      :output (assoc-in next [:outputs :aim]
                        {:op :const :value (:position (first (filter #(= (first (:targets effect)) (:id %))
                                                                     (demo/fixtures))))}))))

(defn- with-migration [definition policy stage]
  (cond-> definition
    (and (= :migrate policy) (not= :migrate stage)) (assoc :state-migration migration)))

(def owner-cases
  (for [policy [:preserve-state :restart :migrate]
        stage [:reload :compile :migrate :evaluate :output]
        :when (or (not= :migrate stage) (= :migrate policy))]
    [policy stage]))

(deftest control-show-modulation-is-live
  (let [output (atom []) rt (runtime output (model {} [wash owner]))]
    (try
      (let [frames (capture! rt output [:wash :modulator] {} times)
            levels (mapv #(nth (:dmx %) head-2-dimmer) frames)]
        (is (< 4 (count (distinct levels))) "The owned glide moves the wash between frames")
        (is (= [[:cue (instance-id rt :modulator)]] (mapv :id (:controllers (peek frames)))))
        (is (< 1 (:ticks (first (:controllers (peek frames)))))))
      (finally (show/stop! rt)))))

(deftest rejected-owner-reload-leaves-frames-and-controller-as-if-never-published
  (doseq [[policy stage] owner-cases]
    (testing (str policy " rejected at " stage)
      (let [show-model (model {:modulator policy} [wash owner])
            publish (-> (rejected-revision owner stage)
                        (assoc :modulation changed-modulation)
                        (with-migration policy stage))
            {:keys [control broken owner events snapshot-error]}
            (twin-run show-model [:wash :modulator] {300 [publish]}
                      (when (= :compile stage) {:failing-compile [:modulator 2]}))]
        (is (= [:accepted] (some :acks broken)) "Publication accepts the revision; only the running engine rejects it")
        (is (= [1 stage 2] [(:effect-version owner) (get-in owner [:reload-fault :stage])
                            (get-in owner [:reload-fault :effect-version])]))
        (is (nil? (:fault owner)))
        (is (= [:effect/reload-failed] (mapv :type events)) "One bounded event")
        (is (nil? snapshot-error) "The Studio and REPL projection still reads the show")
        (frames-match control broken)))))

(deftest rejected-owner-reload-with-unchanged-modulation-keeps-the-controller
  (doseq [policy [:preserve-state :restart :migrate]]
    (testing (str policy)
      (let [show-model (model {:modulator policy} [wash owner])
            publish (with-migration (rejected-revision owner :evaluate) policy :evaluate)
            {:keys [control broken owner]} (twin-run show-model [:wash :modulator] {300 [publish]} {})]
        (is (= [1 :evaluate] [(:effect-version owner) (get-in owner [:reload-fault :stage])]))
        (frames-match control broken)))))

(deftest a-rejected-reload-defers-the-other-reloads-of-that-frame-by-one-frame
  (let [show-model (model {:modulator :preserve-state :wash :preserve-state} [wash owner])
        rejected (assoc (rejected-revision owner :evaluate) :modulation changed-modulation)
        brighter (assoc wash :version 2 :outputs {:dimmer {:op :min :args [{:op :const :value 1.0}
                                                                        {:op :add :args [(param :level) {:op :const :value 0.1}]}]}})
        ;; The twin never sees the rejected revision and takes the healthy one a frame later.
        {:keys [control broken owner wash]}
        (twin-run show-model [:wash :modulator] {300 [rejected brighter]} {:control-publications {350 [brighter]}})]
    (is (= [:accepted :accepted] (some :acks broken)))
    (is (= [1 :evaluate] [(:effect-version owner) (get-in owner [:reload-fault :stage])]))
    (is (= [2 nil nil] [(:effect-version wash) (:reload-fault wash) (:fault wash)])
        "The healthy revision is deferred, never faulted")
    (frames-match control broken)))

(deftest reloads-that-modulation-does-not-follow-are-not-deferred
  (let [plain {:id :plain :version 1 :name "Plain" :targets [:head-3]
               :params {:level level} :outputs {:dimmer (param :level)}}
        show-model (model {:modulator :pinned :wash :preserve-state :plain :preserve-state} [wash owner plain])
        rejected (rejected-revision plain :evaluate)
        brighter (assoc wash :version 2 :outputs {:dimmer {:op :min :args [{:op :const :value 1.0}
                                                                        {:op :add :args [(param :level) {:op :const :value 0.1}]}]}})
        ;; Neither revision changes what the controller samples, so the engine
        ;; keeps its single pass and the healthy one takes over in the same frame.
        {:keys [control broken wash plain]}
        (twin-run show-model [:wash :modulator :plain] {300 [rejected brighter]} {:control-publications {300 [brighter]}})]
    (is (= [1 :evaluate] [(:effect-version plain) (get-in plain [:reload-fault :stage])]))
    (is (= [2 nil] [(:effect-version wash) (:reload-fault wash)]))
    (frames-match control broken)))

(deftest serial-and-two-worker-evaluation-agree-around-a-rejected-reload
  (let [show-model (model {:modulator :preserve-state} [wash owner])
        publish (assoc (rejected-revision owner :evaluate) :modulation changed-modulation)
        serial (twin-run show-model [:wash :modulator] {300 [publish]} {:workers 1})
        parallel (twin-run show-model [:wash :modulator] {300 [publish]} {:workers 2})]
    (is (= (:broken serial) (:broken parallel)))
    (frames-match (:control serial) (:broken serial))
    (frames-match (:control parallel) (:broken parallel))))

(deftest rejected-target-reload-keeps-the-last-good-revision-modulated
  (doseq [[label revise]
          [["widened bounds" #(assoc-in % [:params :level :bounds] [0.0 10.0])]
           ["removed parameter" #(-> % (update :params dissoc :level)
                                     (assoc-in [:params :gain] level))]]]
    (testing label
      (let [show-model (model {:wash :preserve-state :modulator :pinned}
                              [wash (assoc-in owner [:modulation :mode] :sample-hold)])
            ;; 250 ms is a quarter-beat sample boundary at 120 BPM.
            publish (-> (revise (assoc wash :version 2))
                        (assoc-in [:params :divisor] {:type :number :default 0.0 :bounds [0.0 1.0]})
                        (assoc :outputs {:dimmer {:op :divide :args [{:op :const :value 0.5} (param :divisor)]}}))
            broken-output (atom []) control-output (atom [])
            broken (runtime broken-output show-model) control (runtime control-output show-model)]
        (try
          (let [control-frames (capture! control control-output [:wash :modulator] {} times)
                broken-frames (capture! broken broken-output [:wash :modulator] {250 [publish]} times)
                target (instance broken :wash)]
            (is (= [1 :evaluate] [(:effect-version target) (get-in target [:reload-fault :stage])]))
            (is (nil? (:fault target)) "The last good revision is not quarantined by the candidate's overrides")
            (frames-match control-frames broken-frames))
          (finally (show/stop! broken) (show/stop! control)))))))

(deftest accepted-owner-reload-switches-the-controller-once-at-the-takeover-frame
  (doseq [policy [:preserve-state :restart :migrate]]
    (testing (str policy)
      (let [steady (assoc owner :modulation {:seed 7 :every {:beats 1/4} :params [:level] :select {:cue-ids [:wash]}
                                             :ranges {:level [0.2 0.2]}})
            publish (cond-> (assoc steady :version 2
                                   :modulation (assoc (:modulation steady) :seed 23 :ranges {:level [0.8 0.8]}))
                      (= :migrate policy) (assoc :state-migration migration))
            output (atom []) rt (runtime output (model {:modulator policy} [wash steady]))]
        (try
          (let [frames (capture! rt output [:wash :modulator] {300 [publish]} times)
                at (fn [t] (some #(when (= t (:time-ms %)) %) frames))
                dimmer (fn [t] (nth (:dmx (at t)) head-2-dimmer))
                controller (fn [t] (first (:controllers (at t))))
                reloaded (instance rt :modulator)]
            (is (= [2 nil nil] [(:effect-version reloaded) (:reload-fault reloaded) (:fault reloaded)]))
            (is (= (dimmer 100) (dimmer 250)))
            (is (< (dimmer 250) (dimmer 300)) "The takeover frame already renders the new modulation")
            (is (= (dimmer 300) (dimmer 650)))
            (is (= [1 0] [(:owner-version (controller 250)) (:order (controller 250))]))
            (is (= [2 1 0.6] [(:owner-version (controller 300)) (:order (controller 300))
                              (double (:anchor-beat (controller 300)))])
                "Restarted once, anchored at the takeover beat")
            (is (= #{[2 1 0.6]} (set (map (fn [frame]
                                            (let [c (first (:controllers frame))]
                                              [(:owner-version c) (:order c) (double (:anchor-beat c))]))
                                          (filter #(<= 300 (:time-ms %)) frames))))
                "No second restart on later frames"))
          (finally (show/stop! rt)))))))

(deftest accepted-target-reload-is-not-faulted-by-the-previous-revisions-overrides
  (doseq [[label revise expected-params]
          [["removed parameter" #(-> % (update :params dissoc :level) (assoc-in [:params :gain] level)
                                     (assoc :outputs {:dimmer (param :gain)})) #{:gain}]
           ["narrowed bounds" #(assoc-in % [:params :level :bounds] [0.4 0.6]) #{:level}]
           ["retyped parameter" #(assoc-in % [:params :level] {:type :integer :default 1 :bounds [0 1]}) #{:level}]]]
    (testing label
      (let [modulator (assoc owner :modulation {:seed 7 :every {:beats 1/4} :params :all :select {:cue-ids [:wash]}
                                                :ranges {:level [0.45 0.55]}})
            ;; The canonical level 1 is valid before and after the integer retype;
            ;; the modulated 0.45..0.55 of version 1 is not.
            show-model (cond-> (model {:wash :preserve-state :modulator :pinned} [wash modulator])
                         (= "retyped parameter" label) (assoc-in [:registry :cues :wash :params] {:level 1}))
            output (atom []) rt (runtime output show-model)]
        (try
          (let [frames (capture! rt output [:wash :modulator] {300 [(revise (assoc wash :version 2))]} times)
                target (instance rt :wash)]
            (is (= [2 nil nil] [(:effect-version target) (:reload-fault target) (:fault target)]))
            (is (= expected-params (set (keys (:params target)))))
            (is (every? nil? (map :error frames))))
          (finally (show/stop! rt)))))))

(defn- failing-wash
  "A wash revision that passes publication and fails every evaluation."
  [revise]
  (-> (revise (assoc wash :version 2))
      (assoc-in [:params :divisor] {:type :number :default 0.0 :bounds [0.0 1.0]})
      (assoc :outputs {:dimmer {:op :divide :args [{:op :const :value 0.5} (param :divisor)]}})))

(defn- waveform-run
  "Launch two washes, bind `binding` to `param` on the first, and capture the
  frames. The second wash has equal priority and launched later, so it is on
  top unless the first one's modulated layer priority is above it."
  [runtime output param binding publish times]
  (let [launch (fn [level] (:instance-id (apply! runtime {:op :cue/launch :cue-id :wash :launch {:params {:level level}}} 0)))
        low (launch 0.2)
        _ (when-not (= :layer/priority param) (apply! runtime {:op :instance/end :instance-id (launch 0.8)} 0))
        _ (when (= :layer/priority param) (launch 0.8))
        bound (let [reply (show/submit! runtime :modulation-bind {:instance-id low :param param :binding binding})]
                (show/tick! runtime 0)
                (:status (deref reply 2000 ::timeout)))]
    (reset! output [])
    {:bound bound :low low
     :frames (mapv (fn [t]
                     (let [ack (if (and publish (= t (:at publish)))
                                 (apply! runtime {:kind :effects :definition (:definition publish)} t)
                                 (do (show/tick! runtime t) nil))]
                       {:time-ms t :ack (:status ack) :dmx (peek @output)
                        :priorities (get-in @(:state runtime) [:parameter-samples :priorities])
                        :error (get-in @(:state runtime) [:status :error])}))
                   times)}))

(deftest rejected-reload-leaves-a-bound-waveform-as-if-never-published
  (doseq [[label param binding revise publish-at times]
          [["a parameter the candidate removes" :level
            {:type :lfo :waveform :saw :period {:beats 1} :phase-reference :transport :from 0.1 :to 0.9}
            #(-> % (update :params dissoc :level) (assoc-in [:params :gain] level)) 300 times]
           ["a parameter the candidate narrows" :level
            {:type :lfo :waveform :saw :period {:beats 1} :phase-reference :transport :from 0.1 :to 0.9}
            #(assoc-in % [:params :level] {:type :number :default 0.2 :bounds [0.15 0.25]}) 300 times]
           ;; A saw from tier 20 to 21 over four beats holds 20 until 1500 ms.
           ;; A source that forgets its held tier between 1000 and 1500 ms rounds up to 21.
           ["layer priority hysteresis" :layer/priority
            {:type :lfo :waveform :saw :period {:beats 4} :phase-reference :transport :from 20 :to 21}
            identity 1100 (vec (range 950 1651 50))]]]
    (testing label
      (let [show-model (model {:wash :preserve-state} [wash])
            broken-output (atom []) control-output (atom [])
            broken (runtime broken-output show-model) control (runtime control-output show-model)]
        (try
          (let [expected (waveform-run control control-output param binding nil times)
                actual (waveform-run broken broken-output param binding
                                     {:at publish-at :definition (failing-wash revise)} times)
                target (get-in @(:state broken) [:model :instances (:low actual)])]
            (is (= [:accepted :accepted] [(:bound expected) (:bound actual)]))
            (is (= :accepted (some :ack (:frames actual))))
            (is (< 1 (count (distinct (map :dmx (:frames expected))))) "The bound waveform is live in the twin")
            (is (= [1 :evaluate nil] [(:effect-version target) (get-in target [:reload-fault :stage]) (:fault target)]))
            (is (= [] (differing :dmx (:frames expected) (:frames actual))) "Captured DMX differs at these frame times")
            (is (= [] (differing :priorities (:frames expected) (:frames actual)))
                "Held layer priority tiers differ at these frame times")
            (is (every? nil? (map :error (:frames actual)))))
          (finally (show/stop! broken) (show/stop! control)))))))

(def gained-wash
  "A wash whose dimmer is its modulated level times a gain that a ramp moves."
  (-> wash
      (assoc-in [:params :gain] {:type :number :default 1.0 :bounds [0.0 1.0]})
      (assoc :outputs {:dimmer {:op :multiply :args [(param :level) (param :gain)]}})))

(defn- ramp!
  "Start two-beat ramps on [cue param target] destinations in one owner cycle."
  [runtime destinations t]
  (let [replies (mapv (fn [[cue param to]]
                        (show/submit! runtime {:op :param/ramp :instance-id (instance-id runtime cue) :param param
                                               :to to :over {:beats 2} :source {:adapter :repl :session-id "ramps"}}))
                      destinations)]
    (show/tick! runtime t)
    (mapv #(:status (deref % 2000 ::timeout)) replies)))

(deftest running-ramps-compose-with-both-reload-outcomes
  ;; The ramps run from 100 ms to 1100 ms, so every captured frame is mid-ramp.
  (let [cues [:wash :modulator]
        ramps [[:wash :gain 0.2] [:modulator :level 1.0]]
        run (fn [show-model publications options]
              (let [broken-output (atom []) control-output (atom [])
                    broken (runtime broken-output show-model options)
                    control (runtime control-output show-model (dissoc options :failing-compile))
                    capture (fn [rt output publications]
                              (doseq [cue cues] (apply! rt {:op :cue/launch :cue-id cue} 0))
                              (let [started (ramp! rt ramps 100)]
                                (reset! output [])
                                {:started started
                                 :frames (mapv (fn [t]
                                                 (when-let [definitions (get publications t)] (publish! rt definitions t))
                                                 (when-not (get publications t) (show/tick! rt t))
                                                 (merge (observed rt) {:time-ms t :dmx (peek @output)}))
                                               times)}))]
                (try
                  {:control (capture control control-output (:control-publications options {}))
                   :broken (capture broken broken-output publications)
                   :owner (instance broken :modulator)}
                  (finally (show/stop! broken) (show/stop! control)))))
        matches (fn [{:keys [control broken]}]
                  (is (= [:accepted :accepted] (:started control) (:started broken)))
                  (is (= 2 (count (:ramps (peek (:frames control))))) "Both ramps are still running at the last frame")
                  (is (< 4 (count (distinct (map #(nth (:dmx %) 0) (:frames control))))) "The owner's ramped level moves head-1")
                  (doseq [[field label] [[:dmx "Captured DMX"] [:controllers "Controller state"]
                                         [:ramps "Running ramps"] [:committed "Committed versions and parameters"]
                                         [:overrides "Resolved parameter overrides"]]]
                    (is (= [] (differing field (:frames control) (:frames broken))) (str label " differs at these frame times")))
                  (is (every? nil? (map :error (:frames broken)))))]
    (doseq [policy [:preserve-state :restart]
            stage [:reload :compile :evaluate :output]]
      (testing (str policy " rejected at " stage)
        (let [show-model (model {:modulator policy} [gained-wash owner])
              publish (assoc (rejected-revision owner stage) :modulation changed-modulation)
              result (run show-model {300 [publish]} (when (= :compile stage) {:failing-compile [:modulator 2]}))]
          (is (= [1 stage] [(:effect-version (:owner result)) (get-in (:owner result) [:reload-fault :stage])]))
          (matches result))))
    (testing "an accepted reload keeps the ramps and takes over on its frame"
      (let [show-model (model {:modulator :preserve-state} [gained-wash owner])
            publish (assoc owner :version 2 :modulation changed-modulation)
            {:keys [control broken owner]} (run show-model {300 [publish]} {})
            before #(filterv (fn [frame] (< (:time-ms frame) 300)) (:frames %))]
        (is (= [2 nil] [(:effect-version owner) (:reload-fault owner)]))
        (is (= [] (differing :dmx (before control) (before broken))))
        (is (= [] (differing :ramps (:frames control) (:frames broken))) "The takeover leaves both ramps running")
        (is (= (mapv (comp second :modulator :committed) (:frames control))
               (mapv (comp second :modulator :committed) (:frames broken)))
            "The owner's committed level stays the ramp's start value until the ramp commits")))))

(deftest a-renderer-rejected-reload-does-not-commit-a-running-ramps-frame-value
  ;; No modulation here: the engine silences the candidate for one frame and
  ;; rebuilds its result from the frame model that carries the ramp overlay.
  (let [aimed {:id :aimed :version 1 :name "Aimed" :targets [:head-3]
               :params {:level level} :outputs {:dimmer (param :level)}}
        show-model (model {:aimed :preserve-state} [aimed])
        output (atom []) rt (runtime output show-model)]
    (try
      (apply! rt {:op :cue/launch :cue-id :aimed} 0)
      (is (= [:accepted] (ramp! rt [[:aimed :level 1.0]] 100)))
      (is (= [:accepted] (publish! rt [(rejected-revision aimed :output)] 300)))
      (let [rejected (instance rt :aimed)]
        (is (= [1 :output] [(:effect-version rejected) (get-in rejected [:reload-fault :stage])]))
        (is (= 0.5 (get-in rejected [:params :level])) "The committed level is still the ramp's start value")
        (is (= 1 (count (get-in @(:state rt) [:model :event-subscribers :ramps])))))
      (show/tick! rt 350)
      (is (= 1 (count (get-in @(:state rt) [:model :event-subscribers :ramps]))) "The ramp is not cancelled as overridden")
      (show/tick! rt 1200)
      (is (= 1.0 (get-in (instance rt :aimed) [:params :level])) "It completes and commits its target")
      (finally (show/stop! rt)))))

(deftest an-accepted-reload-that-drops-a-ramped-parameter-is-not-faulted-by-the-ramp
  (doseq [modulated? [false true]]
    (testing (if modulated? "beside a controller on its other parameter" "without modulation")
      (let [show-model (model {:wash :preserve-state :modulator :pinned}
                              (cond-> [gained-wash] modulated? (conj owner)))
            plain (assoc wash :version 2)
            output (atom []) rt (runtime output show-model)]
        (try
          (doseq [cue (cond-> [:wash] modulated? (conj :modulator))] (apply! rt {:op :cue/launch :cue-id cue} 0))
          (is (= [:accepted] (ramp! rt [[:wash :gain 0.2]] 100)))
          (is (= [:accepted] (publish! rt [plain] 300)))
          (let [reloaded (instance rt :wash)]
            (is (= [2 nil nil] [(:effect-version reloaded) (:reload-fault reloaded) (:fault reloaded)]))
            (is (= #{:level} (set (keys (:params reloaded))))))
          (show/tick! rt 350)
          (is (empty? (get-in @(:state rt) [:model :event-subscribers :ramps])) "The ramp ends with its destination")
          (is (nil? (get-in @(:state rt) [:status :error])))
          (finally (show/stop! rt)))))))

(deftest a-room-audition-of-a-rejected-reload-renders-the-live-show-and-commits-nothing-live
  ;; The audition renders through the same frame function on its private
  ;; timeline. A draft that publishes a revision the engine rejects must
  ;; audition exactly the live frames, keep its own controller on the live
  ;; one's seed and schedule, and leave the live show untouched.
  (let [show-model (model {:modulator :preserve-state} [wash owner])
        publish (assoc (rejected-revision owner :evaluate) :modulation changed-modulation)
        options {:audition {:max-live-share ##Inf}}
        plain-output (atom []) staged-output (atom [])
        plain (runtime plain-output show-model options)
        staged (runtime staged-output show-model options)
        tick! (fn [rt t] (show/tick! rt t) (is (show/await-audition rt 5000)))
        private #(get-in @(:scene-draft staged) [:frame :model])]
    (try
      (doseq [rt [plain staged] cue [:wash :modulator]] (apply! rt {:op :cue/launch :cue-id cue} 0))
      (let [stage (show/submit! staged {:op :scene-draft/stage :draft-id "reload" :source {:adapter :repl :session-id "test"}
                                        :operations [{:op :registry/publish :kind :effects :definition publish}]})
            _ (doseq [rt [plain staged]] (tick! rt 25))
            frames (mapv (fn [t]
                           (tick! plain t) (tick! staged t)
                           {:time-ms t
                            :live (peek @plain-output) :staged (peek @staged-output)
                            :live-values (get-in (show/snapshot plain) [:output :values])
                            :auditioned (get-in (show/snapshot staged) [:draft-output :values])
                            :live-controllers (get-in @(:state plain) [:model :modulation :controllers])
                            :staged-controllers (get-in @(:state staged) [:model :modulation :controllers])
                            :private-controllers (get-in (private) [:modulation :controllers])})
                         times)
            mismatches (fn [a b] (vec (keep #(when (not= (a %) (b %)) (:time-ms %)) frames)))
            owner-of (fn [model] (some #(when (= :modulator (:cue-id %)) %) (vals (:instances model))))]
        (is (= :accepted (:status (deref stage 2000 ::timeout))))
        (is (< 4 (count (distinct (map #(nth (:live %) head-2-dimmer) frames)))) "The owned glide moves the wash")
        (is (= [] (mismatches :live :staged)) "Live packets differ at these frame times")
        (is (= [] (mismatches :live-controllers :staged-controllers)) "Live controllers differ at these frame times")
        (is (= [] (mismatches :live-values :auditioned)) "The audition differs from the live frame at these times")
        (is (= [] (mismatches :live-controllers :private-controllers))
            "The private controller differs from the live one at these frame times")
        ;; Only the random IDs of the two launch commands differ in :control.
        (is (= (dissoc (:model @(:state plain)) :control) (dissoc (:model @(:state staged)) :control))
            "The committed live model is unchanged")
        (is (= [1 :evaluate 2] ((juxt :effect-version #(get-in % [:reload-fault :stage]) #(get-in % [:reload-fault :effect-version]))
                                (owner-of (private))))
            "The private timeline recorded the rejection")
        (is (= [1 nil] ((juxt :effect-version :reload-fault) (owner-of (:model @(:state staged))))))
        (is (= {:rendered (inc (count times)) :skipped 0} (:frames (show/scene-draft staged)))))
      (finally (show/stop! plain) (show/stop! staged)))))

(defn- ramped-reload-run
  "Launch the cues, ramp the owner's level to `to` between 100 and 1100 ms, and
  publish `publish` at 300 ms, beside a twin that never publishes it."
  [show-model cues to publish]
  (let [capture (fn [rt output publications]
                  (doseq [cue cues] (apply! rt {:op :cue/launch :cue-id cue} 0))
                  (let [started (ramp! rt [[:modulator :level to]] 100)]
                    (reset! output [])
                    {:started started
                     :frames (mapv (fn [t]
                                     (let [acks (if-let [definitions (get publications t)]
                                                  (publish! rt definitions t)
                                                  (do (show/tick! rt t) nil))]
                                       (merge (observed rt) {:time-ms t :acks acks :dmx (peek @output)})))
                                   (conj times 1200))
                     ;; Without the runtime-specific event identity.
                     :recent (mapv #(-> % (dissoc :event-id) (update :source dissoc :scheduled-event-id))
                                   (get-in @(:state rt) [:model :event-subscribers :recent]))
                     :events (mapv :type (get-in @(:state rt) [:model :variables :runtime :events]))}))
        broken-output (atom []) control-output (atom [])
        broken (runtime broken-output show-model) control (runtime control-output show-model)]
    (try
      {:control (capture control control-output {})
       :broken (capture broken broken-output {300 [publish]})
       :owner (instance broken :modulator)}
      (finally (show/stop! broken) (show/stop! control)))))

(def ramp-types
  "Per parameter type: the owner's schema with its committed value as default,
  its output, the ramp target, and bounds that refuse only the committed value,
  the frame value at 300 ms (a fifth of the way) or the target."
  (let [color #(vector % % %)
        schema (fn [type default bounds] {:type type :default default :bounds bounds})]
    [{:type :number :schema (schema :number 0.5 [0.0 1.0]) :to 1.0
      :outputs {:dimmer (param :level)}
      :default first
      :refusals {:committed [0.55 1.0] :frame [0.0 0.55] :target [0.0 0.8]}}
     {:type :integer :schema (schema :integer 2 [0 10]) :to 10
      :outputs {:dimmer {:op :divide :args [(param :level) {:op :const :value 10}]}}
      :default first
      :refusals {:committed [3 10] :frame [0 2] :target [0 8]}}
     {:type :color :schema (schema :color (color 0.5) [0.0 1.0]) :to (color 1.0)
      :outputs {:dimmer {:op :const :value 1.0} :color (param :level)}
      :default #(color (first %))
      :refusals {:committed [0.55 1.0] :frame [0.0 0.55] :target [0.0 0.8]}}]))

(defn- ramped-owner [{:keys [schema outputs]} modulated?]
  (cond-> (assoc owner :params {:level schema} :outputs outputs)
    (not modulated?) (dissoc :modulation)))

(deftest a-reload-during-a-ramp-must-accept-its-committed-value-frame-value-and-target
  ;; At 300 ms the ramp is a fifth of the way from the committed value to its
  ;; target. The committed value stays in the model until the ramp commits its
  ;; target, so a revision that refuses any of the three cannot run, and is
  ;; rejected at preparation whichever policy the cue reloads under.
  (doseq [{:keys [type schema to default refusals] :as case} ramp-types
          [refused bounds] refusals
          policy [:preserve-state :restart :migrate]
          modulated? [true false]]
    (testing (str type " revision refusing the " (name refused) " value under " policy
                  (if modulated? ", with a changed modulation config" ", without modulation"))
      (let [base (ramped-owner case modulated?)
            publish (cond-> (-> base (assoc :version 2)
                                (assoc-in [:params :level] (assoc schema :default (default bounds) :bounds bounds)))
                      modulated? (assoc :modulation changed-modulation)
                      (= :migrate policy) (assoc :state-migration migration))
            cues (if modulated? [:wash :modulator] [:modulator])
            {:keys [control broken owner]} (ramped-reload-run (model {:modulator policy} [wash base]) cues to publish)]
        (is (= [:accepted] (:started control) (:started broken)))
        (is (= [:accepted] (some :acks (:frames broken))))
        (is (< 2 (count (distinct (map #(subvec (:dmx %) 0 5) (:frames control))))) "The ramp moves head-1 in the twin")
        (is (= [1 :reload 2] [(:effect-version owner) (get-in owner [:reload-fault :stage])
                              (get-in owner [:reload-fault :effect-version])]))
        (is (= [:effect/reload-failed] (:events broken)) "Exactly one rejection event for the publication")
        (doseq [[field what] [[:dmx "Captured DMX"] [:controllers "Controller state"] [:ramps "Running ramps"]
                              [:committed "Committed versions and parameters"]
                              [:overrides "Resolved parameter overrides"] [:error "Frame errors"]]]
          (is (= [] (differing field (:frames control) (:frames broken))) (str what " differ at these frame times")))
        (is (every? nil? (map :error (:frames broken))))
        (is (= (:recent control) (:recent broken)))
        (is (= [:fired :completed] (mapv :status (:recent broken))))
        (is (= to (get-in owner [:params :level])) "The ramp completes and commits its target")))))

(deftest a-revision-that-accepts-a-ramps-three-values-takes-over-mid-ramp
  (doseq [{:keys [type schema to] :as case} ramp-types
          policy [:preserve-state :restart :migrate]]
    (testing (str type " under " policy)
      (let [base (ramped-owner case false)
            publish (cond-> (assoc base :version 2 :name "Modulator 2")
                      (= :migrate policy) (assoc :state-migration migration))
            {:keys [broken owner]} (ramped-reload-run (model {:modulator policy} [wash base]) [:modulator] to publish)]
        (is (= [2 nil nil] [(:effect-version owner) (:reload-fault owner) (:fault owner)]))
        (is (= [] (:events broken)))
        (is (every? nil? (map :error (:frames broken))))
        (is (= [:fired :completed] (mapv :status (:recent broken))))
        (is (= to (get-in owner [:params :level])) "The ramp commits its target under the new revision")
        (is (= schema (get-in owner [:definition :params :level])))))))

(deftest a-ramp-whose-target-its-destination-refuses-says-so-instead-of-completing
  ;; A destination schema that changed under a running ramp without a reload
  ;; check, e.g. a revision adopted by an older owner, must not drop the write silently.
  (let [output (atom []) rt (runtime output (model {:modulator :pinned} [(dissoc owner :modulation)]))]
    (try
      (apply! rt {:op :cue/launch :cue-id :modulator} 0)
      (is (= [:accepted] (ramp! rt [[:modulator :level 1.0]] 100)))
      (let [model (:model @(:state rt))
            id (instance-id rt :modulator)
            narrowed (-> model
                         (assoc-in [:instances id :definition :params :level :bounds] [0.0 0.8])
                         (assoc-in [:transport :beat] 10.0))
            settled (subscribers/advance-ramps narrowed 5000)
            entry (peek (get-in settled [:event-subscribers :recent]))]
        (is (empty? (get-in settled [:event-subscribers :ramps])))
        (is (= 0.5 (get-in settled [:instances id :params :level])) "The committed value is unchanged")
        (is (= [:cancelled :commit-refused] [(:status entry) (:reason entry)]))
        (is (string? (:message entry))))
      (finally (show/stop! rt)))))

(def two-to-the-40 1099511627776)

(def eight-beat-bars
  "A meter in which an accepted bar period of 2^38 bars is 2^41 beats."
  {:beats-per-bar 8 :bars-per-phrase 4})

(defn- with-period [effect version every]
  (-> effect (assoc :version version) (assoc-in [:modulation :every] every)))

(defn- refusals [runtime]
  (filterv #(= :modulation/refused (:type %)) (get-in (show/snapshot runtime) [:modulation :diagnostics])))

(deftest a-modulation-period-that-cannot-start-is-refused-at-publish
  (let [unstartable (with-period owner 2 {:bars 1.0e308})]
    (testing "the revision is refused with the field and the show runs as if it was never published"
      (let [{:keys [control broken owner]} (twin-run (model {} [wash owner]) [:wash :modulator] {300 [unstartable]} {})]
        (is (= [:rejected] (some :acks broken)))
        (is (= 1 (:effect-version owner)))
        (frames-match control broken)))
    (testing "the publication and the global start say which period and why"
      (let [output (atom []) rt (runtime output (model {} [wash owner]))]
        (try
          (let [published (apply! rt {:kind :effects :definition unstartable} 0)
                started (let [reply (show/submit! rt :modulation-start
                                                  {:id :global :every {:beats 1/4096} :params [:level]})]
                          (show/tick! rt 50)
                          (deref reply 2000 ::timeout))]
            (is (= :rejected (:status published)))
            (is (re-find #"Modulation period :every \{:bars 1\.0E308\} is beyond the finite beat range" (:message published)))
            (is (= [[:modulation :every :bars]] (mapv :path (get-in published [:details :errors]))))
            (is (= :rejected (:status started)))
            (is (re-find #"Modulation period :every \{:beats 1/4096\} is 2\.44140625E-4 beats" (:message started)))
            (is (nil? (get-in @(:state rt) [:status :error]))))
          (finally (show/stop! rt)))))))

(deftest borderline-modulation-periods-launch-and-run
  (doseq [every [{:beats 1/1024} {:beats two-to-the-40}]]
    (testing (pr-str every)
      (let [output (atom []) rt (runtime output (model {} [wash (with-period owner 1 every)]))]
        (try
          (let [frames (capture! rt output [:wash :modulator] {} times)]
            (is (every? nil? (map :error frames)))
            (is (= [[:cue (instance-id rt :modulator)]] (mapv :id (:controllers (peek frames)))))
            (is (= [] (refusals rt)))
            (if (= every {:beats 1/1024})
              (is (< 4 (count (distinct (map #(nth (:dmx %) head-2-dimmer) frames)))) "The fast glide moves the wash")
              (is (= 1 (:ticks (first (:controllers (peek frames))))) "The slow controller sampled once at launch")))
          (finally (show/stop! rt)))))))

(defn- eight-beat-model [effects]
  (assoc-in (model {} effects) [:transport :meter] eight-beat-bars))

(deftest a-period-outside-the-range-in-the-captured-meter-never-halts-a-frame
  (let [wide {:bars (/ two-to-the-40 4)}]
    (testing "on launch the owner renders without its controller and the refusal is projected"
      (let [output (atom []) rt (runtime output (eight-beat-model [wash (with-period owner 1 wide)]))]
        (try
          (let [frames (capture! rt output [:wash :modulator] {} times)
                [refusal :as all] (refusals rt)]
            (is (every? nil? (map :error frames)) "No frame fails")
            (is (every? empty? (map :controllers frames)))
            (is (= #{128} (set (map #(nth (:dmx %) head-2-dimmer) frames))) "The wash keeps its canonical level")
            (is (= 1 (count all)))
            (is (= {:controller-id [:cue (instance-id rt :modulator)] :effect-id :modulator :path [:every :bars]
                    :meter eight-beat-bars}
                   (select-keys refusal [:controller-id :effect-id :path :meter])))
            (is (re-find #"captured meter \(8 beats per bar" (:message refusal))))
          (finally (show/stop! rt)))))
    (testing "on reload the revision is adopted, its controller is refused and frames go on"
      (let [output (atom []) rt (runtime output (eight-beat-model [wash owner]))]
        (try
          (let [frames (capture! rt output [:wash :modulator] {300 [(with-period owner 2 wide)]} times)
                before (filter #(< (:time-ms %) 300) frames)
                after (filter #(> (:time-ms %) 300) frames)]
            (is (= [:accepted] (some :acks frames)) "The default meter accepts the period")
            (is (every? nil? (map :error frames)) "No frame fails")
            (is (every? seq (map :controllers before)))
            (is (every? empty? (map :controllers after)))
            (is (= #{128} (set (map #(nth (:dmx %) head-2-dimmer) after))))
            (is (= 2 (:effect-version (instance rt :modulator))))
            (is (= [:modulation/refused] (mapv :type (refusals rt)))))
          (finally (show/stop! rt)))))))

(deftest a-valid-revision-after-a-refused-one-runs-in-the-show
  ;; v1 runs for 140 s in eight-beat bars, v2 is refused in that meter and v3
  ;; is valid again. v3 starts at its own frame beat and no frame fails.
  (let [output (atom []) rt (runtime output (eight-beat-model [wash owner]))
        times (into (vec (range 5000 145001 5000)) (range 145050 147001 50))]
    (try
      (let [frames (capture! rt output [:wash :modulator]
                             {140000 [(with-period owner 2 {:bars (/ two-to-the-40 4)})]
                              145000 [(with-period owner 3 {:beats 1/4})]} times)
            at #(some (fn [frame] (when (= % (:time-ms frame)) frame)) frames)
            beat (get-in @(:state rt) [:model :transport :beat])]
        (is (= [[:accepted] [:accepted]] (keep :acks frames)))
        (is (every? nil? (map :error frames)) "No frame fails")
        (is (empty? (:controllers (at 140000))))
        (is (= [[290.0 1]] (mapv (juxt (comp double :anchor-beat) :ticks) (:controllers (at 145000))))
            "v3 starts at its frame beat, 145 s at 120 BPM")
        (is (< 290 beat))
        (is (= [] (refusals rt)))
        (is (< 1 (count (distinct (map #(nth (:dmx %) head-2-dimmer) (filter #(> (:time-ms %) 145000) frames)))))
            "v3 modulates the wash again"))
      (finally (show/stop! rt)))))

(deftest a-backup-with-a-period-an-older-owner-accepted-loads-and-runs
  (doseq [every [{:beats 1/2048} {:bars 1.0e12}]]
    (testing (pr-str every)
      (let [old-owner (with-period owner 1 every)
            output (atom []) saved-rt (runtime output (model {} [wash old-owner]))
            [source saved-refusals]
            (try (doseq [cue [:wash :modulator]] (apply! saved-rt {:op :cue/launch :cue-id cue} 0))
                 (show/tick! saved-rt 100)
                 [(show/export-show-source saved-rt) (refusals saved-rt)]
                 (finally (show/stop! saved-rt)))
            restored-output (atom []) rt (runtime restored-output (model {} [wash]))]
        (is (= [:modulation/refused] (mapv :type saved-refusals)) "The older period is refused in the frame")
        (try
          (let [reply (show/submit! rt :import {:source source})
                _ (show/tick! rt 200)
                ack (deref reply 2000 ::timeout)
                frames (mapv (fn [t] (show/tick! rt t)
                               {:error (get-in @(:state rt) [:status :error]) :dmx (peek @restored-output)})
                             (range 250 801 50))]
            (is (= :accepted (:status ack)) (pr-str ack))
            (is (= every (get-in @(:state rt) [:model :registry :effects :modulator :modulation :every])))
            (is (every? nil? (map :error frames)) "No restored frame fails")
            (is (= #{128} (set (map #(nth (:dmx %) head-2-dimmer) frames))) "The wash keeps its canonical level")
            (is (= [:modulation/refused] (mapv :type (refusals rt)))))
          (finally (show/stop! rt)))))))

(deftest a-refused-global-controller-stays-visible-until-it-is-stopped
  ;; A double cannot add 1/1024 to beat 2^60: the global controller starts and
  ;; is then refused in the frame. REPL and Studio read the same diagnostic.
  (let [output (atom []) rt (runtime output (assoc-in (model {} [wash]) [:transport :beat] (Math/pow 2 60)))]
    (try
      (apply! rt {:op :cue/launch :cue-id :wash} 0)
      (let [started (let [reply (show/submit! rt :modulation-start {:id :fine :every {:beats 1/1024} :params [:level]})]
                      (show/tick! rt 50)
                      (deref reply 2000 ::timeout))
            seen (mapv (fn [t] (show/tick! rt t)
                         {:error (get-in @(:state rt) [:status :error]) :refusals (mapv :controller-id (refusals rt))})
                       [100 150 200])
            stopped (let [reply (show/submit! rt :modulation-stop {:id :fine})]
                      (show/tick! rt 250)
                      (deref reply 2000 ::timeout))]
        (is (= :accepted (:status started)))
        (is (= [nil nil nil] (map :error seen)))
        (is (= (repeat 3 [:fine]) (map :refusals seen)) "Every frame shows the refusal")
        (is (= :accepted (:status stopped)))
        (show/tick! rt 300)
        (is (= [] (refusals rt)))
        (is (nil? (get-in @(:state rt) [:model :modulation :refused]))))
      (finally (show/stop! rt)))))
