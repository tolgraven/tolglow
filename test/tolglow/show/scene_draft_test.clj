(ns tolglow.show.scene-draft-test
  (:require [afterglow.runtime.events :as events]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.connections :as connections]
            [tolglow.demo :as demo]
            [tolglow.output-response :as response]
            [tolglow.events :as show-events]
            [tolglow.show :as show]
            [tolglow.show.scene-draft :as draft])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(def blue
  {:id :blue :version 1
   :outputs {:color (demo/constant [0.0 0.0 1.0]) :dimmer (demo/constant 1.0)}})

(def edits
  [{:op :registry/publish :kind :effects :definition blue}
   {:op :cue/put :cue {:id :blue-a :effect-id :blue :selector {:fixture-ids [:head-1]}}}
   {:op :cue/launch :cue-id :blue-a}
   {:op :effect/launch :effect-id :blue :launch {:targets [:head-2]}}])

(defn- envelope [model command-id revision time-ms]
  {:command-id command-id :show-id (:show-id model) :epoch (:epoch model)
   :source {:adapter :repl :session-id "test"} :time-ms time-ms :expected-draft-revision revision})

(deftest staged-content-commits-as-one-transaction
  (let [base (demo/model)
        {empty-draft :draft} (draft/stage base nil {:draft-id "scene" :operations []} 0)
        {:keys [ack] staged :draft} (draft/stage base empty-draft {:draft-id "scene" :operations edits
                                                                   :expected-draft-revision 0} 0)
        before (events/begin (-> base (assoc :time-ms 500) (assoc-in [:transport :beat] 1)))
        applied (draft/apply-draft before staged (envelope before "take-1" 1 500))
        instances (sort-by :order (vals (get-in applied [:model :instances])))]
    (is (= [:accepted 1] [(:status ack) (:draft-revision ack)]))
    (is (= edits (mapv :request (:steps staged))))
    (is (empty? (:instances base)))
    (is (= :accepted (get-in applied [:ack :status])))
    (testing "one revision and one retry/history entry for the whole scene"
      (is (= (inc (:revision before)) (get-in applied [:model :revision])))
      (is (= (conj (get-in before [:control :history-order]) "take-1")
             (get-in applied [:model :control :history-order])))
      (is (= :scene-draft/apply (get-in applied [:model :control :history "take-1" :command :op]))))
    (is (= [500 500] (mapv :started-at-ms instances)))
    (is (every? #(== 1 (:started-at-beat %)) instances))
    (is (= [[:head-1] [:head-2]] (mapv :targets instances)))
    (is (= [:registry/published :registry/published :instance/launched :instance/launched :scene-draft/applied]
           (mapv (comp :type :event) (events/pending (:model applied)))))
    (is (= 1 (count (distinct (map :emitter (events/pending (:model applied)))))))
    (testing "a retried transaction returns its receipt without applying again"
      (let [again (draft/apply-draft (:model applied) staged (envelope before "take-1" 1 500))]
        (is (identical? (:model applied) (:model again)))
        (is (= (:ack applied) (:ack again)))))))

(deftest stale-or-invalid-transactions-preserve-the-owner-model
  (let [base (demo/model)
        group-edits [(assoc-in (second edits) [:cue :selector] {:group-id :blue-room})
                     (nth edits 2)]
        grouped (-> base
                    (assoc-in [:registry :effects :blue] blue)
                    (assoc-in [:extensions :tolglow.lighting-scenes/control :groups :blue-room :fixture-ids] [:head-1]))
        staged (:draft (draft/stage grouped nil {:draft-id "scene" :operations group-edits} 0))]
    (doseq [[code current] [[:stale-epoch (update grouped :epoch inc)]
                            [:stale-registry (assoc-in grouped [:registry :effects :blue :version] 2)]
                            [:stale-patch (update-in grouped [:rig :fixtures] pop)]
                            [:stale-targets (assoc-in grouped [:extensions :tolglow.lighting-scenes/control :groups
                                                              :blue-room :fixture-ids] [:head-2])]]]
      (let [current (events/begin current)
            command (assoc (envelope current "take-1" 0 0) :epoch (:epoch grouped))
            result (draft/apply-draft current staged command)]
        (is (= code (get-in result [:ack :code])) (str code))
        (is (identical? current (:model result)))))
    (let [stale (draft/apply-draft grouped staged (envelope grouped "take-1" 1 0))]
      (is (= :stale-draft (get-in stale [:ack :code])))
      (is (identical? grouped (:model stale))))
    (testing "a different draft or an outdated revision cannot replace the staged one"
      (is (= :draft-active (get-in (draft/stage grouped staged {:draft-id "other" :operations []} 0) [:ack :code])))
      (is (= :stale-draft (get-in (draft/stage grouped staged {:draft-id "scene" :operations []
                                                               :expected-draft-revision 3} 0) [:ack :code]))))
    (testing "A late invalid operation prevents any draft from being installed"
      (doseq [request [{:op :cue/launch :cue-id :missing}
                       {:op :cue/launch :cue-id :blue-a :grid {:beats 1}}
                       {:op :cue/launch :cue-id :blue-a :launch {:mode :held}}
                       {:op :cue/launch :cue-id :blue-a :launch {:targets [:unknown]}}
                       {:op :show/restart}]]
        (let [result (draft/stage base nil {:draft-id "scene" :operations (conj edits request)} 0)]
          (is (= :rejected (get-in result [:ack :status])))
          (is (nil? (:draft result))))))))

(defn- near? [expected actual] (< (abs (- expected actual)) 1.0e-6))

(deftest grid-boundaries-follow-the-transport-meter
  (is (== 4 (draft/grid-boundary {:bars 1} {:beat 1.25})))
  (is (== 4 (draft/grid-boundary {:bars 1} {:beat 4})))
  (is (== 6 (draft/grid-boundary {:beats 3} {:beat 4.5 :meter {:beats-per-bar 3}})))
  (is (thrown? clojure.lang.ExceptionInfo (draft/grid-boundary {:ms 100} {:beat 0}))))

(deftest a-boundary-inside-the-cycle-commits-on-its-exact-beat
  (let [commit (fn [& args] ((juxt :time-ms :beat) (apply draft/boundary-commit args)))]
    (let [[time-ms beat] (commit {:beat 4.02 :bpm 120} 2000 4 0)]
      (is (near? 1990.0 time-ms))
      (is (== 4 beat)))
    (testing "rounding in the boundary time never moves the beat off the grid"
      (let [[time-ms beat] (commit {:beat 1.0477855364105344 :bpm 90} 467029.09608858987 1.0 0)]
        (is (near? 466997.2390643 time-ms))
        (is (== 1.0 beat))))
    (testing "a boundary before the cycle commits at the cycle's first time and that time's beat"
      (let [[time-ms beat] (commit {:beat 4.02 :bpm 120} 2000 4 1995)]
        (is (== 1995 time-ms))
        (is (near? 4.01 beat)))
      (is (= [2000 4.02] (commit {:beat 4.02 :bpm 120} 2000 4 2000))))
    (testing "without a tempo the boundary commits now"
      (is (= [2000 4] (commit {:beat 4.02} 2000 4 0))))))

;; Runtime evidence. Each runtime renders the same deterministic show at the
;; same logical frame times; a sink captures every live packet. Tests wait for
;; each audition frame so that every live frame has a matching private one.

(def ^:private frame-ms 25)

(defn- runtime
  ([model] (runtime model {:max-live-share ##Inf}))
  ([model audition] (runtime model audition nil))
  ([model audition options]
   (let [sent (atom [])]
     {:sent sent
      :runtime (show/create-runtime (cond-> (merge {:workspace-options nil :audition audition
                                                    :sink {:send! (fn [packets frame]
                                                                    (swap! sent conj [frame (update-vals packets vec)]))}}
                                                   options)
                                      ;; The eight beams in clear air: a fog machine's venue estimate
                                      ;; follows the wall clock on a sink, so two runs never compare equal.
                                      true (assoc :model (or model (demo/model)))))})))

(defn- submit [{:keys [runtime]} command]
  (show/submit! runtime (assoc command :source {:adapter :repl :session-id "test"})))

(defn- tick [{:keys [runtime]} time-ms]
  (show/tick! runtime time-ms)
  (is (show/await-audition runtime 5000)))

(defn- receipt [reply] (deref reply 1000 :timeout))

(defn- view [{:keys [runtime]}] (show/snapshot runtime))

(defn- model-of [{:keys [runtime]}] (:model @(:state runtime)))

(defn- launch-live! [rt]
  (let [launch (submit rt {:op :cue/launch :cue-id :ember :command-id "live"})]
    (tick rt frame-ms)
    (:instance-id (receipt launch))))

(defn- operations [live-id]
  (into [{:op :instance/end :instance-id live-id}] edits))

(defn- run-capture [audition?]
  (let [rt (runtime nil)]
    (try
      (let [live-id (launch-live! rt)
            staged (when audition?
                     (submit rt {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)}))
            frames (doall (for [time-ms (range 50 301 frame-ms)]
                            (do (tick rt time-ms) (view rt))))]
        {:ack (some-> staged receipt) :frames frames :sent @(:sent rt) :model (model-of rt)
         :draft (show/scene-draft (:runtime rt))})
      (finally (show/stop! (:runtime rt))))))

(deftest an-audition-changes-room-preview-without-changing-live-packets
  (let [live (run-capture false)
        auditioned (run-capture true)
        blue? #(= [0.0 0.0 1.0] (get-in % [:values :head-1 :emitted-color]))]
    (is (= :accepted (get-in auditioned [:ack :status])))
    (is (= 12 (count (:sent live)) (count (:sent auditioned))))
    (is (= (:sent live) (:sent auditioned)) "every live packet byte is unchanged")
    (is (= (:model live) (:model auditioned)) "the committed show model is unchanged")
    (is (= (map :output (:frames live)) (map :output (:frames auditioned))) "live preview values stay live")
    (is (every? #(= {:id "scene" :revision 0} (get-in % [:draft-output :draft])) (:frames auditioned)))
    (is (every? (comp nil? :draft-output) (:frames live)))
    (is (blue? (:draft-output (last (:frames auditioned)))))
    (is (not (blue? (:output (last (:frames auditioned))))))
    (is (= :auditioning (get-in auditioned [:draft :status])))
    (is (= {:rendered 11 :skipped 0} (get-in auditioned [:draft :frames])))
    (is (= [:instance/end :registry/publish :cue/put :cue/launch :effect/launch]
           (mapv :op (get-in auditioned [:draft :draft :operations]))))))

(defn- smoothed-show []
  (assoc-in (demo/model) [:settings :output-response]
            (response/settings {:enabled? true :global {:attack {:beats 2} :release {:beats 1}}})))

(deftest audition-frames-match-the-show-after-applying-at-the-same-time
  ;; Output response keeps per-fixture state from frame to frame, and the
  ;; released live cue follows its envelope. The audition must advance both.
  (let [audition (runtime (smoothed-show)) applied (runtime (smoothed-show))]
    (try
      (let [live-id (launch-live! audition)
            _ (launch-live! applied)
            _ (doseq [time-ms [50 75 100]] (tick audition time-ms) (tick applied time-ms))
            staged (submit audition {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})
            _ (submit applied {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})
            taken (submit applied {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                   :command-id "take"})
            frames (doall (for [time-ms (range 125 551 frame-ms)]
                            (do (tick audition time-ms) (tick applied time-ms)
                                [(view audition) (view applied)])))]
        (is (= :accepted (:status (receipt staged))))
        (is (= :accepted (:status (receipt taken))))
        (doseq [[auditioned committed] frames]
          (is (= {:id "scene" :revision 0} (get-in auditioned [:draft-output :draft])))
          (is (nil? (:draft-output committed)))
          (is (= (get-in committed [:output :values]) (get-in auditioned [:draft-output :values]))))
        (testing "the response smoothing is still moving, so frames were not frozen"
          (let [levels (map #(get-in (first %) [:draft-output :values :head-1 :emitted-color 2]) frames)]
            (is (apply < (take 6 levels))))))
      (finally (show/stop! (:runtime audition)) (show/stop! (:runtime applied))))))

(defn- midi-clocked
  "A runtime whose MIDI clock input the test feeds by hand."
  [model]
  (let [opened (promise)]
    (assoc (runtime model {:max-live-share ##Inf}
                    {:sync-options {:midi-factory (fn [_ _]
                                                    {:open! (fn [receive!] (deliver opened receive!) :captured)
                                                     :close! (fn [_])})}})
           :opened opened)))

(defn- follow-midi-clock!
  "Select the MIDI clock and start it from beat zero at time-ms, at 120 BPM."
  [{:keys [runtime opened]} time-ms]
  (show/sync-action! runtime :configure {:selected-source :midi-clock :midi {:enabled? true :input-index 0}})
  (show/sync-action! runtime :start {})
  (let [receive! (deref opened 2000 nil)
        message! (fn [at bytes]
                   (receive! {:type :midi/message :source-id :midi-clock :time-ms at :bytes bytes}))]
    (message! time-ms [0xfa])
    (doseq [i (range 25)] (message! (+ time-ms (* i (/ 500.0 24))) [0xf8]))
    (is (session/flush! (connections/sync (:connections runtime))))))

(deftest an-audition-follows-a-transport-jump-with-the-live-show
  ;; Selecting an external clock moves the beat backwards. The live show
  ;; rebases its musical anchors, so a timed cue keeps its elapsed beats; the
  ;; private timeline must follow with the same offset.
  (let [audition (midi-clocked (smoothed-show)) applied (midi-clocked (smoothed-show))
        both (fn [time-ms] (tick audition time-ms) (tick applied time-ms))
        timed {:op :cue/launch :cue-id :indigo :launch {:mode :timed :duration {:beats 2}}}
        indigo (fn [model] (some #(when (= :indigo (:cue-id %)) (:phase %)) (vals (:instances model))))]
    (try
      (let [live-id (launch-live! audition)
            _ (launch-live! applied)
            _ (run! both (range 50 1001 frame-ms))
            scene {:op :scene-draft/stage :draft-id "scene" :operations (conj (operations live-id) timed)}
            staged (submit audition scene)
            _ (submit applied scene)
            taken (submit applied {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                   :command-id "take"})
            _ (run! both (range 1025 1101 frame-ms))
            manual-beat (get-in (model-of audition) [:transport :beat])
            _ (run! #(follow-midi-clock! % 1100) [audition applied])
            frames (doall (for [time-ms (range 1600 2701 frame-ms)]
                            (do (both time-ms)
                                {:auditioned (view audition) :committed (view applied)
                                 :private (indigo (get-in @(:scene-draft (:runtime audition)) [:frame :model]))
                                 :applied (indigo (model-of applied))})))]
        (is (= [:accepted :accepted] (mapv (comp :status receipt) [staged taken])))
        (is (= [:midi-clock :midi-clock] (mapv #(get-in (model-of %) [:transport :source]) [audition applied])))
        (is (< (get-in (first frames) [:committed :transport :beat]) manual-beat) "the live beat moved backwards")
        (is (= {:status :auditioning :frames {:rendered 49 :skipped 0}}
               (select-keys (show/scene-draft (:runtime audition)) [:status :frames :error])))
        (doseq [{:keys [auditioned committed]} frames]
          (is (= (get-in committed [:output :values]) (get-in auditioned [:draft-output :values]))))
        (testing "the timed cue ends after its two beats on both timelines"
          (is (= (map :applied frames) (map :private frames)))
          (is (= [:running :releasing] (dedupe (map :applied frames))))))
      (finally (show/stop! (:runtime audition)) (show/stop! (:runtime applied))))))

(def ^:private counter
  {:id :counter :version 1 :name "Counter wash" :targets [:head-3]
   :params {:level {:type :number :default 0.4 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- stateful-show []
  (-> (smoothed-show)
      (assoc-in [:registry :effects :counter] counter)
      (assoc-in [:registry :cues :counter] {:id :counter :version 1 :effect-id :counter
                                           :priority 20 :reload-policy :migrate})))

(defn- accepted! [rt time-ms type payload]
  (let [reply (show/submit! (:runtime rt) type payload)]
    (tick rt time-ms)
    (is (= :accepted (:status (receipt reply))) (pr-str type payload))
    (receipt reply)))

(deftest an-audition-leaves-stateful-live-frames-and-caches-untouched
  ;; The live show carries state from frame to frame: output smoothing, a
  ;; waveform on a parameter, a waveform on layer priority with hysteresis and
  ;; a running :migrate cue. The draft reloads that cue, ends a live cue and
  ;; launches new ones, so its private timeline diverges on every one of them.
  (let [plain (runtime (stateful-show)) auditioned (runtime (stateful-show))
        source {:adapter :repl :session-id "test"}
        sweep {:type :lfo :waveform :triangle :period {:beats 2} :phase-reference :transport}
        reload {:op :registry/publish :kind :effects
                :definition (assoc counter :version 2
                                   :state-migration {:from {1 [{:op :default :path [:frames] :value 4}]}})}
        compiled #(count @(:cache @(:compiler-context (:runtime %))))
        frame-state #(-> @(:state (:runtime %))
                         (select-keys [:keyframes :modulation-view :resolved-param-overrides :parameter-samples])
                         (update :parameter-samples dissoc :plans))]
    (try
      (let [[ember counter-id]
            (last (for [rt [plain auditioned]]
                    (let [launch (fn [time-ms cue-id]
                                   (:instance-id (accepted! rt time-ms :command
                                                            {:op :cue/launch :cue-id cue-id :source source
                                                             :command-id (str "live-" (name cue-id))})))
                          ember (launch 25 :ember)
                          counter-id (launch 50 :counter)]
                      (launch 75 :indigo)
                      (accepted! rt 100 :modulation-bind
                                 {:instance-id ember :param :level :binding (assoc sweep :from 0.1 :to 0.9)})
                      (accepted! rt 125 :modulation-bind
                                 {:instance-id ember :param :layer/priority
                                  :binding (assoc sweep :period {:beats 1} :from -1 :to 1 :hysteresis {:band 0})})
                      [ember counter-id])))
            staged (submit auditioned {:op :scene-draft/stage :draft-id "scene"
                                       :operations (into [reload {:op :instance/end :instance-id ember}] edits)})]
        (doseq [time-ms (range 150 1151 frame-ms)] (tick plain time-ms) (tick auditioned time-ms))
        (is (= :accepted (:status (receipt staged))))
        (is (= @(:sent plain) @(:sent auditioned)) "every live packet byte is unchanged")
        (is (< 20 (count (distinct (map second @(:sent plain))))) "the live frames keep moving")
        (is (= (model-of plain) (model-of auditioned)))
        (is (= (frame-state plain) (frame-state auditioned)))
        (is (contains? #{-1 0 1} (get-in (frame-state auditioned) [:parameter-samples :priorities ember :value]))
            "layer-priority hysteresis is still carried by the live frame state")
        (testing "the private timeline took the reload; the live instance did not"
          (let [private (get-in @(:scene-draft (:runtime auditioned)) [:frame :model :instances counter-id])
                live (get-in (model-of auditioned) [:instances counter-id])]
            (is (= [2 {:frames 4}] ((juxt :effect-version :state) private)))
            (is (= 1 (:effect-version live)))
            (is (nil? (:reload-fault private)))))
        (testing "compiled effects and migrations stay in the audition's own caches"
          (is (= (compiled plain) (compiled auditioned)))
          (is (empty? @(:state-migrations (:runtime auditioned))))
          (is (= 1 (count @(get-in @(:scene-draft (:runtime auditioned)) [:caches :state-migrations])))))
        (is (= {:rendered 41 :skipped 0} (:frames (show/scene-draft (:runtime auditioned))))))
      (finally (show/stop! (:runtime plain)) (show/stop! (:runtime auditioned))))))

(defn- ramp! [rt time-ms id ramp]
  (accepted! rt time-ms :command
             (merge {:op :param/ramp :event-id id :command-id id :source {:adapter :repl :session-id "test"}} ramp)))

(deftest an-audition-follows-the-live-master-ramp
  ;; Master follows the live show in an audition. A master ramp is a frame
  ;; overlay, so the audition must take its current value, not the committed
  ;; master, or the Room would stay at full level through a live fade.
  (let [audition (runtime nil) applied (runtime nil)
        both (fn [time-ms] (tick audition time-ms) (tick applied time-ms))
        blue-level #(get-in % [:values :head-1 :emitted-color 2])]
    (try
      (let [live-id (launch-live! audition)
            _ (launch-live! applied)
            _ (run! both [50 75 100])
            _ (run! #(ramp! % 125 "fade" {:target :master :to 0.2 :over {:beats 2}}) [audition applied])
            staged (submit audition {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})
            _ (submit applied {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})
            taken (submit applied {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                   :command-id "take"})
            frames (doall (for [time-ms (range 150 1401 frame-ms)]
                            (do (both time-ms)
                                {:auditioned (view audition) :committed (view applied)
                                 :master (:master (model-of audition))
                                 :ramps (count (:ramps (show/schedule (:runtime audition))))})))
            during (take-while #(pos? (:ramps %)) frames)
            after (drop (count during) frames)]
        (is (= [:accepted :accepted] (mapv (comp :status receipt) [staged taken])))
        (is (< 30 (count during)) "the fade spans most of two beats")
        (is (every? #(== 1.0 (:master %)) during) "the committed master does not move while the ramp runs")
        (is (seq after))
        (is (every? #(== 0.2 (:master %)) after) "the live owner committed the target")
        (doseq [{:keys [auditioned committed]} frames]
          (is (= (get-in committed [:output :values]) (get-in auditioned [:draft-output :values]))))
        (testing "the Room fades with the ramp and lands on the committed level without a step"
          (let [levels (map (comp blue-level :draft-output :auditioned) frames)]
            (is (apply > (map (comp blue-level :draft-output :auditioned) (drop 4 during))))
            (is (apply >= levels))
            (is (near? 0.2 (last levels))))))
      (finally (show/stop! (:runtime audition)) (show/stop! (:runtime applied))))))

(deftest an-audition-leaves-ramps-to-the-live-show
  ;; The audition holds no schedule. Live ramps run, commit and are recorded
  ;; exactly as without a draft. Parameter, opacity and variable ramps edit
  ;; state the draft's snapshot does not follow, so the Room does not show them.
  (let [plain (runtime nil) auditioned (runtime nil)
        both (fn [time-ms] (tick plain time-ms) (tick auditioned time-ms))
        private-ember #(get-in @(:scene-draft (:runtime auditioned)) [:frame :model :instances %])
        red-level #(get-in % [:values :head-3 :emitted-color 0])]
    (try
      (let [live-id (launch-live! plain)
            _ (launch-live! auditioned)
            _ (doseq [rt [plain auditioned]]
                (accepted! rt 50 :command {:op :variable/set :variable :mood :value 0.0 :command-id "mood-zero"
                                           :source {:adapter :repl :session-id "test"}}))
            _ (run! both (range 75 301 frame-ms))
            staged (submit auditioned {:op :scene-draft/stage :draft-id "scene" :operations edits})
            _ (both 325)
            staged-ember (get-in (model-of auditioned) [:instances live-id])
            _ (doseq [rt [plain auditioned]]
                (ramp! rt 350 "dip" {:instance-id live-id :param :level :to 0.1 :over {:beats 1}})
                (ramp! rt 375 "veil" {:target :opacity :instance-id live-id :to 0.5 :over {:beats 1}})
                (ramp! rt 400 "mood" {:target :variable :variable :mood :to 1.0 :over {:ms 400}}))
            frames (doall (for [time-ms (range 425 1201 frame-ms)]
                            (do (both time-ms)
                                {:plain (show/schedule (:runtime plain)) :auditioned (show/schedule (:runtime auditioned))
                                 :live (red-level (:output (view auditioned)))
                                 :room (red-level (:draft-output (view auditioned)))
                                 :private (select-keys (private-ember live-id) [:params :system])})))]
        (is (= :accepted (:status (receipt staged))))
        (testing "every ramp runs and completes on the live owner, with or without the draft"
          (is (= (map :plain frames) (map :auditioned frames)))
          (is (= 3 (count (:ramps (:plain (first frames))))))
          (is (empty? (:ramps (:plain (last frames)))))
          (is (= #{"dip" "veil" "mood"}
                 (into #{} (comp (filter #(= :completed (:status %))) (map :event-id))
                       (:recent (:auditioned (last frames))))))
          (is (= @(:sent plain) @(:sent auditioned)) "every live packet byte is unchanged")
          (is (= (model-of plain) (model-of auditioned)))
          (is (= [0.1 0.5 1.0] [(get-in (model-of auditioned) [:instances live-id :params :level])
                                (get-in (model-of auditioned) [:instances live-id :system :opacity])
                                (get-in (model-of auditioned) [:variables :mood])])))
        (testing "the private timeline keeps the values it was staged with"
          (is (apply > (map :live (take 12 frames))) "the live cue is dipping")
          (is (apply == (map :room frames)) "the Room shows the cue at its staged level")
          (is (every? #(= (get-in staged-ember [:params :level]) (get-in % [:private :params :level])) frames))
          (is (every? #(= (get-in staged-ember [:system :opacity]) (get-in % [:private :system :opacity])) frames))
          (is (nil? (get-in @(:scene-draft (:runtime auditioned)) [:frame :model :event-subscribers])))
          (is (= 0.0 (get-in @(:scene-draft (:runtime auditioned)) [:frame :model :variables :mood]))))
        (is (= :auditioning (:status (show/scene-draft (:runtime auditioned))))))
      (finally (show/stop! (:runtime plain)) (show/stop! (:runtime auditioned))))))

(deftest a-held-audition-frame-never-blocks-or-changes-live-frames
  ;; The first audition frame is held open on its worker. Every live tick must
  ;; still return, so the test needs no wall-clock bound.
  (let [render @#'show/render-audition-frame
        entered (CountDownLatch. 1) release (CountDownLatch. 1)
        untouched (runtime nil) held (runtime nil)
        times (range 50 551 frame-ms)
        frames #(:frames (show/scene-draft (:runtime held)))]
    (try
      (with-redefs [show/render-audition-frame (fn [& args]
                                                 (.countDown entered)
                                                 (.await release 10 TimeUnit/SECONDS)
                                                 (apply render args))]
        (let [live-id (launch-live! untouched)
              _ (launch-live! held)
              staged (submit held {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})]
          (doseq [time-ms times]
            (show/tick! (:runtime untouched) time-ms)
            (show/tick! (:runtime held) time-ms))
          (is (= :accepted (:status (receipt staged))))
          (is (.await entered 5 TimeUnit/SECONDS))
          (testing "every live tick returned while the first audition frame was still rendering"
            (is (= 1 (.getCount release)))
            (is (= {:rendered 0 :skipped (dec (count times))} (frames)) "busy frames are skipped and counted")
            (is (nil? (:draft-output (view held)))))
          (.countDown release)
          (is (show/await-audition (:runtime held) 5000))
          (is (= {:rendered 1 :skipped (dec (count times))} (frames)))
          (is (some? (:draft-output (view held))))
          (is (= @(:sent untouched) @(:sent held)) "live packets are unchanged")
          (is (= (get-in @(:state (:runtime untouched)) [:cadence :state])
                 (get-in @(:state (:runtime held)) [:cadence :state])) "live cadence state matches")))
      (finally (.countDown release) (show/stop! (:runtime untouched)) (show/stop! (:runtime held))))))

(deftest a-live-frame-over-its-share-skips-the-audition
  ;; With no share to spare, every live frame is over budget.
  (let [rt (runtime nil {:max-live-share 0})]
    (try
      (let [live-id (launch-live! rt)
            staged (submit rt {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})]
        (run! #(tick rt %) (range 50 301 frame-ms))
        (is (= :accepted (:status (receipt staged))))
        (is (= {:status :auditioning :frames {:rendered 0 :skipped 11}}
               (select-keys (show/scene-draft (:runtime rt)) [:status :frames])))
        (is (nil? (:draft-output (view rt)))))
      (finally (show/stop! (:runtime rt))))))

(defn- schedule-on-bar! [rt]
  (let [live-id (launch-live! rt)
        staged (submit rt {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})
        _ (tick rt 630)
        scheduled (submit rt {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                              :command-id "on-the-one" :grid {:bars 1}})]
    (tick rt 660)
    (is (= :accepted (:status (receipt staged))))
    (is (= [:scheduled 4.0] ((juxt :status (comp double :due-beat)) (receipt scheduled))))
    (doseq [time-ms (range 690 1981 30)] (tick rt time-ms))
    live-id))

(deftest a-quantized-apply-lands-on-the-bar-boundary
  (let [rt (runtime nil)]
    (try
      (let [live-id (schedule-on-bar! rt)
            before (model-of rt)]
        (is (= :scheduled (:status (show/scene-draft (:runtime rt)))))
        (is (contains? (:instances before) live-id) "nothing commits before the boundary")
        (tick rt 2010)
        (let [model (model-of rt)
              launched (filter #(= :blue (:effect-id %)) (vals (:instances model)))]
          (is (= 2 (count launched)))
          (is (every? #(near? 2000 (:started-at-ms %)) launched) "the logical time the transport crossed beat 4")
          (is (every? #(== 4 (:started-at-beat %)) launched))
          (is (= :releasing (get-in model [:instances live-id :phase])))
          (is (== 2010 (:time-ms model)))
          (is (near? 4.02 (get-in model [:transport :beat])) "the sampled transport is restored")
          (is (= (inc (:revision before)) (:revision model)) "one revision for the whole scene")
          (is (= "on-the-one" (last (get-in model [:control :history-order]))))
          (is (= {:status :applied :command-id "on-the-one" :due-beat 4.0 :beat 4.0}
                 (-> (show/scene-draft (:runtime rt)) :last-outcome
                     (select-keys [:status :command-id :due-beat :beat])
                     (update :due-beat double) (update :beat double))))
          (is (nil? (:draft-output (view rt))))))
      (finally (show/stop! (:runtime rt))))))

(deftest a-phase-nudge-keeps-a-quantized-apply-and-a-backward-seek-misses-it
  ;; #936: a same-source phase nudge keeps the scheduled bar. A large shift
  ;; or source epoch change misses the bar.
  (doseq [[label back epoch? status] [["quarter-beat nudge" 3.78 false :applied]
                                     ["large seek" 3.5 false :missed]
                                     ["short explicit seek" 3.94 true :missed]]]
    (testing label
      (let [rt (runtime nil)
            manager (connections/sync (:connections (:runtime rt)))
            outcome (if (= :applied status)
                      {:status :applied :due-beat 8.0 :beat 8.0}
                      {:status :missed :code :clock-changed :due-beat 8.0})
            clock! (fn [position time-ms & [discontinuity?]]
                     (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms time-ms
                                                        :beat position :bpm 120 :playing? true :confidence 1
                                                        :discontinuity? (boolean discontinuity?)})
                     (tick rt time-ms))]
        (try
          (let [live-id (launch-live! rt)
                staged (submit rt {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})]
            (sync/select-source! manager :midi-clock)
            (clock! 4.01 50)
            (let [scheduled (submit rt {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                        :command-id "bar-2" :grid {:bars 1}})]
              (clock! 4.03 75)
              (is (= :accepted (:status (receipt staged))))
              (is (= [:scheduled 8.0] ((juxt :status (comp double :due-beat)) (receipt scheduled)))))
            (clock! back 100 epoch?)
            (clock! 7.9 125)
            (is (contains? (:instances (model-of rt)) live-id) "nothing commits on the bar crossed again")
            (clock! 8.02 150)
            (is (= outcome (-> (show/scene-draft (:runtime rt)) :last-outcome
                               (select-keys (keys outcome))
                               (update :due-beat double)
                               (cond-> (:beat outcome) (update :beat double)))))
            (is (= (if (= :applied status) 2 0) (count (filter #(= :blue (:effect-id %)) (vals (:instances (model-of rt))))))))
          (finally (show/stop! (:runtime rt))))))))

(deftest queued-input-before-the-boundary-is-applied-first
  (let [rt (runtime nil)]
    (try
      (schedule-on-bar! rt)
      (let [before (model-of rt)
            dropped (submit rt {:op :scene-draft/discard :draft-id "scene"})]
        (tick rt 2010)
        (is (= [:accepted "on-the-one"] ((juxt :status :cancelled-apply) (receipt dropped))))
        (is (not-any? #(= :blue (:effect-id %)) (vals (:instances (model-of rt)))))
        (is (= (:revision before) (:revision (model-of rt))))
        (is (nil? (show/scene-draft (:runtime rt)))))
      (finally (show/stop! (:runtime rt))))))

(deftest a-failed-cycle-does-not-report-an-apply
  (let [rt (runtime nil)]
    (try
      (schedule-on-bar! rt)
      (let [before (model-of rt)]
        (with-redefs [show-events/commit (fn [& _] (throw (ex-info "cycle failed" {})))]
          (is (thrown? clojure.lang.ExceptionInfo (show/tick! (:runtime rt) 2010))))
        (is (= :scheduled (:status (show/scene-draft (:runtime rt)))) "the draft still waits for its boundary")
        (is (nil? (:last-outcome (show/scene-draft (:runtime rt)))))
        (is (= before (model-of rt))))
      (finally (show/stop! (:runtime rt))))))

(defn- stage-live! [rt]
  (let [live-id (launch-live! rt)
        staged (submit rt {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})]
    (run! #(tick rt %) [50 75])
    (is (= :accepted (:status (receipt staged))))
    (is (some? (:draft-output (view rt))))
    live-id))

(deftest a-changed-dependency-marks-the-draft-stale
  ;; Apply refuses a draft whose rig, definitions or materials changed. The
  ;; audition reports the same refusal as soon as the change commits.
  (doseq [[code change!]
          [[:stale-patch #(show/submit! (:runtime %) :rig (update (:rig (view %)) :fixtures pop))]
           [:stale-registry #(submit % {:op :cue/put :cue {:id :ember-again :effect-id :ember}})]
           [:stale-prefabs #(show/submit! (:runtime %) :settings
                                          {:scope :prefabs
                                           :values {:definitions {:tour/copper {:name "Copper screen" :mode :multiply
                                                                                :inputs {:factor 0.8} :glsl "factor"}}}})]]]
    (testing code
      (let [rt (runtime nil)]
        (try
          (stage-live! rt)
          (let [scheduled (submit rt {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                      :command-id "on-the-one" :grid {:bars 1}})
                _ (tick rt 100)
                changed (change! rt)
                _ (tick rt 125)
                rendered (get-in (show/scene-draft (:runtime rt)) [:frames :rendered])]
            (is (= :scheduled (:status (receipt scheduled))))
            (is (= :accepted (:status (receipt changed))))
            (run! #(tick rt %) [150 175])
            (is (= {:status :stale :stale code :frames {:rendered rendered :skipped 0}}
                   (select-keys (show/scene-draft (:runtime rt)) [:status :stale :frames]))
                "the audition stops instead of showing a draft that cannot be applied")
            (is (nil? (:draft-output (view rt))))
            (let [refused (submit rt {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                      :command-id "now"})]
              (tick rt 200)
              (is (= :apply-pending (:code (receipt refused)))))
            (run! #(tick rt %) (range 1975 2051 frame-ms))
            (is (= {:status :missed :code code :command-id "on-the-one"}
                   (select-keys (:last-outcome (show/scene-draft (:runtime rt))) [:status :code :command-id]))
                "the scheduled apply reports the same refusal at its boundary")
            (is (not-any? #(= :blue (:effect-id %)) (vals (:instances (model-of rt))))))
          (finally (show/stop! (:runtime rt))))))))

(deftest a-restart-or-restore-drops-the-draft-and-its-scheduled-apply
  (doseq [[label replace!]
          [["restart" #(submit % {:op :show/restart :command-id "restart"})]
           ["restore" #(let [file (java.io.File/createTempFile "tolglow-draft-" ".transit")]
                         (try (show/save-show! (:runtime %) (str file))
                              (show/load-show! (:runtime %) (str file))
                              (finally (.delete file))))]]]
    (testing label
      (let [rt (runtime nil)]
        (try
          (stage-live! rt)
          (let [scheduled (submit rt {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0
                                      :command-id "on-the-one" :grid {:bars 1}})
                _ (tick rt 100)
                epoch (:epoch (model-of rt))
                replaced (replace! rt)]
            (tick rt 125)
            (is (= :scheduled (:status (receipt scheduled))))
            (is (= :accepted (:status (deref replaced 2000 :timeout))))
            (is (= (inc epoch) (:epoch (model-of rt))))
            (is (nil? @(:scene-draft (:runtime rt))))
            (is (nil? (show/scene-draft (:runtime rt))))
            (is (nil? (:draft-output (view rt))))
            (let [late (submit rt {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0})
                  time-ms (:time-ms (model-of rt))]
              (run! #(tick rt %) (range (+ time-ms 25) (+ time-ms 2101) frame-ms))
              (is (= :no-draft (:code (receipt late))))
              (is (nil? @(:scene-draft (:runtime rt))) "the old boundary passes without an outcome")
              (is (not-any? #(= :blue (:effect-id %)) (vals (:instances (model-of rt)))))))
          (finally (show/stop! (:runtime rt))))))))

(deftest only-the-same-apply-replays-its-receipt
  (let [rt (runtime nil)
        take! (fn [time-ms draft-id command-id]
                (let [reply (submit rt {:op :scene-draft/apply :draft-id draft-id :expected-draft-revision 0
                                        :command-id command-id})]
                  (tick rt time-ms)
                  (receipt reply)))]
    (try
      (stage-live! rt)
      (testing "the ID of another command is a conflict, not a success"
        (is (= [:rejected :command-id-conflict] ((juxt :status :code) (take! 100 "scene" "live"))))
        (is (= :auditioning (:status (show/scene-draft (:runtime rt)))))
        (is (not-any? #(= :blue (:effect-id %)) (vals (:instances (model-of rt))))))
      (let [taken (take! 125 "scene" "take")
            revision (:revision (model-of rt))]
        (is (= :accepted (:status taken)))
        (testing "a retry after the draft is gone returns the first receipt"
          (is (= taken (take! 150 "scene" "take")))
          (is (= revision (:revision (model-of rt)))))
        (testing "the same ID cannot apply a different draft"
          (let [staged (submit rt {:op :scene-draft/stage :draft-id "other"
                                   :operations [{:op :cue/launch :cue-id :indigo}]})]
            (tick rt 175)
            (is (= :accepted (:status (receipt staged))))
            (is (= [:rejected :command-id-conflict] ((juxt :status :code) (take! 200 "other" "take"))))
            (is (= "other" (get-in (show/scene-draft (:runtime rt)) [:draft :id])))
            (is (= revision (:revision (model-of rt)))))))
      (finally (show/stop! (:runtime rt))))))

(deftest discarding-a-draft-leaves-no-trace
  (let [untouched (runtime nil) discarded (runtime nil)]
    (try
      (let [live-id (launch-live! untouched)
            _ (launch-live! discarded)
            staged (submit discarded {:op :scene-draft/stage :draft-id "scene" :operations (operations live-id)})
            _ (doseq [time-ms [50 75]] (tick untouched time-ms) (tick discarded time-ms))
            dropped (submit discarded {:op :scene-draft/discard :draft-id "scene"})
            _ (doseq [time-ms [100 125 150]] (tick untouched time-ms) (tick discarded time-ms))
            late (submit discarded {:op :scene-draft/apply :draft-id "scene" :expected-draft-revision 0})]
        (tick discarded 175) (tick untouched 175)
        (is (= :accepted (:status (receipt staged))))
        (is (= [:accepted true] ((juxt :status :discarded?) (receipt dropped))))
        (is (= :no-draft (:code (receipt late))))
        (is (= @(:sent untouched) @(:sent discarded)))
        (is (= (model-of untouched) (model-of discarded)))
        (is (nil? (show/scene-draft (:runtime discarded))))
        (is (nil? @(:scene-draft (:runtime discarded))))
        (is (nil? (:draft-output (view discarded))))
        (is (= (:output (view untouched)) (:output (view discarded)))))
      (finally (show/stop! (:runtime untouched)) (show/stop! (:runtime discarded))))))
