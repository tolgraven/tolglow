(ns tolglow.native-show-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.gpu.expressions :as expressions]
            [afterglow.render.gpu.session :as gpu]
            [afterglow.render.gpu.movement :as movement]
            [clojure.test :refer [deftest is]]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.show :as show]))

(def wash {:id :shader-wash :version 1
           :params {:gain {:type :number :default 0.5 :bounds [0.0 1.0]}}
           :outputs {:color [0.5 0.25 0.0] :dimmer {:op :param :key :gain}}})

(def move-head {:id :shader-motion :version 1
                :outputs {:aim {:op :vec3 :args [{:op :position :axis :x} 0.5 2.0]}
                          :focus 0.75}})

(defn- run-commands! [runtime tick commands]
  (let [replies (mapv #(show/submit! runtime :command %) commands)]
    (show/tick! runtime tick)
    (mapv #(deref % 1000 ::timeout) replies)))

(defn- launch! [runtime]
  (let [commands (mapcat (fn [{:keys [id] :as definition}]
                           [{:op :registry/publish :kind :effects :definition definition}
                            {:op :cue/put :cue {:id id :effect-id id :reload-policy :preserve-state}}
                            {:op :cue/launch :cue-id id :launch {:mode :persistent}}]) [wash move-head])]
    (run-commands! runtime 0.0 commands)))

(defn- capture [frames]
  {:description {:type :capture}
   :send! (fn [universes frame] (swap! frames assoc frame (update-vals universes vec)))})

(defn- packed [bytes i]
  (+ (* 256 (bit-and 255 (nth bytes i))) (bit-and 255 (nth bytes (inc i)))))

(defn- comparable-frames? [cpu gpu]
  (and (= (set (keys cpu)) (set (keys gpu)))
       (every?
        (fn [[id {a 1}]]
          (let [b (get-in gpu [id 1]) motor-starts (set (for [fixture (range 8)] (+ 5 (* 12 fixture))))]
            (and (= (count a) (count b) 512)
                 (every? #(<= (abs (- (packed a %) (packed b %))) 1) motor-starts)
                 (every? #(= (get a %) (get b %))
                         (remove (into motor-starts (map inc motor-starts)) (range 512))))))
        cpu)))

(deftest configured-show-owns-and-releases-native-session
  (let [runtime (app/start! {:init {:components [:show] :modules [] :post []}
                             :hz 80 :show {:enabled true :compute-backend :native-gpu}})
        session (get-in runtime [:compute :session])]
    (try
      (is (= :native-gpu (get-in (show/snapshot runtime) [:status :compute :active])))
      (is (= 6 (get-in (show/snapshot runtime) [:status :compute :gpu-budget-ms])))
      (is (string? (:renderer (gpu/status session))))
      (finally (app/stop! runtime)))
    (is (:closed? (gpu/status session)))
    (is (zero? (:resident (gpu/status session))))))

(deftest deferred-pure-steps-share-one-program-for-complete-show-output
  (let [cpu-frames (atom {}) gpu-frames (atom {})
        cpu (show/create-runtime {:model (demo/model) :sink (capture cpu-frames) :workers 2})
        runtime (show/create-runtime {:model (demo/model) :sink (capture gpu-frames) :workers 2 :compute-backend :native-gpu :gpu-budget-ms 5000
                                      :gpu-options {:max-programs 2 :timeout-ms 500}})
        session (get-in runtime [:compute :session])
        rig (demo/fixtures)
        step ((:compile runtime) wash)
        ctx {:frame {:time-ms 0.0 :fixtures rig :transport {:beat 0.0 :bpm 120.0}}
             :instance {:id "one" :phase :running :started-at-ms 0.0 :params {}}
             :state {} :intents [] :assignments [] :contributions [] :done? false}]
    (try
      (is (= :native-gpu (get-in (show/snapshot runtime) [:status :compute :active])))
      (is (= (step ctx) (step ctx)))
      (is (= (mapv :id rig) (get-in (step ctx) [:contributions 0 :batch :target-ids])))
      (is (get-in (step ctx) [:contributions 0 :batch :field-request :group]))
      (is (zero? (:misses (gpu/status session))) "Computing pure effect requests never opens programs or issues draws")
      (doseq [host [cpu runtime]]
        (is (every? #(= :accepted (:status %)) (launch! host)))
        (show/tick! host 25.0))
      (is (comparable-frames? @cpu-frames @gpu-frames))
      (is (some pos? (map #(bit-and 255 %) (get-in (last (sort @gpu-frames)) [1 1]))))
      (let [status (get-in (show/snapshot runtime) [:status :compute])]
        (is (= 1 (get-in status [:session :resident])) "The wash and aim layers share one compiled program")
        (is (pos? (get-in status [:session :hits])))
        (is (pos? (:native-dispatches status)))
        (is (zero? (:cpu-fallbacks status))))
      (doseq [host [cpu runtime]]
        (is (every? #(= :accepted (:status %))
                    (run-commands! host 35.0 [{:op :registry/publish :kind :effects
                                               :definition (-> wash (assoc :version 2)
                                                               (assoc-in [:outputs :color] [0.0 0.125 0.75]))}]))))
      (is (= 2 (:effect-version (first (filter #(= :shader-wash (:cue-id %))
                                               (:instances (show/snapshot runtime)))))))
      (is (comparable-frames? @cpu-frames @gpu-frames))
      (gpu/close! session)
      (doseq [host [cpu runtime]] (show/tick! host 50.0))
      (is (= (val (last (sort @cpu-frames))) (val (last (sort @gpu-frames)))))
      (let [view (show/snapshot runtime)]
        (is (every? (complement :fault) (:instances view)))
        (is (= 2 (count (:instances view))))
        (is (= :cpu (get-in view [:status :compute :active])))
        (is (= :evaluate (get-in view [:status :compute :last-fallback :stage])))
        (is (pos? (get-in view [:status :compute :cpu-fallbacks]))))
      (finally (show/stop! runtime) (show/stop! cpu)))))

(deftest startup-cleanup-closes-an-acquired-session
  (let [acquired (atom nil) open! gpu/open!]
    (with-redefs [gpu/open! (fn [options] (reset! acquired (open! options)))]
      (is (thrown? Exception (show/create-runtime {:compute-backend :native-gpu :model {:rig :invalid}}))))
    (is (:closed? (gpu/status @acquired)))))

(deftest one-frame-budget-discards-late-output-across-show-restart
  (let [frames (atom {})
        runtime (show/create-runtime {:model (demo/model) :compute-backend :native-gpu :movement-backend :native-gpu :gpu-budget-ms 200
                                      :sink (capture frames) :workers 2})
        session (get-in runtime [:compute :session])
        entered (promise) release (promise) finished (promise)
        draws (atom 0) submit! gpu/submit! run! expressions/run-program!]
    (try
      (is (every? #(= :accepted (:status %)) (launch! runtime)))
      (is (= 2 (count (:instances (show/snapshot runtime)))))
      (with-redefs [gpu/submit! (fn [& args] (swap! draws inc) (apply submit! args))
                    expressions/run-program! (fn [& args]
                                               (deliver entered true)
                                               (deref release 10000 false)
                                               (try (apply run! args)
                                                    (finally (deliver finished true))))]
        ;; Change a captured uniform so the frame actually requires a new draw.
        (let [before (get-in (show/snapshot runtime) [:status :compute :deadline-fallbacks])
              id (:id (first (filter #(= :shader-wash (:cue-id %)) (:instances (show/snapshot runtime)))))
              ack (show/submit! runtime :command {:op :param/set :instance-id id :param :gain :value 0.7})
              tick (future (show/tick! runtime 25.0) :published)]
          (is (= true (deref entered 3000 false)))
          (is (= :published (deref tick 2000 :stalled)))
          (is (= :accepted (:status (deref ack 1000 ::timeout))))
          (is (= 1 @draws) "The first wait consumes the GPU budget for all groups")
          (is (not (realized? finished)))
          (is (= :timeout (get-in (show/snapshot runtime) [:status :movement :reason])))
          (is (= 8 (get-in (show/snapshot runtime) [:status :movement :cpu-heads])))
          (is (= (inc before) (get-in (show/snapshot runtime) [:status :compute :deadline-fallbacks]))
              "The fused program needs one CPU fallback for the two layers")
          (is (every? (complement :fault) (:instances (show/snapshot runtime))))
          (is (some pos? (map #(bit-and 255 %) (get (val (last (sort @frames))) 1)))))
        (let [epoch (:epoch (show/snapshot runtime))]
          (is (= :accepted (:status (first (run-commands! runtime 50.0 [{:op :show/restart}])))))
          (is (not= epoch (:epoch (show/snapshot runtime))))
          (is (empty? (:instances (show/snapshot runtime)))))
        (let [after-restart @frames]
          (deliver release true)
          (is (= true (deref finished 3000 false)))
          ;; Fence all older work on this same session before inspecting publication.
          (.get ^java.util.concurrent.Future
                (submit! session (gpu/group {:focus {:op :const :value 0.0}} [[0 0 0]]) {})
                3 java.util.concurrent.TimeUnit/SECONDS)
          (is (= after-restart @frames))))
      (finally (deliver release true) (show/stop! runtime)))))

(def ^:private native-heads
  {:requested :native-gpu :backend :native-gpu :gpu-heads 2 :cpu-heads 0})

(defn- eight-bit-axes
  "The demo rig with single-byte pan and tilt channels."
  [model]
  (update-in model [:rig :fixtures] (partial mapv #(update % :channels assoc :pan 6 :tilt 8))))

(defn- blend-movement!
  "Blend two direction cues on two heads through a CPU show and a show with
  native movement. Return both capture logs, the native show's final status and
  the rounding guard margin its renderer row selected."
  [expressions model]
  (let [expected (atom {}) actual (atom {})
        cpu (show/create-runtime {:model model :sink (capture expected)})
        show (show/create-runtime {:model model :sink (capture actual) :compute-backend expressions
                                   :movement-backend :native-gpu :gpu-budget-ms 5000})
        defs [{:id :left :version 1 :targets [:head-1 :head-4]
               :outputs {:direction [0.25 0.5 1.0] :red 0.75}}
              {:id :right :version 1 :targets [:head-1 :head-4]
               :outputs {:direction [1.0 0.5 0.25]}}]
        commands (mapcat (fn [{:keys [id] :as definition}]
                           [{:op :registry/publish :kind :effects :definition definition}
                            {:op :cue/put :cue {:id id :effect-id id}}
                            {:op :cue/launch :cue-id id}]) defs)]
    (try
      (doseq [runtime [cpu show]]
        (let [replies (run-commands! runtime 0.0 commands)
              top-id (:instance-id (last replies))]
          (is (every? #(= :accepted (:status %)) replies))
          ;; A cold software GL context may outlive the first frame deadline.
          ;; Wait for that actual draw before comparing the three warm frames.
          (when-let [worker (get-in runtime [:compute :movement :worker])]
            (.get (.submit ^java.util.concurrent.ExecutorService worker ^Runnable (fn []))
                  45 java.util.concurrent.TimeUnit/SECONDS))
          (doseq [[tick alpha] [[25.0 0.0] [50.0 0.5] [75.0 1.0]]]
            (is (= :accepted (:status (first (run-commands! runtime tick
                                              [{:op :instance/opacity-set :instance-id top-id :value alpha}]))))))))
      {:expected @expected :actual @actual :status (:status (show/snapshot show))
       :margin (get-in (movement/renderer (get-in show [:compute :movement])) [:rounding :margin])}
      (finally (show/stop! show) (show/stop! cpu)))))

(deftest movement-is-independent-of-expression-backend-and-resolves-effect-opacity
  (doseq [expressions [:cpu :native-gpu]]
    (let [{:keys [expected actual status margin]} (blend-movement! expressions nil)]
      (is (number? margin) "The native rig reports its renderer's rounding guard")
      ;; The guard keeps an axis native only when its code is the same at both
      ;; ends of level +/- margin. A margin of half a 16-bit code or more spans
      ;; a code boundary at every level, so both 16-bit heads use the reference.
      (is (= (if (and margin (< (* 2.0 65535 margin) 1.0))
               native-heads
               {:requested :native-gpu :backend :cpu :gpu-heads 0 :cpu-heads 2 :reason :ambiguous})
             (:movement status)))
      (is (= expressions (get-in status [:compute :active])))
      (is (= 3 (count (set (map #(packed (get (val %) 1) 5) (rest (sort actual)))))))
      (is (= expected actual) "Every published byte matches the CPU show"))))

(deftest eight-bit-movement-stays-native-on-every-renderer-row
  ;; Every row's margin is a small fraction of a single-byte code, so a
  ;; renderer that sends each 16-bit axis to the reference still draws these.
  (let [{:keys [expected actual status margin]} (blend-movement! :cpu (eight-bit-axes (demo/model)))]
    (is (number? margin) "The native rig reports its renderer's rounding guard")
    (is (= native-heads (:movement status)))
    (is (= 3 (count (set (map #(get-in (val %) [1 5]) (rest (sort actual)))))))
    (is (= expected actual) "Every published byte matches the CPU show")))

(deftest configured-movement-owner-is-closed-on-show-stop
  (let [show (app/start! {:init {:components [:show] :modules [] :post []}
                          :show {:movement-backend :native-gpu}})]
    (is (= :native-gpu (get-in (show/snapshot show) [:status :movement :requested])))
    (app/stop! show)
    (let [probe [{:kind :assignments
                  :assignments [{:target-id :head-1 :attribute :direction :value [0.25 0.5 1.0]}]}]
          owner (get-in show [:compute :movement])
          patch (:compiled @(:patch show))]
      (is (= :closed (get-in (movement/resolve-contributions! owner patch probe) [:movement :reason]))))))

(defn- capture-highlight [backend]
  (let [fixtures (mapv (fn [id address x]
                         {:id id :address address :universe 1 :position [x 0.0 0.0]
                          :channels {:red 1 :green 2 :blue 3 :focus 4}})
                       [:source :near :far] [1 5 9] [0.0 0.5 5.0])
        effects {:hot {:id :hot :version 1 :targets [:source]
                       :outputs {:color {:op :vec3 :args [{:op :add :args [0.75 0.5]} 0.0 0.0]}}}
                 :bad {:id :bad :version 1 :targets [:near] :outputs {:focus 1.25}}}
        cues (update-vals effects (fn [{:keys [id]}] {:id id :version 1 :effect-id id}))
        model (assoc (control/new-show {:registry {:cues cues :effects effects}})
                     :rig {:fixtures fixtures}
                     :settings {:hdr {:enabled? true :max-excess 1.0 :white-mix 1.0 :spill 1.0
                                      :radius 1.0 :spill-white-mix 1.0}})
        packet (atom nil)
        sink {:send! (fn [universes _]
                       (reset! packet (mapv #(bit-and 255 %) (take 12 (get universes 1)))))}
        runtime (show/create-runtime {:model model :workspace-options nil :sink sink
                                      :compute-backend backend :gpu-budget-ms 5000})
        launch (fn [id time]
                 (first (run-commands! runtime time [{:op :cue/launch :cue-id id}])))]
    (try
      (is (= :accepted (:status (launch :hot 25.0))))
      (let [healthy @packet
            _ (is (= :accepted (:status (launch :bad 50.0))))
            view (show/snapshot runtime)
            faults (into {} (map (juxt :effect-id :fault)) (:instances view))]
        (is (nil? (get-in view [:status :error])))
        (is (nil? (:hot faults)))
        (is (some? (:bad faults)) "The invalid focus is quarantined")
        (is (= healthy @packet) "The healthy highlight survives an unrelated invalid effect")
        (when (= backend :native-gpu)
          (let [compute (get-in view [:status :compute])]
            (is (= :native-gpu (:active compute)))
            (is (pos? (:native-dispatches compute)))
            (is (zero? (:cpu-fallbacks compute)))))
        healthy)
      (finally (show/stop! runtime)))))

(deftest native-emission-highlights-reach-neighbours-and-isolate-invalid-controls
  (let [cpu (capture-highlight :cpu)
        gpu (capture-highlight :native-gpu)]
    (is (= cpu gpu))
    (is (= 255 (first gpu)))
    (is (every? pos? (subvec gpu 1 3)) "The overbright source whitens")
    (is (every? pos? (subvec gpu 4 7)) "Spill whitens the nearby receiver")
    (is (every? zero? (subvec gpu 8 12)) "The distant receiver remains dark")))

(deftest show-variable-uniforms-reach-the-native-shader-and-dmx
  (let [fixture {:id :receiver :position [0.0 1.0 0.0] :universe 1 :address 1
                 :channels {:red 1 :green 2 :blue 3 :dimmer 4}}
        effect {:id :filtered :version 1 :outputs {:color [1.0 1.0 1.0] :dimmer 1.0}
                :blocks {[:outputs :color] {:stages [{:block :optics/gel
                                                      :inputs {:transmission {:op :variable :path [:surface :rgb]
                                                                              :type :vec3}}
                                                      :amount {:op :variable :path [:surface :wet]}}]}}}
        model (assoc (control/new-show {:registry {:effects {:filtered effect}}
                                        :variables {:surface {:rgb [0.0 0.5 1.0] :wet 0.5}}})
                     :rig {:fixtures [fixture]})
        run (fn [backend]
              (let [frames (atom {})
                    rt (show/create-runtime {:model model :sink (capture frames) :workspace-options nil
                                             :compute-backend backend :gpu-budget-ms 5000})]
                (try
                  (is (= :accepted (:status (first (run-commands! rt 25.0 [{:op :effect/launch :effect-id :filtered}])))))
                  (when (= :native-gpu backend)
                    (let [status (get-in (show/snapshot rt) [:status :compute])]
                      (is (pos? (:native-dispatches status)))
                      (is (zero? (:cpu-fallbacks status)))))
                  (mapv #(bit-and % 255) (take 4 (get-in (val (last (sort @frames))) [1])))
                  (finally (show/stop! rt)))))]
    (is (= [128 191 255 255] (run :cpu) (run :native-gpu)))))
