(ns tolglow.parameter-sources-test
  (:require [afterglow.control.model :as control]
            [afterglow.control.params :as params]
            [afterglow.control.system :as system]
            [afterglow.output.artnet :as artnet]
            [clojure.test :refer [deftest is testing]]
            [tolglow.clock :as clock]
            [tolglow.effects :as fx]
            [tolglow.effects.parameter-sources :as sources]
            [tolglow.modulation :as modulation]
            [tolglow.modulation.period-grid :as period-grid]
            [tolglow.modulation-test :as fixture]
            [tolglow.show :as show]
            [tolglow.show.programs :as programs]
            [tolglow.signals :as signals]
            [tolglow.studio.web :as web]
            [tolglow.surface.period-picker :as period-picker]
            [tolglow.transit :as transit])
  (:import [java.io ByteArrayInputStream]))

(def saw {:type :lfo :waveform :saw :period {:beats 1} :from 0.0 :to 1.0})

(deftest waveform-grid-cells-carry-exact-periods-and-shape-values
  (is (= {:period {:beats 1/3}} (period-grid/cell :cycles [0 4])))
  (is (= {:period {:beats 2} :inputs {:duty 1/3}} (period-grid/cell :width [1 3])))
  (is (= {:period {:beats 128} :inputs {:slope 2/3}} (period-grid/cell :slope [7 5])))
  (is (= ["0%" "12.5%" "25%" "33⅓%" "50%" "66⅔%" "75%" "100%"]
         (mapv (partial period-grid/axis-text :width) (range 8))))
  (is (= "35%" (period-grid/shape-text 0.35)))
  (let [schema {:type :number :bounds [0 1] :default 1/2}
        legacy {:params {:duty schema :slope schema}}
        shaped (assoc-in legacy [:params :slope :semantic/type] :edge-slope)]
    (is (= #{:width} (set (keys (period-grid/shape-axes legacy {})))))
    (is (= {:input :duty :label "Pulse width" :default 1/2 :value 1/3}
           (:width (period-grid/shape-axes shaped {:duty 1/3}))))
    (is (= 1/2 (get-in (period-grid/shape-axes shaped {}) [:slope :value])))))

(defn- bind-to [model param binding]
  (sources/bind model {:instance-id "0:1" :param param :binding binding}))

(def pulse (assoc saw :waveform :pulse :phase-reference :transport))

(defn- without-cycle-replay [run]
  (with-redefs-fn {#'sources/pulse-cycle (constantly nil)} run))

(deftest pulse-cycle-replays-the-exact-phase-boundaries
  (let [sample (fn [model period]
                 (let [points [(- Double/MAX_VALUE) -3 -9/8 -1 (- Double/MIN_VALUE) -0.0
                               0 1/8 3/8 (Math/nextDown 0.5) 0.5 (Math/nextUp 0.5)
                               (Math/nextDown 1.0) 1 9/8 3 Double/MAX_VALUE]
                       step (fn [out phase]
                              (let [result (sources/sample model {:beat (* period phase) :time-ms 0} out)
                                    value (get-in result [:overrides "0:1" :level])]
                                {:plans (:plans result)
                                 :observations (conj (:observations out)
                                                     [(some-> value double Double/doubleToLongBits)
                                                      (:sources result)])}))]
                   (reduce step {:observations []} points)))]
    (doseq [duty [nil 0.0 Double/MIN_VALUE 3/8 0.5 (Math/nextDown 1.0) 1.0]
            period [1 1/2]]
      (let [binding (cond-> (assoc pulse :period {:beats period} :phase 0 :from 0.19 :to 0.83)
                      duty (assoc :inputs {:duty duty}))
            bound (bind-to (fixture/model) :level binding)
            replay (sample bound period)
            reference (without-cycle-replay #(sample bound period))]
        (is (= [:pulse] (mapv :cycle (vals (:plans replay)))))
        (is (= (:observations reference) (:observations replay)) (pr-str [duty period]))))))

(deftest pulse-cycle-reuses-only-captured-source-inputs
  (let [model (bind-to (fixture/model) :level pulse)
        frame (fixture/frame 1/4)
        first-sample (sources/sample model frame {})
        sample #(sources/sample %1 %2 first-sample)
        plan #(first (vals (:plans %)))
        value #(get-in % [:overrides "0:1" :level])
        seek (assoc frame :beat 3/4)
        changed (bind-to model :level (assoc pulse :inputs {:duty 0.1} :phase 1/8))
        builtin (some #(when (= :pulse (:id %)) %) (signals/builtin-waveforms))
        altered-template (assoc builtin :version (inc (:version builtin)) :expression {:op :const :value 0.37})
        replaced (assoc model :waveforms (signals/publish (signals/new-registry) altered-template))]
    (is (= 1.0 (value first-sample)))
    (is (= 0.0 (value (sample model seek))))
    (is (= (value first-sample) (value (sample model (assoc frame :time-ms 9000 :bpm 90)))))
    (is (identical? (plan first-sample) (plan (sample model seek))))
    (is (= 0.0 (value (sample changed frame))))
    (is (= 0.37 (value (sample replaced seek))))
    (is (nil? (:cycle (plan (sample replaced seek)))))
    (doseq [updated [(update model :epoch inc)
                     (assoc-in model [:instances "0:1" :definition :version] 2)
                     changed replaced]]
      (is (not (identical? (plan first-sample) (plan (sample updated frame))))))
    ;; The plan supplies a typed parameter before targeting or fixture addressing.
    (let [repatch (assoc-in model [:rig :fixtures] [{:id :new :universe 2 :address 44}])]
      (is (identical? (plan first-sample) (plan (sample repatch frame))))
      (is (= (value first-sample) (value (sample repatch frame)))))))

(deftest wide-pulse-output-uses-the-direct-evaluator
  (let [from (vec (repeat 65 0.2))
        to (vec (repeat 65 0.7))
        effect (assoc-in fixture/effect [:params :level] {:type :vector :size 65 :default from})
        bound (bind-to (fixture/model effect) :level (assoc pulse :from from :to to))
        results (mapv #(sources/sample bound (fixture/frame %) {}) [1/4 3/4])]
    (is (every? #(nil? (:cycle %)) (mapcat (comp vals :plans) results)))
    (is (= [to from] (mapv #(get-in % [:overrides "0:1" :level]) results)))))

(def triangle (assoc saw :waveform :triangle :phase-reference :transport :phase 0))

(deftest triangle-cycle-replays-only-proven-discrete-values
  (let [effect (assoc-in fixture/all-types [:params :binary] {:type :integer :default 0 :bounds [0 1]})
        endpoints {:binary [0 1] :gate [false true] :shape [:sine :square]
                   :level [0.0 1.0] :steps [1 4] :color [[0 0 0] [1 1 1]]}
        bound (reduce-kv (fn [m k [low high]] (bind-to m k (assoc triangle :from low :to high)))
                         (fixture/model effect) endpoints)
        points (concat [(- Double/MAX_VALUE) (- Double/MIN_VALUE) -0.0 0 1/4 1/2 3/4 1
                        0.25M (float 0.75) Double/MAX_VALUE]
                       (mapcat (fn [phase] [(Math/nextDown (double phase)) phase (Math/nextUp (double phase))])
                               [-1.0 -0.75 -0.25 0.0 0.25 0.75 1.0 1.25 1.75]))
        sample (fn [model]
                 (rest (reductions (fn [prior beat]
                                     (sources/sample model {:time-ms 0 :beat beat} prior))
                                   {} points)))
        actual (vec (sample bound))
        direct (with-redefs-fn {#'sources/triangle-cycle (constantly nil)} #(vec (sample bound)))
        observations (fn [results] (mapv #(dissoc % :plans) results))
        captured (fn [result] (frequencies (map :cycle (vals (:plans result)))))
        binary (fn [i] (get-in actual [i :overrides "0:1" :binary]))]
    (is (= {:triangle 3 nil 3} (captured (first actual))))
    (is (= (observations direct) (observations actual)))
    (is (= [0 1 1 1 0] (mapv binary [3 4 5 6 7])))
    (is (every? #(instance? Long (get-in % [:overrides "0:1" :binary])) actual))
    (let [new-waveform (assoc (get-in (signals/new-registry) [:waveforms :triangle]) :version 2
                              :expression {:op :const :value 0.1})
          replaced (assoc bound :waveforms (signals/publish (signals/new-registry) new-waveform))
          next (sources/sample replaced (fixture/frame 1/2) (first actual))]
      (is (= {nil 6} (captured next)))
      (is (zero? (get-in next [:overrides "0:1" :binary]))))))

(deftest phase-reference-aligns-separate-launches-on-the-shared-clock
  (let [old (assoc (fixture/instance "0:1" fixture/effect) :started-at-beat 5/2)
        recent (assoc (fixture/instance "0:2" fixture/effect) :started-at-beat 17/4
                      :timing-meter {:beats-per-bar 7/2 :bars-per-phrase 2})
        model (assoc (fixture/model) :instances {"0:1" old "0:2" recent})
        frame {:time-ms 3000 :transport {:beat 6 :meter {:beats-per-bar 3 :bars-per-phrase 2}}}
        sample (fn [period reference frame]
                 (let [binding (assoc saw :phase 1/8 :period period :phase-reference reference)
                       bound (reduce (fn [m id] (sources/bind m {:instance-id id :param :level :binding binding}))
                                     model ["0:1" "0:2"])
                       {:keys [overrides]} (sources/sample bound frame {})]
                   (mapv #(get-in overrides [% :level]) ["0:1" "0:2"])))]
    (is (= [0.125 0.125] (sample {:beats 2} :transport frame)))
    (is (= [0.875 0.0] (sample {:beats 2} :launch frame)))
    (is (= [0.125 0.125] (sample {:bars 1} :transport frame)))
    (is (= [0.0 0.625] (sample {:bars 1} :launch frame)))
    (is (= [0.125 0.125] (sample {:phrases 1} :transport frame)))
    (let [new-meter (assoc-in frame [:transport :meter :beats-per-bar] 4)]
      (is (= [0.625 0.625] (sample {:bars 1} :transport new-meter)))
      (is (= [0.875 0.875] (sample {:phrases 1} :transport new-meter)))
      (is (= (sample {:bars 1} :launch frame) (sample {:bars 1} :launch new-meter))))))

(deftest a-sampled-waveform-reports-its-period-in-the-meter-it-follows
  (let [old (fixture/instance "0:1" fixture/effect)
        recent (assoc (fixture/instance "0:2" fixture/effect) :timing-meter {:beats-per-bar 7/2 :bars-per-phrase 2})
        model (assoc (fixture/model) :instances {"0:1" old "0:2" recent})
        frame {:time-ms 3000 :transport {:beat 6 :meter {:beats-per-bar 3 :bars-per-phrase 2}}}
        periods (fn [period reference]
                  (let [binding (assoc saw :period period :phase-reference reference)
                        bound (reduce (fn [m id] (sources/bind m {:instance-id id :param :level :binding binding}))
                                      model ["0:1" "0:2"])
                        {:keys [sources]} (sources/sample bound frame {})]
                    (mapv #(get-in sources [% :level :period-beats]) ["0:1" "0:2"])))]
    (is (= [0.25 0.25] (periods {:beats 1/4} :launch)))
    (is (= [3.0 3.0] (periods {:bars 1} :transport)) "the shared beat follows the current meter")
    (is (= [4.0 3.5] (periods {:bars 1} :launch)) "a launch keeps the meter it captured")
    (is (= [6.0 6.0] (periods {:phrases 1} :transport)))
    (is (= [16.0 7.0] (periods {:phrases 1} :launch)))))

(deftest phase-reference-follows-pause-resume-and-seek-in-its-own-clock
  (doseq [[reference expected] [[:launch [0.25 0.25 0.5 0.5]]
                                [:transport [0.5 0.75 0.0 0.25]]]]
    (testing (name reference)
      (let [model (-> (fixture/model)
                      (assoc-in [:instances "0:1" :started-at-beat] 5/2)
                      (assoc-in [:transport :beat] 3)
                      (bind-to :level (assoc saw :period {:beats 2} :phase-reference reference)))
            pause-at (fn [m op frame]
                       (update-in m [:instances "0:1"] system/apply-control {:op op} frame))
            level (fn [m frame] (get-in (sources/sample m frame {}) [:overrides "0:1" :level]))
            initial (fixture/frame 3)
            waiting (fixture/frame 7/2)
            paused (pause-at model :instance/pause initial)
            resumed (pause-at paused :instance/resume waiting)
            later (fixture/frame 4)
            seek (assoc later :beat 5/2 :from-beat 4 :playing? false)
            sought (clock/rebase resumed seek)
            shared (fn [m t] {:time-ms t :transport (:transport m)})]
        (is (= expected [(level model initial) (level paused waiting) (level resumed later)
                         (level sought (shared sought 2000))]))
        (is (= (level sought (shared sought 2000)) (level sought (shared sought 9000))))))))

(deftest legacy-saved-bindings-default-to-cue-launch
  (let [model (-> (fixture/model)
                  (assoc-in [:instances "0:1" :started-at-beat] 5/2)
                  (bind-to :level (assoc saw :period {:beats 2})))
        instance (get-in model [:instances "0:1"])
        result (sources/sample model (fixture/frame 3) {})]
    (is (nil? (sources/validate-saved! model instance)))
    (is (nil? (get-in instance [:parameter-bindings :level :binding :phase-reference])))
    (is (= 0.25 (get-in result [:overrides "0:1" :level])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (sources/validate-saved! model (assoc-in instance [:parameter-bindings :level :binding :phase-reference] :bar))))))

(deftest every-declared-parameter-type-and-musical-period
  (let [model (fixture/model fixture/all-types)
        endpoints {:level [0.0 1.0] :steps [1 4] :gate [false true] :shape [:sine :square]
                   :color [[0 1 0] [1 0 1]] :position [[-2 0 2] [2 0 -2]] :spread [[0 1] [4 5]]}
        bound (reduce-kv (fn [m k [lo hi]] (bind-to m k (assoc saw :from lo :to hi :period {:bars 1})))
                         model endpoints)
        frame #(sources/sample bound {:beat % :time-ms 0} {})
        half (get-in (frame 2) [:overrides "0:1"])]
    (is (= (set (keys endpoints)) (set (keys half))))
    (is (empty? (params/validate-values (:params fixture/all-types) half)))
    (is (= [0.5 3 true :square [0.5 0.5 0.5] [0.0 0.0 0.0] [2.0 3.0]]
           (mapv half [:level :steps :gate :shape :color :position :spread])))
    (is (= false (get-in (frame 1) [:overrides "0:1" :gate])))
    (doseq [bad [(assoc saw :period {:beats 0}) (assoc saw :period {:ms 50}) (assoc saw :phase ##NaN)
                 (assoc saw :phase-reference nil) (assoc saw :phase-reference "transport")
                 (assoc saw :from 2) (assoc saw :inputs {:bogus 1}) (assoc saw :waveform :missing)]]
      (is (thrown? clojure.lang.ExceptionInfo (bind-to model :level bad))))))

(deftest new-bindings-take-the-controller-period-range-and-saved-ones-keep-loading
  (let [model (fixture/model)]
    (doseq [period [{:bars 1.0e308} {:beats 1.0e-300} {:beats 1/2048} {:phrases 1.0e307}]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"^Waveform period :period \{.*between 1/1024 and 2\^40"
                            (bind-to model :level (assoc saw :period period)))
          (pr-str period)))
    (doseq [period [{:beats 1/1024} {:beats modulation/max-period-beats}]]
      (is (bind-to model :level (assoc saw :period period)) (pr-str period)))
    (let [bound (bind-to model :level saw)
          saved (assoc-in (get-in bound [:instances "0:1"]) [:parameter-bindings :level :binding :period] {:beats 1/4096})]
      (is (nil? (sources/validate-saved! bound saved)) "A saved binding is not refused by the newer range"))))

(deftest registered-waveform-hot-reload-and-unavailable-targets-isolate-one-binding
  (let [library (signals/new-registry)
        constant (fn [v value] {:id :custom :version v :range [0 1] :params {} :expression {:op :const :value value}})
        model (assoc (fixture/model) :waveforms (signals/publish library (constant 1 0.2)))
        bound (bind-to model :level (assoc saw :waveform :custom))
        frame {:time-ms 0 :beat 0} first-sample (sources/sample bound frame {})
        updated (update bound :waveforms signals/publish (constant 2 0.6))
        next-sample (sources/sample updated frame first-sample)
        incompatible (assoc-in updated [:instances "0:1" :definition :params :level] {:type :boolean :default true})
        failed (sources/sample incompatible frame next-sample)]
    (is (= 0.2 (get-in first-sample [:overrides "0:1" :level])))
    (is (= 0.6 (get-in next-sample [:overrides "0:1" :level])))
    (is (string? (get-in failed [:sources "0:1" :level :error])))
    (is (empty? (:overrides failed)))
    (is (empty? (:plans (sources/sample (assoc updated :instances {}) frame next-sample))))))

(defn- live-model []
  (control/new-show
    {:show-id :test :transport {:playing? true :beat 0.0 :bpm 120.0}
     :registry {:effects {:wash (assoc-in fixture/effect [:params :level :default] 0.25)}
                :cues {:wash {:id :wash :effect-id :wash :version 1}}}
     :rig {:fixtures (mapv (fn [id address] {:id id :universe 1 :address address :channels {:dimmer 1}})
                           [:left :right] [1 2])}}))

(deftest pulse-cycle-and-direct-sampling-publish-identical-show-frames
  (let [run (fn []
              (let [packet (volatile! nil)
                    sink {:send! (fn [universes _]
                                   (vreset! packet (into {} (map (fn [[u bytes]]
                                                                   [u (vec (artnet/artdmx-packet u 1 bytes))])
                                                                 universes))))}
                    rt (show/create-runtime {:model (live-model) :sink sink})
                    submit! (fn [time type body]
                              (let [receipt (show/submit! rt type body)]
                                (show/tick! rt time)
                                (select-keys @receipt [:status :instance-id])))
                    timeline (fn [times]
                               (mapv (fn [now]
                                       (show/tick! rt now)
                                       [@packet (mapv #(get-in % [:parameter-sources :level :effective-value])
                                                      (:instances (show/snapshot rt)))])
                                     times))
                    launch! (fn [now target]
                              (submit! now :command {:op :cue/launch :cue-id :wash :launch {:targets [target]}}))
                    bind! (fn [now id binding]
                            (submit! now :modulation-bind {:instance-id id :param :level :binding binding}))]
                (try
                  (let [left (launch! 0 :left)
                        right (launch! 0 :right)
                        binding (assoc pulse :period {:beats 3/2} :from 0.2 :to 0.8)
                        bound (bind! 0 (:instance-id left) binding)
                        initial (timeline (range 25 1001 25))
                        tempo (submit! 1000 :command {:op :transport/set :transport {:bpm 79}})
                        changing (timeline (range 1025 1501 25))
                        edit (bind! 1500 (:instance-id left) (assoc binding :inputs {:duty 1/4} :phase 1/8))
                        fade (submit! 1500 :command {:op :master/set :value 0.6})
                        faded (timeline (range 1525 2001 25))
                        repatch (submit! 2000 :rig (assoc-in (:rig (show/snapshot rt)) [:fixtures 0 :address] 6))
                        moved (timeline [2025])
                        blackout (submit! 2025 :command {:op :blackout/set :value true})
                        dark (timeline [2050])
                        reset (submit! 2075 :command {:op :show/restart})
                        lit (submit! 2075 :command {:op :blackout/set :value false})
                        relaunched (launch! 2075 :left)
                        rebound (bind! 2075 (:instance-id relaunched) (assoc binding :phase-reference :launch))
                        restarted (timeline (range 2100 2601 25))]
                    {:receipts [left right bound tempo edit fade repatch blackout reset lit relaunched rebound]
                     :frames [initial changing faded moved dark restarted]})
                  (finally (show/stop! rt)))))
        replay (run)
        reference (without-cycle-replay run)]
    (is (every? #(= :accepted (:status %)) (:receipts replay)) (pr-str (:receipts replay)))
    (is (every? (comp seq first) (mapcat identity (:frames replay))))
    (is (= #{0.2 0.8} (set (keep first (map second (first (:frames replay)))))))
    (let [packet (get-in replay [:frames 3 0 0 1])]
      (is (zero? (nth packet 18)))
      (is (pos? (bit-and 255 (nth packet 23)))))
    (is (= replay reference))))

(deftest ring-through-render-two-instances-base-hold-and-transit-restore
  (let [packet (atom nil) t (atom 0)
        rt (show/create-runtime {:model (live-model) :sink {:send! (fn [bytes _] (reset! packet (mapv #(bit-and 255 %) (take 2 (get bytes 1)))))}})
        submit! (fn [op body] (let [ack (show/submit! rt op body)] (show/tick! rt (swap! t inc)) ack))
        app (web/app {:submit! submit! :heartbeat! (constantly nil)})
        post (fn [route data]
               (:status (app {:request-method :post :uri (str "/api/modulation/" route)
                              :headers {"host" "localhost" "content-type" "application/transit+json"}
                              :body (ByteArrayInputStream. (.getBytes (transit/encode data) "UTF-8"))})))
        instance (fn [id] (some #(when (= id (:id %)) %) (:instances (show/snapshot rt))))
        launch (fn [target] (:instance-id @(submit! :command {:op :cue/launch :cue-id :wash :launch {:targets [target]}})))]
    (try
      (let [left (launch :left) right (launch :right)
            addr {:instance-id left :param :level} hold {:instance-id left :params [:level]}]
        (is (not= left right))
        (is (= 200 (post "bind" (assoc addr :binding (assoc saw :phase-reference :transport :from 0.8 :to 0.8)))))
        (is (= [204 64] @packet))
        (is (= 0.25 (get-in (instance left) [:params :level])))
        (is (= 0.8 (get-in (instance left) [:parameter-sources :level :effective-value])))
        (is (empty? (:parameter-sources (instance right))))
        (is (= 200 (post "hold" hold)))
        (is (= [64 64] @packet))
        (is (true? (get-in (instance left) [:parameter-sources :level :sources 0 :held?])))
        (is (= 200 (post "resume" hold)))
        (is (= [204 64] @packet))
        (let [source (show/export-show-source rt)
              receipt @(submit! :import {:source source})
              restored-id (:id (first (:instances (show/snapshot rt))))
              restored {:instance-id restored-id :param :level}]
          (is (= :accepted (:status receipt)) (pr-str receipt))
          (is (not= left restored-id))
          (is (= 0.8 (get-in (instance restored-id) [:parameter-sources :level :effective-value])))
          (is (= :transport (get-in (instance restored-id) [:parameter-sources :level :sources 0 :binding :phase-reference])))
          (is (= 200 (post "bind" (assoc restored :binding (assoc saw :period {:beats 1/2})))))
          (let [before @packet]
            (show/tick! rt (swap! t + 125))
            (is (not= (first before) (first @packet)))
            (is (= 64 (second @packet))))
          (is (= 200 (post "unbind" restored)))
          (is (= [64 64] @packet))
          (is (empty? (:parameter-sources (instance restored-id))))))
      (finally (show/stop! rt)))))

(deftest ring-moves-one-running-waveform-between-typed-destinations
  (let [model (-> (live-model)
                  (assoc-in [:registry :effects :wash :params :step] {:type :integer :bounds [1 5] :default 1})
                  (assoc-in [:registry :effects :wash :params :hue] {:type :number :bounds [0 360] :default 60})
                  (assoc-in [:registry :effects :wash :outputs :strobe]
                            {:op :divide :args [{:op :param :key :step} 5]})
                  (assoc-in [:rig :fixtures 0 :channels :strobe] 3)
                  (assoc-in [:rig :fixtures 1 :channels :strobe] 3))
        packet (atom nil)
        rt (show/create-runtime {:model model :sink {:send! (fn [bytes _] (reset! packet (mapv #(bit-and 255 %) (take 3 (get bytes 1)))))}})
        now (atom 0)
        submit! (fn [op body] (let [ack (show/submit! rt op body)] (show/tick! rt @now) ack))
        app (web/app {:submit! submit! :heartbeat! (constantly nil)})
        post (fn [route data]
               (:status (app {:request-method :post :uri (str "/api/modulation/" route)
                              :headers {"host" "localhost" "content-type" "application/transit+json"}
                              :body (ByteArrayInputStream. (.getBytes (transit/encode data) "UTF-8"))})))
        launch (fn [target] (:instance-id @(submit! :command {:op :cue/launch :cue-id :wash :launch {:targets [target]}})))
        projection (fn [id] (some #(when (= id (:id %)) %) (:instances (show/snapshot rt))))
        committed (fn [id] (get-in @(:state rt) [:model :instances id]))]
    (try
      (let [left (launch :left) right (launch :right)
            address {:instance-id left}
            bind (fn [param binding] (post "bind" (assoc address :param param :binding binding)))
            move (fn [from param lo hi]
                   (post "bind" (assoc address :from-param from :param param :binding {:from lo :to hi}
                                       :expected-source (get-in (projection left) [:parameter-sources from :sources 0 :identity]))))
            binding (assoc saw :period {:beats 2} :phase 1/8 :phase-reference :launch)]
        (reset! now 250)
        (is (= 200 (bind :level binding)))
        (is (= [96 64 51] @packet))
        (is (= 200 (bind :hue (assoc saw :from 60 :to 60))))
        (is (= 200 (bind :hue (assoc saw :from 90 :to 90))))
        (is (= 90.0 (get-in (projection left) [:parameter-sources :hue :effective-value])))
        (let [before (:parameter-bindings (committed left))]
          (is (= 422 (move :level :hue 0 360)))
          (is (= 422 (move :level :step 0.25 5)))
          (is (= 422 (move :step :hue 0 360)))
          (is (= 422 (move :level :level 0 1)))
          (is (= before (:parameter-bindings (committed left))))
          (is (= [96 64 51] @packet)))
        (is (= 200 (post "hold" (assoc address :params [:level :step]))))
        (is (= [64 64 51] @packet))
        (let [owned-keys [:id :order :params :state :phase :timing-meter :started-at-beat :started-at-ms]
              before (select-keys (committed left) owned-keys)
              holds (get-in @(:state rt) [:model :modulation :holds])]
          (reset! now 375)
          (is (= 200 (move :level :step 1 5)))
          (is (= before (select-keys (committed left) owned-keys)))
          (is (= holds (get-in @(:state rt) [:model :modulation :holds])))
          (is (= [64 64 51] @packet))
          (is (= #{:hue :step} (set (keys (:parameter-sources (projection left))))))
          (is (true? (get-in (projection left) [:parameter-sources :step :sources 0 :held?])))
          (is (= 200 (post "resume" (assoc address :params [:step]))))
          (is (= [64 64 153] @packet))
          (is (= 3 (get-in (projection left) [:parameter-sources :step :effective-value])))
          (is (empty? (:parameter-sources (projection right))))
          (is (= 200 (post "unbind" (assoc address :param :hue))))
          (reset! now 500)
          (is (= 200 (move :step :hue 0 360)))
          (is (= [64 64 51] @packet))
          (is (= 225.0 (get-in (projection left) [:parameter-sources :hue :effective-value])))
          (is (= (assoc binding :from 0 :to 360 :inputs {})
                 (get-in (projection left) [:parameter-sources :hue :sources 0 :binding])))
          (is (= #{:hue} (set (keys (:parameter-sources (projection left))))))))
      (finally (show/stop! rt)))))

(deftest moves-name-an-unknown-instance-before-checking-its-sources
  (let [model (bind-to (fixture/model) :level saw)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown running instance or parameter"
                          (sources/bind model {:instance-id "missing" :from-param :level :param :step
                                               :expected-source nil :binding {:from 0 :to 1}})))))

(deftest running-waveform-edits-require-the-current-source-when-guarded
  (let [rt (show/create-runtime {:model (live-model)})
        enqueue! (partial show/submit! rt)
        tick! #(show/tick! rt 250)
        submit! (fn [type payload] (let [receipt (enqueue! type payload)] (tick!) @receipt))
        snapshot #(show/snapshot rt)
        source #(get-in (snapshot) [:instances 0 :parameter-sources :level :sources 0])
        app (web/app {:submit! enqueue! :heartbeat! (constantly nil)})
        original (assoc pulse :period {:beats 1/2} :phase 0.25 :from 0.2 :to 0.8 :inputs {:duty 0.35})]
    (try
      (let [{:keys [instance-id]} (submit! :command {:op :cue/launch :cue-id :wash})
            address {:instance-id instance-id :param :level :runtime-id (:id rt) :expected-epoch (:epoch (snapshot))}
            bind! #(submit! :modulation-bind (merge address %))
            entry #(get-in @(:state rt) [:model :instances instance-id :parameter-bindings :level])
            refused! (fn [patch reason]
                       (let [before (entry)
                             revision (:revision (snapshot))
                             ack (bind! patch)]
                         (is (= :rejected (:status ack)))
                         (is (= reason (get-in ack [:details :reason])))
                         (is (= before (entry)))
                         (is (= revision (:revision (snapshot))))))]
        (is (= :accepted (:status (bind! {:binding original}))))
        (refused! {:binding {:period {:beats 1/3}}} :stale-source)
        (refused! {:expected-source (:identity (source)) :binding {:period {:beats 1/2048}}}
                  :period-out-of-range)
        (let [shown (source)
              period {:beats 1/3}
              patch {:expected-source (:identity shown) :binding {:period period} :request-id "period"}
              wire (transit/encode (merge address patch))
              response (app {:request-method :post :uri "/api/modulation/bind"
                             :headers {"host" "localhost" "accept" "application/transit+json"
                                       "content-type" "application/transit+json"}
                             :body (ByteArrayInputStream. (.getBytes wire "UTF-8"))})]
          (is (re-find #"tolglow/ratio.v1" wire))
          (is (= :pending (:status (transit/decode (:body response)))))
          (tick!)
          (is (= :accepted (:status (last (:parameter-source-outcomes (snapshot))))))
          (is (= (assoc (:binding shown) :period period) (:binding (entry))))
          (is (ratio? (get-in (source) [:binding :period :beats])))
          (is (not= (:identity shown) (:identity (source))))
          (refused! patch :stale-source))
        (let [shown (source)
              newer (assoc saw :waveform :triangle :phase 0.5)
              full {:expected-source (:identity shown) :binding newer}
              stale-period (assoc full :binding {:period {:bars 2}})]
          (is (= :accepted (:status (bind! full))))
          (is (= :triangle (get-in (source) [:binding :waveform])))
          (refused! stale-period :stale-source)
          (refused! (assoc full :binding (:binding shown)) :stale-source)
          (let [current (source)
                patch (assoc stale-period :expected-source (:identity current))]
            (is (= :accepted (:status (bind! patch))))
            (is (= (assoc (:binding current) :period {:bars 2}) (:binding (entry)))))
          (let [shown (source)
                patch (assoc stale-period :expected-source (:identity shown))]
            (is (= :accepted (:status (submit! :modulation-unbind address))))
            (refused! patch :no-source)
            (refused! (assoc patch :binding original) :no-source)
            (is (nil? (source)))))
        (is (= :accepted (:status (bind! {:binding original}))))
        (is (= original (:binding (entry)))))
      (finally (show/stop! rt)))))

(deftest push-period-adapter-uses-the-sampled-source-and-awaits-owner-admission
  (let [rt (show/create-runtime {:model (live-model)})
        enqueue! (partial show/submit! rt)
        finish! (fn [receipt] (show/tick! rt 250) (deref receipt 1000 ::missing))
        midi {:open! (constantly ::midi) :send! (fn [_ _]) :close! (fn [_])}
        display {:open! (constantly ::display) :render! (fn [_ _]) :close! (fn [_])}]
    (try
      (let [{:keys [instance-id]} (finish! (enqueue! {:op :cue/launch :cue-id :wash}))
            target {:instance-id instance-id :param :level}
            device (show/connect-device! rt :push-2 {:session-id "period-picker" :midi midi
                                                    :display display :schedule! nil})
            {:keys [model! dispatch!]} (:options device)
            source #(period-picker/source (model!) target)
            entry #(get-in (model!) [:instances instance-id :parameter-bindings :level :binding])
            bind! #(enqueue! :modulation-bind (assoc target :binding %))
            pick! #(dispatch! (period-picker/command target % [0 4]))
            binding (assoc pulse :period {:beats 3/4} :phase 1/8 :inputs {:duty 0.35} :from 0.2 :to 0.8)]
        (is (nil? (source)))
        (is (= :accepted (:status (finish! (bind! binding)))))
        (let [opened (source)
              expected (assoc (entry) :period {:beats 1/3})
              {:keys [status completion]} (pick! opened)]
          (is (= {:beats 3/4} (:period opened)))
          (is (= :pending status))
          (is (false? (realized? completion)))
          (is (= :accepted (:status (finish! completion))))
          (is (= expected (entry)))
          (is (ratio? (get-in (source) [:period :beats])))
          (is (= {:beats 1/3}
                 (get-in (show/snapshot rt) [:instances 0 :parameter-sources :level :sources 0 :binding :period])))
          (is (= :stale-source (get-in (finish! (:completion (pick! opened))) [:details :reason]))))
        (let [opened (source)
              expected (-> (entry) (assoc :period {:beats 2}) (assoc-in [:inputs :duty] 1/3))
              result (dispatch! (period-picker/command target opened :width [1 3]))]
          (is (= 0.35 (get-in opened [:shape-axes :width :value])))
          (is (= :accepted (:status (finish! (:completion result)))))
          (is (= expected (entry)))
          (is (= 1/3 (get-in (source) [:shape-axes :width :value]))))
        (let [opened (source)
              replacement (assoc saw :waveform :triangle :period {:bars 1} :phase 3/8)
              replace-receipt (bind! replacement)
              edit-receipt (:completion (pick! opened))]
          (is (= :accepted (:status (finish! replace-receipt))))
          (is (= :stale-source (get-in (deref edit-receipt 1000 ::missing) [:details :reason])))
          (is (= {:bars 1} (:period (source))))
          (is (= :triangle (:waveform (entry)))))
        (let [opened (source)
              detach-receipt (enqueue! :modulation-unbind target)
              edit-receipt (:completion (pick! opened))]
          (is (= :accepted (:status (finish! detach-receipt))))
          (is (= :no-source (get-in (deref edit-receipt 1000 ::missing) [:details :reason])))
          (is (nil? (source)))
          (is (nil? (entry)))))
      (finally (show/stop! rt)))))

(deftest running-shape-patches-use-the-current-schema-and-keep-other-settings
  (let [schema (fx/parameter 0)
        waveform {:id :editable-edge :version 1 :range [0 1]
                  :params {:duty (assoc schema :default 1/2 :semantic/type :duty-cycle)
                           :slope (assoc schema :semantic/type :edge-slope)
                           :floor schema}
                  :expression (fx/mix (fx/mix (fx/param signals/phase-input) (fx/param :floor) (fx/param :duty))
                                      (fx/param :floor) (fx/param :slope))}
        registry (signals/publish (signals/new-registry) waveform)
        rt (show/create-runtime {:model (assoc (live-model) :waveforms registry)})
        enqueue! (partial show/submit! rt)
        finish! (fn [receipt] (show/tick! rt 250) (deref receipt 1000 ::missing))
        source #(get-in (show/snapshot rt) [:instances 0 :parameter-sources :level :sources 0])
        initial (assoc pulse :waveform :editable-edge :inputs {:duty 1/4 :floor 2/5}
                       :period {:bars 2} :phase 3/8 :from 0.2 :to 0.9)]
    (try
      (let [{:keys [instance-id]} (finish! (enqueue! {:op :cue/launch :cue-id :wash}))
            address {:instance-id instance-id :param :level}
            bind! #(finish! (enqueue! :modulation-bind (merge address %)))
            refusal! (fn [expected edit reason]
                       (let [before (source)
                             revision (:revision (show/snapshot rt))
                             ack (bind! {:expected-source expected :binding edit})]
                         (is (= :rejected (:status ack)))
                         (is (= reason (get-in ack [:details :reason])))
                         (is (= before (source)))
                         (is (= revision (:revision (show/snapshot rt))))))]
        (is (= :accepted (:status (bind! {:binding initial}))))
        (let [opened (:identity (source))
              edit {:period {:beats 4} :inputs {:slope 2/3}}
              slope (get-in (source) [:shape-axes :slope])]
          (is (= {:input :slope :label "Edge slope"} (select-keys slope [:input :label])))
          (is (== 0 (:default slope) (:value slope)))
          (is (= 1/4 (get-in (source) [:shape-axes :width :value])))
          (refusal! nil edit :stale-source)
          (refusal! opened {:inputs {:slope 2}} :invalid-shape-value)
          (refusal! opened {:inputs {:slope 0 :duty 0}} :unsupported-shape-axis)
          (refusal! opened {:inputs {:floor 0}} :unsupported-shape-axis)
          (refusal! opened {:period {:beats 1/2048} :inputs {:slope 1/3}} :period-out-of-range)
          (is (= :accepted (:status (bind! {:expected-source opened :binding (transit/decode (transit/encode edit))}))))
          (is (= (-> initial (assoc :period {:beats 4}) (assoc-in [:inputs :slope] 2/3)) (:binding (source))))
          (is (= 2/3 (get-in (source) [:shape-axes :slope :value])))
          (refusal! opened edit :stale-source))
        (let [opened (:identity (source))
              before (:binding (source))]
          (is (= :accepted (:status (bind! {:expected-source opened :binding {:period {:beats 1/3}}}))))
          (is (= (assoc before :period {:beats 1/3}) (:binding (source))))
          (is (= :accepted (:status (bind! {:expected-source (:identity (source)) :binding {:inputs {:duty 7/8}}}))))
          (is (= (-> before (assoc :period {:beats 1/3}) (assoc-in [:inputs :duty] 7/8)) (:binding (source))))
          (let [captured (:identity (source))]
            (is (= :accepted (:status (bind! {:binding saw}))))
            (is (empty? (:shape-axes (source))))
            (refusal! captured {:inputs {:duty 1/3}} :stale-source)
            (refusal! (:identity (source)) {:inputs {:duty 1/3}} :unsupported-shape-axis)
            (is (= :accepted (:status (finish! (enqueue! :modulation-unbind address)))))
            (refusal! captured {:inputs {:slope 1/3}} :no-source))))
      (finally (show/stop! rt)))))

(deftest stale-queued-moves-reject-and-committed-receipts-survive-supersession
  (let [model (assoc-in (live-model) [:registry :effects :wash :params :step]
                        {:type :integer :bounds [1 5] :default 1})
        rt (show/create-runtime {:model model})
        enqueue! (partial show/submit! rt)
        tick! #(show/tick! rt 250)
        projection #(show/snapshot rt)
        app (web/app {:submit! enqueue! :heartbeat! (constantly nil)})]
    (try
      (let [launch (enqueue! :command {:op :cue/launch :cue-id :wash :launch {:reload-policy :preserve-state}})
            _ (tick!)
            address {:instance-id (:instance-id @launch)}
            bind (fn [waveform] (enqueue! :modulation-bind (assoc address :param :level :binding (assoc saw :waveform waveform))))
            source (fn [] (get-in (projection) [:instances 0 :parameter-sources :level :sources 0]))
            move (fn [id expected hi]
                   (assoc address :param :step :from-param :level :expected-source expected
                          :binding {:from 1 :to hi} :request-id id))
            before (bind :saw)]
        (tick!)
        (is (= :accepted (:status @before)))
        (let [visible (:identity (source))
              replacement (bind :triangle)
              stale (enqueue! :modulation-bind (move "stale-waveform" visible 5))]
          (is (not (realized? stale)))
          (tick!)
          (is (= :accepted (:status @replacement)))
          (is (= :rejected (:status @stale)))
          (is (re-find #"source or its effect revision changed" (:message @stale)))
          (is (= #{:level} (set (keys (get-in (projection) [:instances 0 :parameter-sources])))))
          (is (= :triangle (get-in (source) [:binding :waveform]))))
        (let [visible (:identity (source))
              new-effect (-> (get-in model [:registry :effects :wash]) (assoc :version 2)
                             (assoc-in [:params :step :bounds] [1 3]))
              publish (enqueue! :definition {:kind :effects :definition new-effect})
              stale (enqueue! :modulation-bind (move "stale-schema" visible 5))]
          (tick!)
          (is (= :accepted (:status @publish)) (pr-str @publish))
          (is (= :rejected (:status @stale)))
          (is (re-find #"source or its effect revision changed" (:message @stale)))
          (is (= #{:level} (set (keys (get-in (projection) [:instances 0 :parameter-sources])))))
          (is (= 2 (get-in (projection) [:instances 0 :effect-version]))))
        (let [request (move "queued-invalid" (:identity (source)) 5)
              response (app {:request-method :post :uri "/api/modulation/bind"
                             :headers {"host" "localhost" "accept" "application/transit+json"
                                       "content-type" "application/transit+json"}
                             :body (ByteArrayInputStream. (.getBytes (transit/encode request) "UTF-8"))})]
          (is (= 200 (:status response)))
          (is (= :pending (:status (transit/decode (:body response)))))
          (is (not-any? #(= "queued-invalid" (:request-id %)) (:parameter-source-outcomes (projection))))
          (tick!)
          (let [result (last (:parameter-source-outcomes (projection)))]
            (is (= {:request-id "queued-invalid" :status :rejected :epoch 0}
                   (select-keys result [:request-id :status :epoch])))
            (is (re-find #"destination parameter schema" (:message result))))
          (is (some? (source))))
        (let [accepted (enqueue! :modulation-bind (move "committed-move" (:identity (source)) 3))
              superseded (enqueue! :modulation-unbind (assoc address :param :step :request-id "superseding-edit"))]
          (tick!)
          (is (= :accepted (:status @accepted)))
          (is (= :accepted (:status @superseded)))
          (is (empty? (get-in (projection) [:instances 0 :parameter-sources])))
          (is (= [{:request-id "committed-move" :status :accepted :epoch 0 :revision (:revision @accepted)}
                  {:request-id "superseding-edit" :status :accepted :epoch 0 :revision (:revision @superseded)}]
                 (take-last 2 (:parameter-source-outcomes (projection))))))
        (let [restart (enqueue! :command {:op :show/restart})]
          (tick!)
          (is (= :accepted (:status @restart)))
          (is (empty? (:parameter-source-outcomes (projection))))))
      (finally (show/stop! rt)))))

(deftest paused-moves-use-the-captured-schema-until-the-instance-resumes
  (doseq [[captured-high published-high status dimmer]
          [[3 5 :rejected 51] [5 3 :accepted 255]]]
    (testing (str "publishing upper bound " published-high " while paused at " captured-high)
      (let [model (-> (live-model)
                      (assoc-in [:registry :effects :wash :params :step]
                                {:type :integer :bounds [1 captured-high] :default 1})
                      (assoc-in [:registry :effects :wash :outputs :dimmer]
                                {:op :divide :args [{:op :param :key :step} 5]}))
            packet (atom nil)
            rt (show/create-runtime {:model model
                                     :sink {:send! (fn [universes _]
                                                     (reset! packet (bit-and 255 (aget ^bytes (get universes 1) 0))))}})
            enqueue! (partial show/submit! rt)
            tick! #(show/tick! rt 250)
            submit! (fn [type payload]
                      (let [receipt (enqueue! type payload)]
                        (tick!)
                        @receipt))
            instance #(first (:instances (show/snapshot rt)))
            source #(get-in (instance) [:parameter-sources % :sources 0])]
        (try
          (let [launch (submit! :command {:op :cue/launch :cue-id :wash
                                          :launch {:reload-policy :preserve-state}})
                address {:instance-id (:instance-id launch)}
                move (fn [from to endpoints]
                       (assoc address :from-param from :param to :expected-source (:identity (source from))
                              :binding endpoints))
                new-effect (-> (get-in model [:registry :effects :wash]) (assoc :version 2)
                               (assoc-in [:params :step :bounds] [1 published-high]))]
            (is (= :accepted (:status launch)))
            (is (= :accepted (:status (submit! :modulation-bind (assoc address :param :level :binding saw)))))
            (is (= :accepted (:status (submit! :command (assoc address :op :instance/pause)))))
            (let [identity (:identity (source :level))]
              (is (= :accepted (:status (submit! :definition {:kind :effects :definition new-effect}))))
              (is (= 1 (:effect-version (instance))))
              (is (= [1 captured-high] (get-in (instance) [:definition :params :step :bounds])))
              (is (= identity (:identity (source :level))))
              (is (= status (:status (submit! :modulation-bind (move :level :step {:from 5 :to 5})))))
              (is (= dimmer @packet))
              (if (= :accepted status)
                (do (is (nil? (source :level)))
                    (is (= 5 (get-in (instance) [:parameter-sources :step :effective-value]))))
                (do (is (= identity (:identity (source :level))))
                    (is (nil? (source :step))))))
            (let [from (if (= :accepted status) :step :level)
                  to (if (= :accepted status) :level :step)
                  endpoints (if (= :accepted status) {:from 0.5 :to 0.5} {:from 2 :to 2})
                  resume (enqueue! :command (assoc address :op :instance/resume))
                  stale (enqueue! :modulation-bind (move from to endpoints))]
              (tick!)
              (is (= :accepted (:status @resume)))
              (is (= :rejected (:status @stale)))
              (is (re-find #"source or its effect revision changed" (:message @stale)))
              (is (= 2 (:effect-version (instance))))
              (is (= [1 published-high] (get-in (instance) [:definition :params :step :bounds])))))
          (finally (show/stop! rt)))))))

(deftest refused-moves-name-their-reason-in-the-receipt-and-the-projection
  (let [model (assoc-in (live-model) [:registry :effects :wash :params :step]
                        {:type :integer :bounds [1 5] :default 1})
        rt (show/create-runtime {:model model})
        submit! (fn [type payload] (let [receipt (show/submit! rt type payload)] (show/tick! rt 250) @receipt))
        instance #(first (:instances (show/snapshot rt)))
        seen #(get-in (instance) [:parameter-sources :level :sources 0 :identity])
        outcome (fn [id] (some #(when (= id (:request-id %)) %) (:parameter-source-outcomes (show/snapshot rt))))]
    (try
      (let [{:keys [instance-id]} (submit! :command {:op :cue/launch :cue-id :wash :launch {:reload-policy :preserve-state}})
            address {:instance-id instance-id}
            move (fn [id expected endpoints]
                   (assoc address :param :step :from-param :level :expected-source expected
                          :binding endpoints :request-id id))
            refused (fn [id expected endpoints reason pattern]
                      (let [before (:parameter-sources (instance))
                            receipt (submit! :modulation-bind (move id expected endpoints))]
                        (testing (name reason)
                          (is (= :rejected (:status receipt)))
                          (is (= reason (get-in receipt [:details :reason])))
                          (is (re-find pattern (:message receipt)))
                          (is (= {:status :rejected :reason reason :message (:message receipt)}
                                 (select-keys (outcome id) [:status :reason :message]))
                              "the REPL and Studio read the same refusal from the projection")
                          (is (= (keys before) (keys (:parameter-sources (instance))))
                              "both inputs keep their sources"))))]
        (is (= :accepted (:status (submit! :modulation-bind (assoc address :param :level :binding saw)))))
        (let [shown (seen)]
          (submit! :modulation-bind (assoc address :param :level :binding (assoc saw :waveform :triangle)))
          (refused "replaced" shown {:from 1 :to 5} :stale-source #"replaced or edited after it was shown"))
        (let [shown (seen)]
          (is (= :accepted (:status (submit! :definition {:kind :effects
                                                          :definition (assoc (get-in model [:registry :effects :wash]) :version 2)}))))
          (refused "revised" shown {:from 1 :to 5} :stale-source #"effect revision changed from 1 to 2"))
        (refused "invalid" (seen) {:from 1 :to 9} :invalid-endpoints #"destination parameter schema")
        (refused "partial" (seen) {:from 1} :invalid-endpoints #"both destination endpoints")
        (is (= :accepted (:status (submit! :modulation-bind (assoc address :param :step :binding (assoc saw :from 1 :to 2))))))
        (refused "occupied" (seen) {:from 1 :to 5} :occupied-destination #"already bound")
        (is (= :accepted (:status (submit! :modulation-unbind (assoc address :param :step)))))
        (let [receipt (submit! :modulation-bind (move "accepted" (seen) {:from 1 :to 5}))]
          (is (= :accepted (:status receipt)))
          (is (= {:request-id "accepted" :status :accepted :epoch 0 :revision (:revision receipt)} (outcome "accepted")))))
      (finally (show/stop! rt)))))

(deftest moves-to-other-activations-validate-the-destination-and-carry-the-launch-phase
  (let [model (-> (fixture/model)
                  (assoc-in [:instances "0:2"] (assoc (fixture/instance "0:2" fixture/effect)
                                                      :order 1 :started-at-beat 2.0 :started-at-ms 1000.0))
                  (bind-to :level (assoc saw :phase 1/8)))
        frame {:time-ms 2000.0 :transport {:beat 4.0 :playing? true :bpm 120.0}}
        identity (get-in (sources/sample model frame {}) [:sources "0:1" :level :identity])
        move (fn [model & {:as changes}]
               (sources/bind model (merge {:instance-id "0:2" :param :level :from-instance-id "0:1" :from-param :level
                                           :expected-source identity :binding {:from 0.0 :to 1.0}} changes)
                             frame))
        reason (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo error (:reason (ex-data error)))))]
    (testing "launch phase still wraps when moving a restored version-one Pulse"
      (let [legacy (get-in (signals/new-registry) [:versions [:pulse 1]])
            old (-> model (assoc :waveforms (signals/new-registry [legacy]))
                    (bind-to :level (assoc saw :waveform :pulse :phase 1/8)))
            seen (get-in (sources/sample old frame {}) [:sources "0:1" :level :identity])
            moved (move old :expected-source seen)]
        (is (== 1/8 (get-in moved [:instances "0:2" :parameter-bindings :level :binding :phase])))))
    (testing "the waveform leaves its input and keeps its launch phase on the other activation"
      (let [moved (move model)
            sampled (sources/sample moved frame {})]
        (is (nil? (get-in moved [:instances "0:1" :parameter-bindings])))
        (is (= #{:level} (set (keys (get-in moved [:instances "0:2" :parameter-bindings])))))
        ;; 4 beats into 0:1 and 2 beats into 0:2, one-beat period: two cycles
        ;; later, 17/8, which the periodic saw wraps to 1/8.
        (is (== 1/8 (get-in moved [:instances "0:2" :parameter-bindings :level :binding :phase])))
        (is (= (get-in (sources/sample model frame {}) [:overrides "0:1" :level])
               (get-in sampled [:overrides "0:2" :level])))
        (is (= (dissoc (get-in model [:instances "0:2"]) :parameter-bindings)
               (dissoc (get-in moved [:instances "0:2"]) :parameter-bindings)))))
    (testing "a transport-referenced waveform keeps its binding and needs no clock"
      (let [transported (bind-to model :level (assoc saw :phase 1/8 :phase-reference :transport))
            identity (get-in (sources/sample transported frame {}) [:sources "0:1" :level :identity])
            moved (sources/bind transported {:instance-id "0:2" :param :level :from-instance-id "0:1" :from-param :level
                                             :expected-source identity :binding {:from 0.0 :to 1.0}})]
        (is (== 1/8 (get-in moved [:instances "0:2" :parameter-bindings :level :binding :phase])))))
    (testing "refusals name the unknown, ended or occupied activation"
      (is (= :clock-unavailable
             (reason #(sources/bind model {:instance-id "0:2" :param :level :from-instance-id "0:1" :from-param :level
                                           :expected-source identity :binding {:from 0.0 :to 1.0}}))))
      (is (= :unknown-instance (reason #(move model :from-instance-id "0:9"))))
      (is (= :unknown-instance (reason #(move model :instance-id "0:9"))))
      (is (= :destination-ended (reason #(move (assoc-in model [:instances "0:2" :phase] :releasing)))))
      (is (= :occupied-destination
             (reason #(move (sources/bind model {:instance-id "0:2" :param :level :binding saw})))))
      (is (= :stale-source (reason #(move model :expected-source (assoc identity 0 [0 99])))))
      (is (= :no-source (reason #(move model :from-param :missing)))))))

(defn- two-washes []
  (let [packet (atom nil)
        rt (show/create-runtime {:model (live-model)
                                 :sink {:send! (fn [bytes _] (reset! packet (mapv #(bit-and 255 %) (take 2 (get bytes 1)))))}})
        now (atom 0)
        submit! (fn [type payload] (let [receipt (show/submit! rt type payload)] (show/tick! rt @now) @receipt))
        app (web/app {:submit! (fn [type payload] (let [receipt (show/submit! rt type payload)] (show/tick! rt @now) receipt))
                      :heartbeat! (constantly nil)})]
    {:rt rt :packet packet :now now :submit! submit!
     :post (fn [route data]
             (let [response (app {:request-method :post :uri (str "/api/modulation/" route)
                                  :headers {"host" "localhost" "accept" "application/transit+json"
                                            "content-type" "application/transit+json"}
                                  :body (ByteArrayInputStream. (.getBytes (transit/encode data) "UTF-8"))})]
               (assoc (transit/decode (:body response)) :http (:status response))))
     :at (fn [time] (reset! now time) (show/tick! rt time))
     :launch (fn [time target]
               (reset! now time)
               (:instance-id (submit! :command {:op :cue/launch :cue-id :wash :launch {:targets [target]}})))
     :projection (fn [id] (some #(when (= id (:id %)) %) (:instances (show/snapshot rt))))}))

(deftest ring-moves-a-waveform-to-another-running-activation-without-a-phase-jump
  (let [owned [:id :order :params :phase :timing-meter :started-at-beat :started-at-ms :effect-version]
        run (fn [move?]
              (let [{:keys [rt packet submit! post at launch projection]} (two-washes)
                    value (fn [id] (get-in (projection id) [:parameter-sources :level :effective-value]))]
                (try
                  (let [left (launch 0 :left)
                        right (launch 250 :right)
                        _ (at 400)
                        _ (submit! :modulation-bind {:instance-id left :param :level
                                                     :binding (assoc saw :period {:beats 2} :phase 1/8)})
                        _ (at 600)
                        before (into {} (map (fn [id] [id (select-keys (get-in @(:state rt) [:model :instances id]) owned)])) [left right])
                        order (:active-instance-order (show/snapshot rt))
                        receipt (when move?
                                  (post "bind" {:instance-id right :param :level :from-instance-id left :from-param :level
                                                :expected-source (get-in (projection left) [:parameter-sources :level :sources 0 :identity])
                                                :binding {:from 0.0 :to 1.0} :request-id "across"}))
                        driven (if move? right left)
                        sample (fn [time] (at time) [(value driven) @packet])
                        running (mapv sample [600 850 1100])
                        _ (submit! :command {:op :transport/set :transport {:playing? false}})
                        stopped (mapv sample [1350 1600])
                        _ (submit! :command {:op :transport/set :transport {:playing? true}})
                        resumed (mapv sample [1600 1850])]
                    {:receipt receipt :left left :right right :order order
                     :after-order (:active-instance-order (show/snapshot rt))
                     :before before
                     :after (into {} (map (fn [id] [id (select-keys (get-in @(:state rt) [:model :instances id]) owned)])) [left right])
                     :left-sources (:parameter-sources (projection left))
                     :right-source (get-in (projection right) [:parameter-sources :level :sources 0])
                     :values (mapv first (concat running stopped resumed))
                     :packets (mapv second (concat running stopped resumed))})
                  (finally (show/stop! rt)))))
        moved (run true)
        reference (run false)]
    (is (= {:status :accepted :http 200} (select-keys (:receipt moved) [:status :http])) (pr-str (:receipt moved)))
    (is (empty? (:left-sources moved)) "the waveform left its source activation")
    (is (= :saw (get-in moved [:right-source :binding :waveform])))
    (is (= {:beats 2} (get-in moved [:right-source :binding :period])))
    (is (not= 1/8 (get-in moved [:right-source :binding :phase])) "the launch phase offset was carried")
    (is (= (:before moved) (:after moved)) "both activations keep their identity, parameters and clocks")
    (is (= (:order moved) (:after-order moved)))
    (testing "the moved waveform continues the phase the source would have had"
      (is (every? true? (map #(< (Math/abs (- (double %1) (double %2))) 1e-9) (:values moved) (:values reference)))
          (pr-str [(:values moved) (:values reference)]))
      (is (= (mapv (comp vec reverse) (:packets reference)) (:packets moved)))
      (is (every? #(= 64 (first %)) (:packets moved)) "the source returns to its 0.25 base"))
    (testing "a stopped transport freezes it and play resumes without catching up"
      (let [[_ _ at-stop stopped-a stopped-b resumed-at _] (:values moved)]
        (is (= at-stop stopped-a stopped-b resumed-at))))))

(deftest a-waveform-moved-to-a-paused-activation-holds-there-and-holds-stay-on-their-inputs
  (let [{:keys [rt submit! post at launch projection]} (two-washes)
        source (fn [id] (get-in (projection id) [:parameter-sources :level :sources 0]))
        value (fn [id] (get-in (projection id) [:parameter-sources :level :effective-value]))]
    (try
      (let [left (launch 0 :left)
            right (launch 250 :right)]
        (at 400)
        (is (= :accepted (:status (submit! :modulation-bind {:instance-id left :param :level
                                                             :binding (assoc saw :period {:beats 2} :phase 1/8)}))))
        (is (= :accepted (:status (post "hold" {:instance-id left :params [:level]}))))
        (is (= :accepted (:status (submit! :command {:op :instance/pause :instance-id right}))))
        (at 600)
        (is (true? (:held? (source left))))
        (let [receipt (post "bind" {:instance-id right :param :level :from-instance-id left :from-param :level
                                    :expected-source (:identity (source left)) :binding {:from 0.0 :to 1.0}})
              ;; 1.2 beats into the source at 120 BPM: phase 1/8 + 0.6 of the two-beat cycle.
              moved (value right)]
          (is (= :accepted (:status receipt)) (pr-str receipt))
          (is (< (Math/abs (- 0.725 moved)) 1e-9) (pr-str moved))
          (is (false? (:held? (source right))) "the source input's hold does not travel")
          (is (some? (get-in @(:state rt) [:model :modulation :holds left :level])) "the hold stays on its input")
          (at 1100)
          (is (= moved (value right)) "a paused destination holds the carried phase")
          (is (= :accepted (:status (submit! :command {:op :instance/resume :instance-id right}))))
          (is (= moved (value right)) "resume does not catch up")
          (at 1350)
          (is (< (Math/abs (- 0.975 (value right))) 1e-9) (pr-str (value right)))))
      (finally (show/stop! rt)))))

(deftest attach-and-move-validate-against-the-sampled-definition
  (doseq [[label endpoints status] [["fits the published revision" {:from 1 :to 3} :accepted]
                                    ["fits only the captured revision" {:from 1 :to 5} :rejected]]]
    (testing label
      (let [model (assoc-in (live-model) [:registry :effects :wash :params :step]
                            {:type :integer :bounds [1 5] :default 1})
            rt (show/create-runtime {:model model})
            enqueue! (partial show/submit! rt)
            tick! #(show/tick! rt 250)]
        (try
          (let [launch (enqueue! :command {:op :cue/launch :cue-id :wash :launch {:reload-policy :preserve-state}})
                _ (tick!)
                address {:instance-id (:instance-id @launch)}
                _ (enqueue! :modulation-bind (assoc address :param :level :binding saw))
                _ (tick!)
                identity (get-in (show/snapshot rt) [:instances 0 :parameter-sources :level :sources 0 :identity])
                revised (-> (get-in model [:registry :effects :wash]) (assoc :version 2)
                            (assoc-in [:params :step :bounds] [1 3])
                            (assoc-in [:params :hue] {:type :integer :bounds [1 3] :default 1}))
                publish (enqueue! :definition {:kind :effects :definition revised})
                ;; Applied after the publication in this owner cycle (its check is not
                ;; held) and no earlier frame deferred a compile, so both read revision 2.
                ;; A bind is an independent message: it never waits behind a held publication.
                attach (enqueue! :modulation-bind (assoc address :param :step :binding (merge saw endpoints)))
                move (enqueue! :modulation-bind (assoc address :param :hue :from-param :level :binding endpoints
                                                       :expected-source (assoc identity 2 2)))]
            (tick!)
            (is (= :accepted (:status @publish)))
            (is (= status (:status @attach)) (pr-str @attach))
            (is (= status (:status @move)) (pr-str @move))
            (when (= :accepted status)
              (is (nil? (get-in (show/snapshot rt) [:instances 0 :parameter-sources :step :error])))
              (is (= 3 (get-in (show/snapshot rt) [:instances 0 :parameter-sources :step :sources 0 :binding :to])))))
          (finally (show/stop! rt)))))))

(deftest observed-source-types-and-static-projection-cost
  (let [base (fixture/model)
        older (get-in base [:instances "0:1"])
        newer (assoc older :id "0:2" :order 1)
        model (-> base (assoc-in [:instances "0:2"] newer)
                  (assoc-in [:instances "0:1" :definition :spatial-volume :sources :level] {:variable [:ball :speed]})
                  (assoc :routing {:enabled? true
                                   :spec {:routes [{:id :bass :destination :left :source "audio/bass-pitch-hz"}]
                                          :destinations {:left {:param :level}}}
                                   :state {:routes {:bass {:instance-id "0:1"}}}}))
        live {:channel 2 :bridge-id "venue" :parameters {23 {:cue-id :wash :param :level :lane-note 60}
                                                          45 {:cue-id :wash :param :level :disabled? true}}}
        sources (sources/source-index model {:spatial-overrides {"0:1" {:level 0.5}} :live-routing live})]
    (is (= [:patch :spatial] (mapv :type (get-in sources ["0:1" :level]))))
    (is (= "audio/bass-pitch-hz" (get-in sources ["0:1" :level 0 :source-id])))
    (is (= {:variable [:ball :speed]} (get-in sources ["0:1" :level 1 :source])))
    (is (= [{:type :live :controller 23 :bridge-id "venue" :channel 2 :lane-note 60}]
           (get-in sources ["0:2" :level])))
    (is (empty? (sources/source-index base {})))
    (is (empty? (sources/project older {} #(throw (AssertionError. "Unbound static cards must not resolve parameters")) false)))))

(deftest composed-registered-waveforms-capture-their-lowered-input-version
  (let [library (signals/new-registry)
        composite (fn [registry version]
                    {:id :stacked :version version :range [0 1] :params {}
                     :expression (signals/sample registry :saw {:phase {:op :param :key signals/phase-input}})})
        first-library (signals/publish library (composite library 1))
        model (bind-to (assoc (fixture/model) :waveforms first-library) :level (assoc saw :waveform :stacked))
        sample (fn [m cache] (sources/sample m {:beat 0.25 :time-ms 125} cache))
        first-output (sample model {})
        replace-saw (assoc (get-in library [:waveforms :saw]) :version 2 :expression {:op :const :value 0.7})
        second-library (signals/publish first-library replace-saw)
        captured (sample (assoc model :waveforms second-library) first-output)
        updated (sample (assoc model :waveforms (signals/publish second-library (composite second-library 2)))
                        captured)]
    (is (= 0.25 (get-in first-output [:overrides "0:1" :level])))
    (is (= (:overrides first-output) (:overrides captured)))
    (is (= 0.7 (get-in updated [:overrides "0:1" :level])))))

(deftest random-sources-only-drive-after-an-actual-valid-sample
  (let [model (fixture/model fixture/all-types)
        start (fixture/start {:params [:unbounded :level]})
        initial (modulation/advance start model (fixture/frame 0))
        index #(sources/source-index (assoc model :modulation (:state %)) {:diagnostics (:diagnostics %)})
        source (fn [result param] (get-in (index result) ["0:1" param 0]))
        held (modulation/hold (:state initial) {:instance-id "0:1" :params [:level]})
        resume (modulation/release-hold held "0:1" [:level])
        between (modulation/advance resume model (fixture/frame 1/2))]
    (is (true? (:pending? (source initial :unbounded))))
    (is (string? (:error (source initial :unbounded))))
    (is (nil? (:pending? (source initial :level))))
    (is (true? (:held? (source {:state held} :level))))
    (is (true? (:pending? (source between :level))))
    (is (nil? (:pending? (source (modulation/advance (:state between) model (fixture/frame 1)) :level))))))

(deftest restored-random-source-matches-the-captured-dmx-before-another-tick
  (let [packet (atom nil)
        rt (show/create-runtime {:model (live-model) :sink {:send! (fn [bytes _] (reset! packet (bit-and 255 (first (get bytes 1)))))}})
        submit! (fn [op body time] (let [ack (show/submit! rt op body)] (show/tick! rt time) @ack))]
    (try
      (let [id (:instance-id (submit! :command {:op :cue/launch :cue-id :wash :launch {:targets [:left]}} 0))]
        (submit! :modulation-start {:id :dice :seed 13 :every {:beats 1} :select {:instance-ids [id]}
                                    :params [:level] :ranges {:level [0.8 0.8]}} 10)
        (is (= 204 @packet))
        (let [source (show/export-show-source rt)
              schedule #(select-keys (first (get-in @(:state rt) [:model :modulation :controllers])) [:seed :ticks :next-beat])
              saved (schedule)]
          (is (= :accepted (:status (submit! :import {:source source} 20))))
          (let [restored (first (:instances (show/snapshot rt)))]
            (is (not= id (:id restored)))
            (is (= 204 @packet))
            (is (= saved (schedule)))
            (is (= 0.25 (get-in restored [:parameter-sources :level :base-value])))
            (is (= 0.8 (get-in restored [:parameter-sources :level :effective-value])))
            (is (= :random (get-in restored [:parameter-sources :level :sources 0 :type]))))))
      (finally (show/stop! rt)))))

(deftest a-failed-response-remains-visible-only-on-the-affected-input
  (let [model (assoc (fixture/model fixture/all-types) :responses
                     [{:id :gate-envelope :params [:gate :level] :operation :replace :range [0.7 0.7]
                       :state {:started-at-ms 0}}])
        rt (show/create-runtime {:model model})]
    (try
      (let [params (:parameter-sources (first (:instances (show/snapshot rt))))]
        (is (string? (get-in params [:gate :error])))
        (is (= :gate-envelope (get-in params [:gate :sources 0 :id])))
        (is (string? (get-in params [:gate :sources 0 :error])))
        (is (nil? (get-in params [:gate :effective-value])))
        (is (nil? (get-in params [:level :error])))
        (is (= 0.7 (get-in params [:level :effective-value])))
        (is (= [{:type :response :id :gate-envelope}] (get-in params [:level :sources]))))
      (finally (show/stop! rt)))))

(deftest layer-priority-is-a-typed-bounded-destination
  (let [model (fixture/model)
        priority (fn [binding] (sources/bind model {:instance-id "0:1" :param sources/priority-param :binding binding}))
        lfo (assoc saw :from -2 :to 3)
        bound (priority lfo)]
    (is (= sources/priority-schema (get-in bound [:instances "0:1" :parameter-bindings :layer/priority :schema])))
    (is (= {:type :integer :bounds [-1000 1000] :default 0 :category :priority
            :unit :layer-priority :name "Layer priority"}
           sources/priority-schema))
    (is (params/valid-schema? sources/priority-schema))
    (testing "endpoints are integer tiers within the bounds"
      (doseq [binding [(assoc lfo :from 0.5) (assoc lfo :to 1001) (assoc lfo :from ##NaN)]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"endpoints" (priority binding)))))
    (testing "hysteresis is validated and accepted only by the priority destination"
      (is (priority (assoc lfo :hysteresis {:band 0 :dwell {:beats 1/2}})))
      (doseq [hysteresis [{:band -1} {:band 9} {:dwell {:ms 50}} {:width 1} []]]
        (is (thrown? clojure.lang.ExceptionInfo (priority (assoc lfo :hysteresis hysteresis))) (pr-str hysteresis)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Only a layer priority"
            (bind-to model :level (assoc saw :hysteresis {:band 0})))))
    (testing "unknown instances and compound layer members are rejected"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown running instance"
            (sources/bind model {:instance-id "missing" :param :layer/priority :binding lfo})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Compound layer"
            (sources/bind (assoc-in model [:instances "0:1" :source :native-layer] {:id :layer})
                          {:instance-id "0:1" :param :layer/priority :binding lfo}))))
    (testing "a waveform moves to and from priority with the destination's own policy"
      (let [moving (bind-to model :level saw)
            source-id (get-in (sources/sample moving (fixture/frame 0) {}) [:sources "0:1" :level :identity])
            moved (sources/bind moving {:instance-id "0:1" :from-param :level :param :layer/priority
                                        :expected-source source-id :binding {:from -1 :to 1}})
            back-identity (get-in (sources/sample moved (fixture/frame 0) {}) [:sources "0:1" :layer/priority :identity])
            hysteretic (assoc-in moved [:instances "0:1" :parameter-bindings :layer/priority :binding :hysteresis] {:band 0})
            back (sources/bind hysteretic {:instance-id "0:1" :from-param :layer/priority :param :level
                                           :expected-source back-identity :binding {:from 0.0 :to 1.0}})]
        (is (= #{:layer/priority} (set (keys (get-in moved [:instances "0:1" :parameter-bindings])))))
        (is (= #{:level} (set (keys (get-in back [:instances "0:1" :parameter-bindings])))))
        (is (not (contains? (get-in back [:instances "0:1" :parameter-bindings :level :binding]) :hysteresis)))))))

(deftest quantized-priority-uses-a-band-and-musical-dwell
  (let [bounds [-1000 1000]
        run (fn [hysteresis samples]
              (mapv :value (rest (reductions (fn [previous [raw beat]]
                                               (sources/quantize-priority hysteresis {:beats-per-bar 4 :bars-per-phrase 4} bounds
                                                                          previous raw beat))
                                             nil samples))))]
    (testing "a Schmitt band around each tier boundary"
      (is (= [0 0 0 1 1 1 0 0 -1 -1 0]
             (run {:band 1/4} (map vector [0.0 0.5 0.74 0.75 0.5 0.26 0.25 -0.74 -0.75 -0.26 -0.25] (range))))))
    (testing "no band switches at each rounded boundary"
      (is (= [0 1 0 1] (run {:band 0} (map vector [0.49 0.5 0.49 0.5] (range))))))
    (testing "a large jump changes several tiers at once and clamps at the bounds"
      (is (= [0 3 1000] (run {:band 1/4} [[0 0] [3.2 1] [2000 2]]))))
    (testing "dwell is measured in beats since the last change; a seek back re-arms it"
      (is (= [0 0 1 1 0 0 1] (run {:band 0 :dwell {:beats 1}}
                                 [[0 0] [1 0.5] [1 1] [0 1.5] [0 2] [1 2.25] [1 0.25]]))))
    (testing "bars use the captured meter"
      (is (= [0 0 1 1 0] (run {:band 0 :dwell {:bars 1}} [[0 0] [1 3.9] [1 4] [0 7.9] [0 8]]))))))

(deftest captured-artdmx-modulated-priority-swaps-two-layers-at-predicted-frames
  (let [packet (volatile! nil)
        sink {:send! (fn [universes _] (vreset! packet (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}
        rt (show/create-runtime {:model (live-model) :sink sink})
        now (atom 0)
        submit! (fn [op body] (let [ack (show/submit! rt op body)] (show/tick! rt @now) ack))
        app (web/app {:submit! submit! :heartbeat! (constantly nil)})
        post (fn [data]
               (:status (app {:request-method :post :uri "/api/modulation/bind"
                              :headers {"host" "localhost" "content-type" "application/transit+json"}
                              :body (ByteArrayInputStream. (.getBytes (transit/encode data) "UTF-8"))})))
        launch (fn [level] (:instance-id @(submit! :command {:op :cue/launch :cue-id :wash :launch {:params {:level level}}})))
        ;; ArtDMX data starts after the 18-byte header; the left head's dimmer is channel 1.
        dimmer (fn [] (bit-and 255 (nth @packet 18)))
        capture (fn [low times]
                  (mapv (fn [t]
                          (reset! now t)
                          (show/tick! rt t)
                          (let [snapshot (show/snapshot rt)
                                low-view (some #(when (= low (:id %)) %) (:instances snapshot))]
                            {:t t :dimmer (dimmer)
                             :priority (get-in low-view [:parameter-sources :layer/priority :effective-value])
                             :committed (:active-instance-order snapshot)
                             :effective (:effective-instance-order snapshot)}))
                        times))
        swaps (fn [frames] (keep (fn [[a b]] (when (not= (:dimmer a) (:dimmer b)) (:t b))) (partition 2 1 frames)))]
    (try
      (let [low (launch 0.2) high (launch 0.8)
            bind (fn [binding] (post {:instance-id low :param :layer/priority :binding binding}))
            ;; Triangle over four beats: tier -1, rising through 0 to 1, then back.
            ;; The half-frame phase keeps every hysteresis threshold between frames.
            sweep {:type :lfo :waveform :triangle :period {:beats 4} :phase-reference :transport
                   :phase 1/160 :from -1 :to 1}]
        (is (= 204 (dimmer)) "the later equal-priority launch is on top")
        (is (= 200 (bind sweep)))
        (let [frames (capture low (range 25 4001 25))
              on-top? (fn [t] (some #(<= (first %) t (second %)) [[875 1350] [2875 3350]]))]
          (testing "the low layer is on top exactly while its tier is above the other layer"
            (is (= (mapv #(if (on-top? (:t %)) 51 204) frames) (mapv :dimmer frames)))
            (is (= [875 1375 2875 3375] (swaps frames)))
            (is (= #{-1 0 1} (set (map :priority frames))))
            (is (every? #(= (if (on-top? (:t %)) 1 (:priority %)) (:priority %)) frames)))
          (testing "a tier tie keeps launch order and the committed model never changes"
            (is (every? #(= [low high] (:committed %)) frames))
            (is (= (mapv #(if (on-top? (:t %)) [high low] [low high]) frames) (mapv :effective frames)))
            (is (= {:priority 0} (select-keys (get-in @(:state rt) [:model :instances low])
                                              [:priority :render-priority :render-order])))))
        (let [flutter (assoc sweep :period {:beats 1/4} :phase 0 :from 0 :to 1)]
          (testing "without a band a fast LFO near the boundary swaps on its crossings"
            (reset! now 4000)
            (is (= 200 (bind (assoc flutter :hysteresis {:band 0}))))
            (is (= 32 (count (swaps (capture low (range 4025 6001 25)))))))
          (testing "a minimum dwell of one beat bounds the swap rate"
            (reset! now 6000)
            (is (= 200 (bind (assoc flutter :hysteresis {:band 0 :dwell {:beats 1}}))))
            (let [times (swaps (capture low (range 6025 8001 25)))]
              (is (<= 3 (count times) 4) (pr-str times))
              (is (every? #(>= % 500) (map - (rest times) times)) (pr-str times))))
          (testing "a half-tier band leaves the boundary oscillation with no swaps"
            (reset! now 8000)
            (is (= 200 (bind (assoc flutter :hysteresis {:band 1/2}))))
            (let [frames (capture low (range 8025 9001 25))]
              (is (empty? (swaps frames)))
              (is (every? #(= 204 (:dimmer %)) frames)))))
        (testing "holding priority restores the committed order and unbinding removes the source"
          (is (= 200 (:status (app {:request-method :post :uri "/api/modulation/hold"
                                    :headers {"host" "localhost" "content-type" "application/transit+json"}
                                    :body (ByteArrayInputStream. (.getBytes (transit/encode {:instance-id low :params [:layer/priority]}) "UTF-8"))}))))
          (is (= [low high] (:effective-instance-order (show/snapshot rt))))))
      (finally (show/stop! rt)))))

(deftest only-the-priority-destination-accepts-hysteresis
  (let [model (assoc-in (fixture/model) [:instances "0:1" :definition :params :rank]
                        {:type :integer :bounds [-1000 1000] :default 0 :category :priority})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Only a layer priority"
          (bind-to model :rank (assoc saw :from 0 :to 2 :hysteresis {:band 0}))))
    (is (bind-to model :rank (assoc saw :from 0 :to 2)))))

(deftest manual-priority-commands-hold-a-modulated-layer-priority
  (let [packet (volatile! nil)
        sink {:send! (fn [universes _] (vreset! packet (bit-and 255 (aget ^bytes (get universes 1) 0))))}
        rt (show/create-runtime {:model (live-model) :sink sink})
        now (atom 0)
        submit! (fn [op body] (let [ack (show/submit! rt op body)] (show/tick! rt @now) @ack))
        app (web/app {:submit! (fn [op body] (let [ack (show/submit! rt op body)] (show/tick! rt @now) ack))
                      :heartbeat! (constantly nil)})
        studio-command! (fn [command]
                          (let [response (app {:request-method :post :uri "/api/command"
                                               :headers {"host" "localhost" "content-type" "application/transit+json"
                                                         "accept" "application/transit+json" "x-tolglow-form" "studio-v1"}
                                               :body (ByteArrayInputStream. (.getBytes ^String (transit/encode command) "UTF-8"))})]
                            [(:status response) (:status (transit/decode (:body response)))]))
        launch (fn [level] (:instance-id (submit! :command {:op :cue/launch :cue-id :wash :launch {:params {:level level}}})))
        source (fn [id] (get-in (some #(when (= id (:id %)) %) (:instances (show/snapshot rt)))
                                [:parameter-sources :layer/priority :sources 0]))
        hold (fn [id] (get-in @(:state rt) [:model :modulation :holds id :layer/priority]))
        frame! (fn [] (show/tick! rt (swap! now + 25)) @packet)]
    (try
      (let [low (launch 0.2) high (launch 0.8)]
        ;; The waveform keeps the earlier launch at tier -3, under the other layer.
        (is (= :accepted (:status (submit! :modulation-bind {:instance-id low :param :layer/priority
                                                             :binding (assoc saw :from -3 :to -3)}))))
        (is (= 204 (frame!)))
        (testing "a REPL priority edit holds the waveform with a recorded reason"
          (is (= :accepted (:status (submit! :command {:op :instance/set-priority :instance-id low :priority 5}))))
          (is (= {:until-beat nil :reason :manual-priority} (hold low)))
          (is (= [true :manual-priority] ((juxt :held? :hold-reason) (source low))))
          (is (= 51 (frame!)) "the operator's priority is lit, not the waveform's tier")
          (is (= [high low] (:effective-instance-order (show/snapshot rt)))))
        (testing "resuming returns the layer to the waveform"
          (is (= :accepted (:status (submit! :modulation-resume {:instance-id low :params [:layer/priority]}))))
          (is (nil? (hold low)))
          (is (= 204 (frame!))))
        (testing "a Studio move-after on the modulated launch holds it too"
          (is (= :accepted (:status (submit! :command {:op :instance/set-priority :instance-id low :priority 0}))))
          (is (= :accepted (:status (submit! :modulation-resume {:instance-id low :params [:layer/priority]}))))
          (is (= 204 (frame!)))
          (let [{:keys [revision epoch runtime-id]} (show/snapshot rt)]
            (is (= [200 :accepted] (studio-command! {:op :instance/move-after :instance-id low :after-instance-id high
                                                     :expected-revision revision :epoch epoch :runtime-id runtime-id
                                                     :source {:adapter :web :session-id "priority"}}))))
          (is (= :manual-priority (:reason (hold low))))
          (is (= 51 (frame!))))
        (testing "an unbound launch moved by the operator records no hold"
          (is (= :accepted (:status (submit! :command {:op :instance/set-priority :instance-id high :priority 9}))))
          (is (nil? (hold high)))))
      (finally (show/stop! rt)))))

(deftest a-move-during-a-deferred-compile-validates-against-the-sampled-revision
  ;; The compile worker is stepped by hand, so revision 2 stays pending (#774).
  (let [tasks (atom [])
        model (assoc-in (live-model) [:registry :effects :wash :params :step] {:type :integer :bounds [1 5] :default 1})
        rt (show/create-runtime {:model model :workspace-options nil :effect-log! (fn [_])
                                 :background-compile (fn [task] (swap! tasks conj task))})
        work! (fn [only] (let [run (filterv only @tasks)]
                           (swap! tasks #(into [] (remove only) %))
                           (doseq [task run] (task))))
        submit! (fn [type payload] (let [reply (show/submit! rt type payload)] (show/tick! rt 250) (deref reply 2000 nil)))
        instance #(first (:instances (show/snapshot rt)))
        source #(get-in (instance) [:parameter-sources % :sources 0])]
    (try
      (let [{:keys [instance-id] :as launch} (submit! :command {:op :cue/launch :cue-id :wash
                                                               :launch {:reload-policy :preserve-state}})
            address {:instance-id instance-id}]
        (work! (constantly true))
        (show/tick! rt 250)
        (is (= :accepted (:status launch)))
        (is (= :accepted (:status (submit! :modulation-bind (assoc address :param :level :binding saw)))))
        (let [reply (show/submit! rt :definition {:kind :effects
                                                  :definition (-> (get-in model [:registry :effects :wash]) (assoc :version 2)
                                                                  (assoc-in [:params :step :bounds] [1 3]))})]
          (work! programs/ahead?)
          (show/tick! rt 250)
          (is (= :accepted (:status (deref reply 2000 nil)))))
        (show/tick! rt 250)
        (is (seq @tasks) "revision 2's programs are still compiling")
        (is (= 1 (:effect-version (instance))))
        (is (= 1 (nth (:identity (source :level)) 2)) "the projection shows the sampled revision")
        (let [move (submit! :modulation-bind (assoc address :from-param :level :param :step
                                                    :expected-source (:identity (source :level))
                                                    :binding {:from 1 :to 5}))]
          (is (= :accepted (:status move)) (pr-str move))
          (is (nil? (:error (source :step))) "revision 1 samples the moved waveform")
          (is (nil? (source :level))))
        (testing "after adoption the waveform is sampled against revision 2"
          (work! (constantly true))
          (show/tick! rt 250)
          (show/tick! rt 250)
          (is (= 2 (:effect-version (instance))))
          (is (string? (:error (source :step))) "endpoints outside revision 2 show as a diagnostic")))
      (finally (show/stop! rt)))))

(deftest cross-activation-moves-keep-the-phase-across-meters-a-paused-source-and-a-stopped-transport
  (let [wave (assoc saw :period {:bars 1} :phase 0.1)
        base (-> (fixture/model)
                 (assoc-in [:instances "0:2"] (assoc (fixture/instance "0:2" fixture/effect)
                                                     :order 1 :started-at-beat 2.5 :started-at-ms 1250.0
                                                     :timing-meter {:beats-per-bar 3 :beat-unit 4}))
                 (bind-to :level wave))
        frame (fn [beat playing?] {:time-ms (* 500.0 beat) :transport {:beat beat :playing? playing? :bpm 120.0}})
        value (fn [model f id] (get-in (sources/sample model f {}) [:overrides id :level]))
        move (fn [model f]
               (sources/bind model {:instance-id "0:2" :param :level :from-instance-id "0:1" :from-param :level
                                    :expected-source (get-in (sources/sample model f {}) [:sources "0:1" :level :identity])
                                    :binding {:from 0.0 :to 1.0}}
                             f))
        close? #(< (Math/abs (- (double %1) (double %2))) 1e-9)]
    (testing "a 4/4 source moved to a 3/4 destination continues, then runs in the destination's bar"
      (let [now (frame 6.0 true) moved (move base now)
            before (value base now "0:1") after (value moved now "0:2")
            later (value moved (frame 6.5 true) "0:2")]
        (is (close? before after) (pr-str [before after]))
        (is (close? (/ 0.5 3) (- later after)) "half a beat is a sixth of a 3/4 bar")
        (is (close? (/ 0.5 4) (- (value base (frame 6.5 true) "0:1") before)) "and was an eighth of the 4/4 bar")))
    (testing "a paused source carries the phase its frozen clock shows"
      (let [paused (update-in base [:instances "0:1" :system] merge {:paused? true :paused-clock {:beat 5.0 :time-ms 2500.0}})
            now (frame 6.0 true)]
        (is (close? (value paused now "0:1") (value (move paused now) now "0:2")))))
    (testing "a move while the transport is stopped holds until it plays, without catching up"
      (let [now (frame 6.0 false) moved (move base now) held (value moved now "0:2")]
        (is (close? (value base now "0:1") held))
        ;; The transport beat does not advance while stopped, whatever the wall clock says.
        (is (close? held (value moved {:time-ms 9000.0 :transport {:beat 6.0 :playing? false :bpm 120.0}} "0:2")))
        (is (close? (+ held (/ 0.5 3)) (value moved (frame 6.5 true) "0:2")) "play resumes from the held phase")))
    (testing "a custom waveform keeps its unwrapped offset; a built-in one wraps"
      (let [custom (assoc (get-in @(deref #'sources/builtins) [:waveforms :saw]) :id :house/ramp :name "Ramp")
            registry (signals/publish (signals/new-registry) custom)
            model (-> base (assoc :waveforms registry) (bind-to :level (assoc wave :waveform :house/ramp))
                      (assoc-in [:instances "0:2" :started-at-beat] 5.5))
            now (frame 6.0 true)
            phase #(get-in (move % now) [:instances "0:2" :parameter-bindings :level :binding :phase])]
        (is (<= 0.0 (phase base) 1.0))
        (is (< 1.0 (phase model)) "1/10 + 6/4 - 1/6 is not wrapped")
        (is (close? (value model now "0:1") (value (move model now) now "0:2")))))))

(deftest destination-policy-refusals-name-their-reason
  (let [model (-> (fixture/model)
                  (assoc-in [:instances "0:2"] (assoc (fixture/instance "0:2" fixture/effect)
                                                      :order 1 :timing-meter {:beats-per-bar 3 :beat-unit 4}))
                  (bind-to :level saw))
        frame {:time-ms 1000.0 :transport {:beat 2.0 :playing? true :bpm 120.0}}
        reason (fn [model changes]
                 (try (sources/bind model (merge {:instance-id "0:2" :param :level :from-instance-id "0:1" :from-param :level
                                                  :expected-source (get-in (sources/sample model frame {}) [:sources "0:1" :level :identity])
                                                  :binding {:from 0.0 :to 1.0}} changes)
                                    frame)
                      nil
                      (catch clojure.lang.ExceptionInfo error (:reason (ex-data error)))))]
    (is (= :native-layer-priority
           (reason (assoc-in model [:instances "0:2" :source :native-layer] {:id :layer})
                   {:param :layer/priority :binding {:from -1 :to 1}})))
    ;; 1/3500 bar: 4/875 beats in the source's 4/4, under 1/1024 beat in the destination's 3/4.
    (is (= :period-out-of-range (reason (bind-to model :level (assoc saw :period {:bars 1/3500})) {})))
    (is (nil? (reason model {})))))

(deftest clipped-waveform-endpoints-may-pass-the-bounds-and-the-sample-is-clamped
  (let [model (fixture/model)
        swing (assoc saw :from -1.0 :to 1.0)
        bound (bind-to model :level (assoc swing :clip? true))
        level #(get-in (sources/sample bound (fixture/frame %) {}) [:overrides "0:1" :level])]
    (testing "a -1 to 1 saw on [0 1] rests at 0 for half its cycle, then rises twice as fast"
      (is (= [0.0 0.0 0.0 0.5] (mapv level [0 1/4 1/2 3/4]))))
    (testing "without :clip? the bounds still refuse the endpoints"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"satisfy the destination"
                            (bind-to model :level swing))))
    (testing "clip still needs finite values of the destination type"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"finite values"
                            (bind-to model :level (assoc swing :clip? true :to ##Inf))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"true or false"
                            (bind-to model :level (assoc swing :clip? :yes)))))
    (testing "only bounded number and integer destinations accept it"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bounded number"
                            (sources/bind model {:instance-id "0:1" :param sources/priority-param
                                                 :binding (assoc saw :from -1 :to 1 :clip? true)})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bounded number"
                            (bind-to (assoc-in model [:instances "0:1" :definition :params :level :bounds] nil)
                                     :level (assoc swing :clip? true)))))))

(deftest an-adsr-waveform-binds-with-its-stage-inputs
  (let [binding (assoc saw :waveform :adsr :inputs {:attack 1/4 :decay 1/4 :sustain 1/2 :release 1/4})
        bound (bind-to (fixture/model) :level binding)
        level #(get-in (sources/sample bound (fixture/frame %) {}) [:overrides "0:1" :level])]
    (is (= [0.0 1.0 0.5 0.5 0.25] (mapv #(/ (Math/round (* 1e6 (double (level %)))) 1e6) [0 1/4 1/2 3/4 7/8])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"registered scalar parameters"
                          (bind-to (fixture/model) :level (assoc-in binding [:inputs :attack] 2))))))

(deftest captured-artdmx-random-priority-raises-a-layer-and-a-waveform-wins
  (let [packet (volatile! nil)
        sink {:send! (fn [universes _] (vreset! packet (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}
        rt (show/create-runtime {:model (live-model) :sink sink})
        now (atom 0)
        submit! (fn [op body] (let [ack (show/submit! rt op body)] (show/tick! rt @now) @ack))
        launch (fn [level] (:instance-id (submit! :command {:op :cue/launch :cue-id :wash :launch {:params {:level level}}})))
        dimmer (fn [] (bit-and 255 (nth @packet 18)))
        tick! (fn [t] (reset! now t) (show/tick! rt t) (dimmer))]
    (try
      (let [low (launch 0.2) high (launch 0.8)
            reading (fn [] (get-in (some #(when (= low (:id %)) %) (:instances (show/snapshot rt)))
                                   [:parameter-sources :layer/priority]))]
        (is (= 204 (tick! 25)) "the later equal-priority launch is on top")
        (is (= :accepted (:status (submit! :modulation-start
                                           {:id :rank :seed 3 :select {:instance-ids [low]}
                                            :params [:layer/priority] :ranges {:layer/priority [1 1]}}))))
        (testing "the drawn tier puts the earlier layer on top for this frame only"
          (is (every? #(= 51 %) (map tick! (range 50 1001 50))))
          (is (= [high low] (:effective-instance-order (show/snapshot rt))))
          (is (= [low high] (:active-instance-order (show/snapshot rt))))
          (is (= 0 (get-in @(:state rt) [:model :instances low :priority])))
          (is (= {:base-value 0 :effective-value 1} (select-keys (reading) [:base-value :effective-value]))
              "Studio and Push read the drawn tier"))
        (testing "a waveform bound to the same instance's priority wins over the random tier"
          (is (= :accepted (:status (submit! :modulation-bind
                                             {:instance-id low :param :layer/priority
                                              :binding {:type :lfo :waveform :saw :period {:beats 1}
                                                        :from -3 :to -2}}))))
          (is (every? #(= 204 %) (map tick! (range 1050 2001 50))))
          (is (= [low high] (:effective-instance-order (show/snapshot rt))))
          (is (#{-3 -2} (:effective-value (reading))) "the reading follows the waveform tier that renders"))
        (testing "a manual priority holds the destination against the random tier too"
          (is (= :accepted (:status (submit! :modulation-unbind {:instance-id low :param :layer/priority}))))
          (is (= 51 (tick! 2050)) "the random tier is back on top")
          (is (= :accepted (:status (submit! :command {:op :instance/set-priority :instance-id low :priority -1}))))
          (is (every? #(= 204 %) (map tick! (range 2100 3001 50))))
          (is (= [low high] (:effective-instance-order (show/snapshot rt))))))
      (finally (show/stop! rt)))))
