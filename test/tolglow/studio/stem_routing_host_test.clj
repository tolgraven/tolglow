(ns tolglow.studio.stem-routing-host-test
  "Named stems through the real show owner (#675): a multichannel capture,
  per-stem onsets launching a cue through an event subscriber, and a stem
  level driving a cue parameter through the signal patch, with a transport
  stop part-way. Injected PCM only; no device is opened."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [afterglow.control.model :as control]
            [tolglow.audio.stem-fixtures :as fixtures]
            [tolglow.audio.stem-routes :as stem-routes]
            [tolglow.connections :as connections]
            [tolglow.show :as show]
            [tolglow.stems :as stems]
            [tolglow.studio :as studio])
  (:import [java.io ByteArrayInputStream]))

(def head {:id :head :position [0 0 0] :universe 1 :address 1 :channels {:dimmer 1 :red 2 :green 3 :blue 4}})

(def effects
  {:hit {:id :hit :version 1 :params {} :duration {:beats 1/4}
         :outputs {:dimmer {:op :const :value 1.0} :color {:op :const :value [1.0 1.0 1.0]}}}
   :wash {:id :wash :version 1 :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
          :outputs {:dimmer {:op :param :key :level} :color {:op :const :value [0.0 0.0 1.0]}}}})

(defn- model []
  (-> (control/new-show {:rig {:fixtures [head]}
                         :registry {:effects effects
                                    :cues {:hit {:id :hit :version 1 :effect-id :hit}
                                           :wash {:id :wash :version 1 :effect-id :wash}}}})
      (assoc :time-ms 0.0)
      (update :transport assoc :time-ms 0.0 :beat 0.0 :bpm 120.0 :playing? true)))

(defn- apply-at! [runtime type payload time]
  (let [receipt (show/submit! runtime type payload)]
    (show/tick! runtime time)
    (deref receipt 1000 ::missing)))

(defn- default-routes! [runtime]
  (let [{:keys [receipt]} (stems/route-onset! runtime :kick :hit)
        {:keys [saved enabled]} (stems/route-level! runtime :guitar :wash :level)]
    [receipt saved enabled]))

(defn- run-stems!
  "Play the four-stem render through capture, ticking the owner at every
  block start. transport! receives each block's start time first; route!
  submits the routes and returns their receipts."
  ([rendered transport!] (run-stems! rendered transport! default-routes!))
  ([rendered transport! route!]
  (let [runtime-ref (atom nil) launches (atom []) levels (atom [])
        bytes (fixtures/pcm16 rendered)
        open! (fn [_] (fixtures/memory-source bytes 4 480
                                              (fn [frame]
                                                (let [t (/ frame 48.0) runtime @runtime-ref]
                                                  (when (pos? t)
                                                    (transport! runtime t)
                                                    (show/tick! runtime t)
                                                    (let [model (:model @(:state runtime))
                                                          wash (some #(when (= :wash (:cue-id %)) %) (vals (:instances model)))]
                                                      (swap! levels conj [t (get-in model [:transport :playing?])
                                                                          (get-in wash [:params :level])
                                                                          (get-in model [:audio-lfos :lfos :swell :config :band])])))))))
        runtime (show/create-runtime {:model (model) :workspace-options nil :audio-options {:open-source! open!}})]
    (reset! runtime-ref runtime)
    (try
      (show/attach-observer! runtime :stem-launches
        (fn [] {:events! (fn [_ events _ _]
                          (swap! launches into (keep #(when (and (= :instance/launched (:type %))
                                                                 (= :hit (get-in % [:data :cue-id])))
                                                        (get-in % [:time :beat])) events)))
                :frame! (fn [_]) :tracing? (constantly false) :close! (fn [])}))
      ;; Route through the same REPL operations Studio's stem panel submits.
      (let [receipts (route! runtime)]
        (show/tick! runtime 0.0)
        (is (every? #{:accepted} (mapv #(:status (deref % 1000 ::missing)) receipts))))
      (is (= :accepted (:status (apply-at! runtime :command {:op :cue/launch :cue-id :wash} 0.0))))
      ;; The injected stream reads faster than real time; keep the capture
      ;; clock past every sample it reads.
      (swap! (:clock runtime) assoc :time-ms 60000.0)
      (let [handle (connections/start-audio! (:connections runtime) (fixtures/capture-config rendered)
                                             (show/audio-callbacks runtime))
            ;; Each PCM block runs a full owner tick. The assertions use the
            ;; injected clock, so allow slower build workers more wall time.
            result (deref (:result handle) 60000 ::timeout)]
        (is (= :completed (:status result)) (pr-str result)))
      (let [end (/ (:frames rendered) 48.0)]
        (doseq [t [(+ end 1) (+ end 2)]] (transport! runtime t) (show/tick! runtime t)))
      {:launches @launches :levels @levels :model (:model @(:state runtime)) :saved (show/export-show runtime)
       :view (stems/view runtime)
       :status (show/audio-action! runtime :status {})}
      (finally (show/stop! runtime))))))

(deftest kick-onsets-launch-a-cue-on-each-beat-and-a-guitar-level-drives-a-parameter
  (let [rendered (fixtures/render {:bpm 120.0 :bars 4})
        {:keys [launches levels model status saved view]} (run-stems! rendered (fn [_ _]))
        beats launches
        kicks (mapv :beat (get-in rendered [:onsets :kick]))]
    (is (= (count kicks) (count beats)) (pr-str beats))
    (testing "each launch follows its kick by less than an eighth of a beat (detection, one block and one frame)"
      (doseq [[kick beat] (map vector kicks beats)]
        (is (<= 0.0 (- beat kick) 0.125) [kick beat])))
    (testing "the stems are reported per channel, with counts matching the fixture"
      (is (= {:kick 16 :snare 8 :bass 16 :guitar 8}
             (update-vals (get-in status [:features :stems]) :onset-count)))
      (is (= [1 2 3 4] (mapv #(get-in status [:features :stems % :channel]) [:kick :snare :bass :guitar]))))
    (testing "a saved show keeps the named stems and the routes that read them"
      (is (= [[:kick 1 :kick] [:snare 2 :snare] [:bass 3 :bass] [:guitar 4 :guitar]]
             (mapv (juxt :id :channel :preset) (get-in saved [:model :integrations :audio-capture :config :stems]))))
      (is (= #{"stem/guitar/level"} (set (keys (get-in saved [:model :routing :spec :sources])))))
      (is (= :stem/kick (get-in (first (get-in saved [:model :event-subscribers :subscribers])) [:match :emitter-id]))))
    (testing "the REPL view lists each stem with its live counts and routes"
      (is (= [:kick :snare :bass :guitar] (mapv :id view)))
      (is (= 16 (:onset-count (first view))))
      (is (= [{:subscriber-id :stem-kick-hit :enabled? true
               :actions [{:op :cue/launch :select {:ids [:hit] :pick :first}}]}]
             (get-in (first view) [:routes :onsets])))
      (is (= [{:route-id :stem-guitar-level-wash-level :feature :level :cue-id :wash :param :level}]
             (get-in (last view) [:routes :ports]))))
    (testing "stem ports are learned by the patch bay"
      (is (every? #(contains? (get-in model [:routing :ports]) %)
                  ["stem/kick/level" "stem/kick/onset" "stem/guitar/level" "stem/bass/onset"])))
    (testing "the guitar phrase moves the wash level up and releases it in the silent bar"
      (let [during (keep (fn [[t _ level]] (when (< 600 t 2400) level)) levels)
            silent (keep (fn [[t _ level]] (when (< 3700 t 4400) level)) levels)]
        (is (< 0.5 (reduce max during)))
        ;; Neighbour bleed at -24 dB is all that remains in the silent bar.
        (is (< (reduce max silent) (* 0.5 (reduce max during))))))))

(deftest a-stopped-transport-drops-stem-onsets-holds-stem-routes-and-resumes-without-catch-up
  (let [rendered (fixtures/render {:bpm 120.0 :bars 4})
        stopped (atom false) played (atom false)
        transport! (fn [runtime t]
                     (when (and (>= t 2250.0) (not @stopped))
                       (reset! stopped true)
                       (show/submit! runtime :command {:op :transport/set :transport {:playing? false}}))
                     (when (and (>= t 4250.0) (not @played))
                       (reset! played true)
                       (show/submit! runtime :command {:op :transport/set :transport {:playing? true}})))
        {:keys [launches levels model]} (run-stems! rendered transport!)
        beats launches]
    ;; 16 kicks play; the four inside the 2 s stop launch nothing, and the
    ;; transport resumes at beat 4.5, so the rest land on beats 5–12.
    (is (= 12 (count beats)) (pr-str beats))
    (doseq [[expected beat] (map vector (range 1 13) beats)]
      (is (<= 0.0 (- beat expected) 0.125) [expected beat]))
    ;; Kick 4, snare 2 and bass 4 onsets fell inside the stop.
    (is (= 10 (get-in model [:variables :audio :suppressed-onsets])))
    (testing "the guitar-driven level holds through the stop and moves again after play"
      (let [held (keep (fn [[t playing? level]] (when (and (false? playing?) (< 2300 t 4200)) level)) levels)
            after (keep (fn [[t _ level]] (when (< 4300 t 5600) level)) levels)]
        (is (seq held))
        (is (apply = held) (pr-str (distinct held)))
        (is (< 0.0 (first held)))
        (is (not= (first held) (reduce max after)))))))

(deftest studio-cannot-start-a-file-replay
  ;; Studio has no recording picker; a :file path over HTTP is refused before
  ;; anything is opened, and the REPL keeps replay-file!.
  (let [opened (atom 0)
        runtime (show/create-runtime {:model (model) :workspace-options nil
                                      :audio-options {:open-source! (fn [_] (swap! opened inc) (throw (ex-info "no" {})))}})]
    (try
      (let [response ((studio/handler runtime)
                      {:request-method :post :uri "/api/audio/start" :headers {"host" "localhost"}
                       :body (ByteArrayInputStream.
                              (.getBytes (json/write-str {:file "/etc/hosts.wav" :sample-rate 48000 :channels 1
                                                          :runtime-id (:id runtime) :expected-epoch 0}) "UTF-8"))})]
        (is (<= 400 (:status response) 499) (pr-str response))
        (is (re-find #"REPL" (str (:body response))))
        (is (not (:running? (show/audio-action! runtime :status {}))))
        (is (zero? @opened)))
      (finally (show/stop! runtime)))))

(deftest a-guitar-level-turns-a-linked-knob-that-drives-its-links
  ;; The patch turns one knob that drives the wash and the audio LFO (#675/#676).
  (let [knob-id "Guitar Swell"
        rendered (fixtures/render {:bpm 120.0 :bars 4})
        stopped (atom false) played (atom false)
        transport! (fn [runtime t]
                     (when (and (>= t 2250.0) (not @stopped))
                       (reset! stopped true)
                       (show/submit! runtime :command {:op :transport/set :transport {:playing? false}}))
                     (when (and (>= t 4250.0) (not @played))
                       (reset! played true)
                       (show/submit! runtime :command {:op :transport/set :transport {:playing? true}})))
        route! (fn [runtime]
                 (let [lfo (show/submit! runtime :command
                                         {:op :audio-lfo/configure :lfo-id :swell :config {:band :sub}})
                       knob (show/submit! runtime :command
                                          {:op :knob/create :knob-id knob-id :name "Swell"
                                           :links [{:id "wash" :destination {:kind :param :cue-id :wash :param :level}
                                                    :range [0.1 0.9]}
                                                   {:id "band" :destination {:kind :audio-lfo :lfo-id :swell :field :band}
                                                    :range [:sub :full] :envelope {}}]})
                       _ (show/tick! runtime 0.0)
                       {:keys [saved enabled]} (stems/route-knob! runtime :guitar knob-id)]
                   [lfo knob saved enabled]))
        {:keys [levels model view saved]} (run-stems! rendered transport! route!)
        knob-of (fn [m] (get-in m [:knobs :knobs knob-id :value]))]
    (testing "the stem routes the knob, and the REPL view says so"
      (is (= [{:feature :level :knob-id knob-id}]
             (mapv #(dissoc % :route-id) (get-in (last view) [:routes :ports]))))
      (is (= [{:knob-id knob-id :range [0.0 1.0] :base 0.0 :combine :max}]
             (vec (vals (get-in saved [:model :routing :spec :destinations]))))))
    (testing "the guitar phrase turns the knob, and the knob's link moves the wash within its range"
      (let [during (keep (fn [[t _ level]] (when (< 600 t 2200) level)) levels)]
        (is (< 0.4 (reduce max during)))
        (is (every? #(<= 0.1 % 0.9) during) "the link maps the knob onto 0.1–0.9")
        (is (<= 0.0 (knob-of model) 1.0))))
    (testing "the same routed turn commits the audio LFO band in the real owner"
      (let [bands (set (keep (fn [[t _ _ band]] (when (< 600 t 2200) band)) levels))
            held (set (keep (fn [[t playing? _ band]] (when (and (false? playing?) (< 2300 t 4200)) band)) levels))]
        (is (some bands [:low-mid :mid :high :full]) (pr-str bands))
        (is (= 1 (count held)) (pr-str held))))
    (testing "the knob-driven level holds through the stop and moves again after play"
      (let [held (keep (fn [[t playing? level]] (when (and (false? playing?) (< 2300 t 4200)) level)) levels)
            after (keep (fn [[t _ level]] (when (< 4300 t 5600) level)) levels)]
        (is (seq held))
        (is (apply = held) (pr-str (distinct held)))
        (is (not= (first held) (reduce max after)))))))


(deftest a-saved-keyword-audio-port-feeds-each-route-that-shares-it
  (let [source (stem-routes/port-id :guitar :level)
        alias (keyword source)
        unrelated {:kind :control :range [0.0 1.0] :timeout {:beats 4} :min-confidence 0.0}
        spec (-> nil
                 (stem-routes/with-knob-route :guitar :swell {})
                 (stem-routes/with-level-route :guitar :wash :level {}))
        stored (-> spec
                   (assoc :sources {alias (get-in spec [:sources source]) :control/auxiliary unrelated})
                   (update :routes #(mapv (fn [route] (assoc route :source alias)) %)))
        route! (fn [runtime]
                 (let [lfo (show/submit! runtime {:op :audio-lfo/configure :lfo-id :swell :config {:band :sub}})
                       knob (show/submit! runtime {:op :knob/create :knob-id :swell :name "Swell"
                                                  :links [{:id "band" :destination {:kind :audio-lfo :lfo-id :swell :field :band}
                                                           :range [:sub :full] :envelope {}}]})
                       initial (show/submit! runtime :patch-save {:source (pr-str stored)})]
                   (show/tick! runtime 0.0)
                   (let [{:keys [saved enabled]} (stems/route-knob! runtime :guitar :swell)]
                     [lfo knob initial saved enabled])))
        {:keys [levels model]} (run-stems! (fixtures/render {:bpm 120.0 :bars 2}) (fn [_ _]) route!)
        saved (get-in model [:routing :spec])]
    (is (= (mapv :id (:routes stored)) (mapv :id (:routes saved))))
    (is (= [alias alias] (mapv :source (:routes saved))))
    (is (= unrelated (get-in saved [:sources :control/auxiliary])))
    (is (contains? (get-in model [:routing :ports]) source))
    (is (nil? (get-in model [:routing :ports alias])))
    (is (some (fn [[_ _ level]] (> (or level 0) 0.4)) levels) "the cue route receives the observed guitar level")
    (is (some (fn [[_ _ _ band]] (#{:low-mid :mid :high :full} band)) levels)
        "the same port also turns the knob and changes the audio LFO band")))

(deftest saving-a-patch-never-retargets-a-missing-knob-to-its-typed-namesake
  (let [runtime (show/create-runtime {:model (model) :workspace-options nil :recovery false :workers 1
                                      :sink {:send! (fn [_ _])}})
        sample! (fn [time]
                  ((:features! (show/audio-callbacks runtime))
                   {:time-ms time :stems {:guitar {:level 0.75 :onset-count 0}}
                    :capture {:run-id "typed-stem-id"}})
                  (show/tick! runtime (+ time 1.0)))]
    (try
      (doseq [id ["swell" :swell]]
        (is (= :accepted (:status (apply-at! runtime :command {:op :knob/create :knob-id id :name "Swell"} 0.0)))))
      (let [spec (stem-routes/with-knob-route nil :guitar "swell" {})]
        (is (= :accepted (:status (apply-at! runtime :patch-save {:source (pr-str spec)} 0.0))))
        (is (= :accepted (:status (apply-at! runtime :patch-enabled {:enabled? true} 0.0))))
        (sample! 10.0)
        (is (= 0.75 (get-in @(:state runtime) [:model :knobs :knobs "swell" :value])))
        (is (= :accepted (:status (apply-at! runtime :command {:op :knob/remove :knob-id "swell"} 20.0))))
        (let [saved (get-in (show/snapshot runtime) [:patch :spec])
              edited (-> saved (update :revision inc)
                         (assoc-in [:sources (stem-routes/port-id :guitar :level) :timeout] {:beats 8}))]
          (is (= :rejected (:status (apply-at! runtime :patch-save {:source (pr-str edited)} 30.0))))
          (is (= saved (get-in (show/snapshot runtime) [:patch :spec])))
          (sample! 40.0)
          (is (zero? (get-in @(:state runtime) [:model :knobs :knobs :swell :value])))))
      (finally (show/stop! runtime)))))

(deftest a-refused-repl-stem-save-leaves-the-previous-patch-disabled
  (let [runtime (show/create-runtime {:model (model) :workspace-options nil :recovery false :workers 1
                                      :sink {:send! (fn [_ _])}})]
    (try
      (is (= :accepted (:status (apply-at! runtime :command {:op :knob/create :knob-id :swell :name "Swell"} 0.0))))
      (let [{:keys [saved] :as initial} (stems/route-knob! runtime :guitar :swell {:enable? false})]
        (show/tick! runtime 0.0)
        (is (= :accepted (:status (deref saved 1000 ::missing))))
        (is (not (contains? initial :enabled))))
      (let [graph (get-in (show/snapshot runtime) [:patch :spec])
            attempts [(stems/route-knob! runtime :bass :missing)
                      (stems/route-level! runtime :bass :wash :missing)]]
        (show/tick! runtime 10.0)
        (doseq [{:keys [saved enabled]} attempts]
          (let [receipt (deref saved 1000 ::missing)]
            (is (= :rejected (:status receipt)))
            (is (= receipt (deref enabled 1000 ::missing)))))
        (is (= graph (get-in (show/snapshot runtime) [:patch :spec])))
        (is (false? (get-in @(:state runtime) [:model :routing :enabled?])))
        ((:features! (show/audio-callbacks runtime))
         {:time-ms 20.0 :stems {:guitar {:level 0.75 :onset-count 0}}
          :capture {:run-id "rejected-stem-save"}})
        (show/tick! runtime 21.0)
        (is (zero? (get-in @(:state runtime) [:model :knobs :knobs :swell :value]))))
      (finally (show/stop! runtime)))))

(deftest a-stem-and-manual-knob-turn-keep-their-own-modulation-provenance
  (doseq [envelope [nil {:attack {:beats 1}}]]
    (testing (if envelope "enveloped link" "direct link")
      (let [swell {:id :swell :version 1
                   :params {:swell {:type :number :default 0.0 :bounds [0.0 1.0]}}
                   :outputs {:dimmer {:op :param :key :swell}}}
            initial (-> (model)
                        (assoc-in [:registry :effects :swell] swell)
                        (assoc-in [:registry :cues :knob] {:id :knob :version 1 :effect-id :swell}))
            runtime (show/create-runtime {:model initial :workspace-options nil :recovery false
                                          :workers 1 :sink {:send! (fn [_ _])}})
            at! (fn [ms type payload]
                  (let [receipt (show/submit! runtime type payload)]
                    (show/tick! runtime ms)
                    (let [result (deref receipt 3000 {:status :stalled})]
                      (is (= :accepted (:status result)) (pr-str [type result]))
                      result)))
            current #(:model @(:state runtime))]
        (try
          (let [wash (:instance-id (at! 0.0 :command {:op :cue/launch :cue-id :wash}))
                cue (:instance-id (at! 0.0 :command {:op :cue/launch :cue-id :knob}))
                target {:kind :param :cue-id :wash :param :level}
                link (cond-> {:id "dimmer" :range [0.0 1.0] :destination target}
                       envelope (assoc :envelope envelope))]
            (at! 0.0 :command {:op :knob/create :knob-id :swell :name "Swell" :links [link]})
            (at! 0.0 :modulation-start {:id :pulse :seed 4 :every {:beats 1}
                                       :select {:instance-ids [wash]} :params [:level] :ranges {:level [0.1 0.2]}})
            (doseq [route! [#(stems/route-level! runtime :guitar :knob :swell {:range [0.0 0.4]})
                            #(stems/route-knob! runtime :guitar :swell)]]
              (let [{:keys [saved enabled]} (route!)]
                (show/tick! runtime 0.0)
                (is (= :accepted (:status (deref saved 3000 nil))))
                (is (= :accepted (:status (deref enabled 3000 nil))))))
            ((:features! (show/audio-callbacks runtime)) {:time-ms 10.0 :stems {:guitar {:level 0.75 :onset-count 0}}
                                                         :capture {:run-id "stem-provenance"}})
            (show/tick! runtime 20.0)
            (when envelope
              (is (= {:type :patch :origin :patch :patch-id :stems}
                     (get-in (current) [:knobs :knobs :swell :motion "dimmer" :source]))))
            (doseq [time [200.0 400.0 600.0]] (show/tick! runtime time))
            (is (= 0.75 (get-in (current) [:instances wash :params :level])))
            (is (< (abs (- 0.3 (get-in (current) [:instances cue :params :swell]))) 1.0e-9))
            (is (nil? (get-in (current) [:modulation :holds wash :level])))
            (is (number? (get-in (show/snapshot runtime) [:modulation :overrides wash :level])))
            (let [commands (map #(get-in (current) [:control :history % :command])
                                (get-in (current) [:control :history-order]))
                  linked-writes (filter #(and (= :param/set (:op %)) (= wash (:instance-id %))) commands)]
              (is (seq linked-writes))
              (is (every? #(= {:type :patch :origin :patch :patch-id :stems}
                              (select-keys (:source %) [:type :origin :patch-id]))
                          linked-writes)))
            (at! 610.0 :command {:op :knob/set :knob-id :swell :value 0.2})
            (doseq [time [800.0 1000.0 1200.0]] (show/tick! runtime time))
            (is (= 0.2 (get-in (current) [:instances wash :params :level])))
            (is (contains? (get-in (current) [:modulation :holds wash :level]) :until-beat))
            (is (nil? (get-in (show/snapshot runtime) [:modulation :overrides wash :level]))))
          (finally (show/stop! runtime)))))))
