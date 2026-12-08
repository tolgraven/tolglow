(ns tolglow.preference-test
  "Operator preference presses (#838) through the real show owner: each binds
  to the agent change it refers to by musical position, weighs 0 without
  attention evidence, and reaches the ledger file once committed."
  (:require [afterglow.control.model :as control]
            [afterglow.time]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.agent-log.writer :as writer]
            [tolglow.preference :as preference]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.show :as show])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private wash
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(def ^:private studio {:adapter :web :session-id "tab"})

(def ^:private push {:adapter :push-3 :session-id "push"})

(defn- live-model []
  (control/new-show
   {:show-id :preferences :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:wash wash}
               :cues {:agent-cue {:id :agent-cue :effect-id :wash :version 1}
                      :operator-cue {:id :operator-cue :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}}))

(defn- temp-ledger []
  (str (io/file (.toFile (Files/createTempDirectory "preference-test" (make-array FileAttribute 0))) "ledger.jsonl")))

(defn- harness [ledger]
  (let [rt (show/create-runtime {:model (live-model) :sink {:send! (fn [_ _])} :workspace-options nil
                                 :preference-ledger ledger})
        clock (atom 0)]
    {:rt rt :tick! (fn [] (show/tick! rt (swap! clock + 25)))}))

(defn- ticks! [{:keys [tick!]} n] (dotimes [_ n] (tick!)))

(defn- driven [{:keys [tick!]} f]
  (let [result (future (f))]
    (loop [n 0]
      (when (and (not (realized? result)) (< n 400))
        (tick!) (Thread/sleep 2) (recur (inc n))))
    (deref result 1000 ::timeout)))

(defn- agent-launch! [h cue-id]
  (driven h #(show/dispatch-tool! (:rt h) "launch_cue" {:cue-id (name cue-id) :launch {:params {:level 0.4}}}
                                  {:conversation-id "conversation-1" :run-id (str (random-uuid))
                                   :command-id (str (random-uuid))})))

(defn- send! [{:keys [rt tick!]} payload]
  (let [reply (show/submit! rt :command payload)]
    (tick!)
    (deref reply 1000 ::missing)))

(defn- press! [h source signal & {:as extra}]
  (send! h (merge {:op :preference/signal :signal signal :source source} extra)))

(defn- model [{:keys [rt]}] (:model @(:state rt)))

(deftest a-press-binds-to-the-agent-change-it-follows
  (let [ledger (temp-ledger)
        h (harness ledger)]
    (try
      (let [launch (agent-launch! h :agent-cue)
            _ (is (= :accepted (:status launch)) (pr-str launch))
            _ (ticks! h 2)
            unattended (press! h push :like)]
        (testing "the press names the agent's launch, and with no operator input it weighs nothing"
          (is (= :accepted (:status unattended)) (pr-str unattended))
          (is (= (:command-id launch) (get-in unattended [:bound :command-id])))
          (is (= :cue/launch (get-in unattended [:bound :op])))
          (is (= 0.0 (:weight unattended))))
        (testing "after an operator input the same press counts"
          (is (= :accepted (:status (send! h {:op :cue/launch :cue-id :operator-cue :source studio}))))
          (ticks! h 2)
          (let [attended (press! h studio :dislike :reason :too-busy)]
            (is (= (:command-id launch) (get-in attended [:bound :command-id])) "an operator launch is not an agent change")
            (is (= 1.0 (:weight attended)))))
        (testing "a tempo change between the decision and the press keeps the credit"
          (is (= :accepted (:status (send! h {:op :transport/set :transport {:bpm 60.0} :source studio}))))
          (ticks! h 20)
          (is (= (:command-id launch) (get-in (press! h push :keep) [:bound :command-id]))))
        (testing "past the credit window nothing is bound, and the press is still kept"
          ;; Two bars at 60 BPM are 8 s.
          (ticks! h 340)
          (let [late (press! h push :like)]
            (is (= :accepted (:status late)))
            (is (nil? (:bound late)))))
        (testing "an agent cannot rate a decision"
          (is (= :operator-only (:code (press! h {:adapter :agent :session-id "conversation-1"} :like)))))
        (testing "an unknown signal or reason is refused"
          (is (= :invalid-signal (:code (press! h push :meh))))
          (is (= :invalid-reason (:code (press! h push :dislike :reason :too-loud)))))
        (testing "the live preference state is never saved"
          (is (contains? (:extensions (model h)) preference/recent-key))
          (is (not (str/includes? (show/export-show-source (:rt h)) "tolglow.preference")))))
      (finally (show/stop! (:rt h))))
    (testing "the ledger holds one event per accepted press, in order"
      (let [records (writer/read-records ledger)]
        (is (= ["like" "dislike" "keep" "like"] (mapv #(get-in % [:signal :type]) records)))
        (is (= ["push-3" "web" "push-3" "push-3"] (mapv #(get-in % [:actor :surface]) records)))
        (is (every? #(= preference/schema-id (:schema %)) records))
        (is (= "too-busy" (get-in records [1 :signal :reason])))
        (is (= "cue/launch" (get-in records [0 :decision :op])))
        (is (nil? (get-in records [3 :decision])))))))

(deftest the-same-press-from-any-surface-is-the-same-event
  (let [h (harness nil)]
    (try
      (agent-launch! h :agent-cue)
      (ticks! h 2)
      (let [m (model h)
            event #(preference/event m {:command-id "press-1" :signal :like :source %})
            strip #(dissoc % :actor)]
        (is (= (strip (event studio)) (strip (event push)) (strip (event {:adapter :repl :session-id "repl"}))))
        (is (= ["web" "push-3" "repl"] (mapv (comp name :surface :actor event) [studio push {:adapter :repl}]))))
      (testing "the REPL helper sends the same command"
        (let [reply (driven h #(show/preference! (:rt h) :like))]
          (is (= :accepted (:status reply)) (pr-str reply))
          (is (some? (get-in reply [:bound :command-id])))))
      (testing "a runtime without a ledger reports none"
        (is (nil? (show/preference-ledger (:rt h)))))
      (finally (show/stop! (:rt h))))))

(deftest credit-windows-follow-the-meter
  (let [model (fn [beat changes]
                {:transport {:beat beat :bpm 120.0 :meter {:beats-per-bar 4 :bars-per-phrase 8}}
                 :extensions {preference/recent-key {:changes changes}}})
        scene {:command-id "scene" :op :lighting/scene :beat 31.5}
        launch {:command-id "launch" :op :cue/launch :beat 21.0}]
    (testing "a section change keeps its phrase and, across a phrase line, the previous bar"
      (is (= "scene" (:command-id (preference/bind (model 32.5 [scene]) 32.5 nil))))
      (is (= "s" (:command-id (preference/bind (model 40.0 [{:command-id "s" :op :lighting/scene :beat 33.0}]) 40.0 nil))))
      (is (nil? (preference/bind (model 70.0 [scene]) 70.0 nil))))
    (testing "an ordinary change has the current and previous bar"
      (is (= "launch" (:command-id (preference/bind (model 27.9 [launch]) 27.9 nil))))
      (is (nil? (preference/bind (model 28.0 [launch]) 28.0 nil))))
    (testing "a named decision binds whatever its position"
      (is (= "launch" (:command-id (preference/bind (model 99.0 [(assoc launch :decision-id "d1")]) 99.0 "d1")))))
    (testing "a seek back clears the recent changes"
      (let [before (model 400.0 [launch])
            after (assoc-in before [:transport :beat] 8.0)]
        (is (not (contains? (:extensions (preference/observe before after {:attention? true})) preference/recent-key)))))))

(deftest a-false-ledger-keeps-none
  (let [rt (show/create-runtime {:model (live-model) :sink {:send! (fn [_ _])} :workspace-options nil
                                 :preference-ledger false})]
    (try (is (nil? (show/preference-ledger rt)))
         (finally (show/stop! rt)))))

(defn- agent-tool! [h tool arguments]
  (driven h #(show/dispatch-tool! (:rt h) tool arguments
                                  {:conversation-id "conversation-1" :run-id (str (random-uuid))
                                   :command-id (str (random-uuid))})))

(deftest an-operators-own-action-implies-an-event
  (let [ledger (temp-ledger)
        h (harness ledger)]
    (try
      (let [launch (agent-launch! h :agent-cue)
            id (:instance-id launch)
            _ (ticks! h 2)
            raise (agent-tool! h "set_parameter" {:instance-id id :param "level" :value 0.8})]
        (is (= :accepted (:status raise)) (pr-str raise))
        (ticks! h 2)
        (testing "pulling the agent's raise back is an override with its magnitude"
          (is (= :accepted (:status (send! h {:op :param/set :instance-id id :param :level :value 0.5 :source studio}))))
          (ticks! h 2))
        (testing "pushing it further the same way is a demonstration"
          (is (= :accepted (:status (send! h {:op :param/set :instance-id id :param :level :value 0.9 :source push}))))
          (ticks! h 2))
        (testing "an operator write the agent had no part in implies nothing"
          (let [own (send! h {:op :cue/launch :cue-id :operator-cue :source studio})]
            (send! h {:op :param/set :instance-id (:instance-id own) :param :level :value 0.3 :source studio})
            (ticks! h 2)))
        (testing "ending the agent's look is an undo of its launch"
          (is (= :accepted (:status (send! h {:op :instance/end :instance-id id :source studio}))))
          (ticks! h 2))
        (show/stop! (:rt h))
        (let [records (writer/read-records ledger)
              by-type (group-by #(get-in % [:signal :type]) records)]
          (is (= ["override" "demonstration" "undo"] (mapv #(get-in % [:signal :type]) records)))
          (is (= (:command-id raise) (get-in by-type ["override" 0 :decision :command-id])))
          (is (< (Math/abs (+ 0.3 (get-in by-type ["override" 0 :signal :magnitude]))) 1e-9))
          (is (= (:command-id launch) (get-in by-type ["undo" 0 :decision :command-id])))
          (is (every? #(= 1.0 (:weight %)) records) "an operator's own action is its attention evidence")
          (is (every? #(true? (get-in % [:signal :derived?])) records))))
      (finally (show/stop! (:rt h))))))

(deftest an-agents-look-left-running-for-a-phrase-survives
  (let [ledger (temp-ledger)
        h (harness ledger)]
    (try
      (let [kept (agent-launch! h :agent-cue)
            _ (send! h {:op :cue/launch :cue-id :operator-cue :source studio})
            undone (agent-launch! h :agent-cue)
            _ (send! h {:op :instance/end :instance-id (:instance-id undone) :source studio})
            _ (ticks! h 4)
            unattended (agent-launch! h :agent-cue)
            {:keys [beats-per-bar bars-per-phrase]} (afterglow.time/normalize-meter (get-in (model h) [:transport :meter]))
            phrase (* beats-per-bar bars-per-phrase)
            started #(double (get-in (model h) [:instances (:instance-id %) :started-at-beat]))
            kept-beat (started kept) unattended-beat (started unattended)]
        ;; A phrase at 120 BPM is phrase/2 seconds; play past it.
        (ticks! h (+ 40 (* phrase 20)))
        (show/stop! (:rt h))
        (let [records (writer/read-records ledger)]
          (is (= [["undo" (:command-id undone)] ["survival" (:command-id kept)] ["survival" (:command-id unattended)]]
                 (mapv (juxt #(get-in % [:signal :type]) #(get-in % [:decision :command-id])) records)))
          (let [[_ attended alone] records]
            (testing "the operator acted after the launch and left it running"
              (is (= 1.0 (:weight attended)))
              (is (= 1.0 (get-in attended [:weight]))))
            (testing "with no operator input since the launch it is kept at weight 0"
              (is (= 0.0 (:weight alone))))
            (testing "each is positioned a phrase of play after its look started, not when a frame noticed"
              (is (< (Math/abs (- (+ kept-beat phrase) (get-in attended [:position :beat]))) 1e-6))
              (is (< (Math/abs (- (+ unattended-beat phrase) (get-in alone [:position :beat]))) 1e-6)))
            (is (= (str "pref/survival/" (:command-id kept)) (:event-id attended)))
            (is (= "left-playing" (get-in attended [:attention :evidence])))
            (is (= 1 (get-in attended [:signal :polarity]))))))
      (finally (show/stop! (:rt h))))))

(deftest a-pressed-look-is-rated-not-survived
  (let [ledger (temp-ledger)
        h (harness ledger)]
    (try
      (let [launch (agent-launch! h :agent-cue)
            phrase (let [{:keys [beats-per-bar bars-per-phrase]}
                         (afterglow.time/normalize-meter (get-in (model h) [:transport :meter]))]
                     (* beats-per-bar bars-per-phrase))]
        (is (= :accepted (:status (press! h studio :dislike))))
        (ticks! h (+ 40 (* phrase 20)))
        (show/stop! (:rt h))
        (is (= [["dislike" (:command-id launch)]]
               (mapv (juxt #(get-in % [:signal :type]) #(get-in % [:decision :command-id])) (writer/read-records ledger)))
            "a dislike without ending the look is not followed by a survival"))
      (finally (show/stop! (:rt h))))))

(deftest a-reroll-rejects-the-candidate-it-replaces
  (let [before {:transport {:beat 10.0 :bpm 120.0} :epoch 0
                :knob-candidates {:candidate {:id "candidate-1" :seed 7}}
                :control {:history {} :history-order []}}
        command {:op :knob-candidate/reroll :command-id "r1" :source studio}
        after (-> before
                  (assoc :knob-candidates {:candidate {:id "candidate-2" :seed 8}})
                  (assoc :control {:history {"r1" {:command command :ack {:status :accepted}}} :history-order ["r1"]}))
        [_ [event]] (preference/take-pending (preference/observe before after {:attention? true}))]
    (is (= :reroll (get-in event [:signal :type])))
    (is (= {:candidate-id "candidate-1" :seed 7} (select-keys (:decision event) [:candidate-id :seed])))
    (testing "without :attention? (the owner's own writes) nothing is implied"
      (is (nil? (second (preference/take-pending (preference/observe before after {:attention? false}))))))))

(deftest a-press-cannot-pose-as-a-derived-event
  (let [model {:transport {:beat 10.0 :bpm 120.0} :show-id :s :epoch 0 :revision 1}
        {:keys [result model]} (preference/apply-operation model {:op :preference/signal :signal :like :command-id "p1"
                                                                  :source studio :bound {:command-id "made-up" :beat 9.0}
                                                                  :derived? true})
        [_ [event]] (preference/take-pending model)]
    (is (nil? (:bound result)))
    (is (= 0.0 (:weight event)))
    (is (false? (get-in event [:signal :derived?])))
    (is (= 1 (get-in event [:signal :polarity])))))

(defn- scripted-presses
  "An :observe-frame that sends the operator's Push presses at fixed beats:
  a like, an end of the first look auto launched for the agent (an undo),
  and a level write on the next one (a demonstration on an agent's look)."
  []
  (let [sent (atom #{})
        send-once! (fn [rt k payload]
                     (when-not (@sent k)
                       (swap! sent conj k)
                       (show/submit! rt :command (assoc payload :command-id (name k) :source push))))]
    (fn [rt {:keys [beat]}]
      (let [looks (->> (vals (get-in @(:state rt) [:model :instances]))
                       (filter #(and (= :auto (get-in % [:source :adapter])) (= :running (:phase %))))
                       (sort-by (comp str :id)))]
        (when (and (>= beat 6.0) (seq looks)) (send-once! rt :press-like {:op :preference/signal :signal :like}))
        (when (and (>= beat 10.0) (first looks))
          (send-once! rt :end-look {:op :instance/end :instance-id (:id (first looks))}))
        (when (and (>= beat 14.0) (first looks))
          (send-once! rt :set-level {:op :param/set :instance-id (:id (first looks)) :param :level :value 0.2})))
      nil)))

(deftest a-replayed-passage-with-scripted-presses-writes-the-same-ledger
  (let [passage (passage/club 670 {:bpm 120 :sections [{:id :groove :kind :groove :bars 6}]})
        run! (fn []
               (let [ledger (temp-ledger)]
                 (rehearsal/run-take passage {:observe-frame (scripted-presses) :preference-ledger ledger})
                 (writer/read-records ledger)))
        records (run!)
        types (mapv #(get-in % [:signal :type]) records)]
    (is (= ["like" "undo" "demonstration"] types) (pr-str records))
    (testing "each binds to an agent decision: auto launching for the agent that configured it"
      (is (every? #(some? (get-in % [:decision :command-id])) records) (pr-str (map :decision records)))
      (is (= "cue/launch" (get-in records [1 :decision :op]))))
    (testing "the position is musical, and the press binds within its credit window"
      (let [{:keys [position decision]} (first records)]
        (is (<= (dec (:bar position)) (:bar decision) (:bar position)))))
    (testing "the same seeds and presses write the same ledger"
      (is (= records (run!))))))
