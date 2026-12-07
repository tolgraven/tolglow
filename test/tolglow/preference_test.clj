(ns tolglow.preference-test
  "Operator preference presses (#838) through the real show owner: each binds
  to the agent change it refers to by musical position, weighs 0 without
  attention evidence, and reaches the ledger file once committed."
  (:require [afterglow.control.model :as control]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.agent-log.writer :as writer]
            [tolglow.preference :as preference]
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
