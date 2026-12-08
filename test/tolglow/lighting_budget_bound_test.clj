(ns tolglow.lighting-budget-bound-test
  "An agent may not raise a lighting budget limit the operator bound to a cue
  parameter (#901): not by writing the parameter, launching or ending the cue,
  revising its definition, running a macro or applying a staged draft, directly
  or from a scheduled step, nor through auto, an energy-scene binding or the
  energy autopilot it configured. Each path runs through the real show owner with a
  captured sink; the effective limit is read where Studio and the REPL read it,
  [:variables :lighting/budget :global]."
  (:require [afterglow.control.model :as control]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.composition :as composition]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.integrations.analysis :as analysis]
            [tolglow.lighting-match :as matching]
            [tolglow.studio.actions :as registry-actions]
            [tolglow.knob-candidates :as knob-candidates]
            [tolglow.knob-presets :as knob-presets]
            [tolglow.knobs :as knobs]
            [tolglow.lighting-budget.agent-policy :as policy]
            [tolglow.show :as show]
            [tolglow.show.scene-draft :as scene-draft]))

(def ^:private wash
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(def ^:private bound
  "The operator's limit reads the limit cue's level; with no instance running
  it falls back to 0.9, above what the operator's running instance sets."
  {:cue-id :limit-cue :param :level :default 0.9})

(def ^:private agent-meta {:conversation-id "conversation-1"})

(def ^:private agent-source {:adapter :agent :session-id "conversation-1"})

(def ^:private studio {:adapter :web :session-id "tab"})

(def ^:private repl {:adapter :repl :session-id "repl"})

(defn- live-model []
  (-> (control/new-show
       {:show-id :bound-budget :transport {:playing? true :beat 0.0 :bpm 120.0}
        :registry {:effects {:wash wash}
                   :cues {:limit-cue {:id :limit-cue :effect-id :wash :version 1}
                          :other {:id :other :effect-id :wash :version 1}}}
        :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}
                         {:id :right :universe 1 :address 2 :channels {:dimmer 1}}]}})
      (assoc-in [:settings :lighting-budget] {:enabled? true :global {:limit bound}})
      (composition/save {:id :with-limit :mode :macro :slots [{:cue-id :limit-cue} {:cue-id :other}]})
      (composition/save {:id :without-limit :mode :macro :slots [{:cue-id :other}]})))

(defn- harness
  ([] (harness (live-model)))
  ([model]
   (let [rt (show/create-runtime {:model model :sink {:send! (fn [_ _])} :workspace-options nil})
         clock (atom 0)]
     {:rt rt
      :tick! (fn [] (show/tick! rt (swap! clock + 25)))
      :clock clock})))

(defn- driven
  "Run f, which waits on the owner, while ticking the owner until it answers."
  [{:keys [tick!]} f]
  (let [result (future (f))]
    (loop [n 0]
      (when (and (not (realized? result)) (< n 400))
        (tick!) (Thread/sleep 2) (recur (inc n))))
    (deref result 1000 ::timeout)))

(defn- send!
  "Submit a command as `source` and tick once."
  [{:keys [rt tick!]} source payload]
  (let [reply (show/submit! rt :command (assoc payload :source source))]
    (tick!)
    (deref reply 1000 ::missing)))

(defn- tool-as! [h conversation tool arguments]
  (driven h #(show/dispatch-tool! (:rt h) tool arguments {:conversation-id conversation :run-id (str (random-uuid))
                                                          :command-id (str (random-uuid))})))

(defn- tool! [h tool arguments]
  (driven h #(show/dispatch-tool! (:rt h) tool arguments (assoc agent-meta :run-id (str (random-uuid))
                                                                :command-id (str (random-uuid))))))

(defn- model [{:keys [rt]}] (:model @(:state rt)))

(defn- effective
  "The global limit the allocator applied on the last frame, as a fraction."
  [h]
  ((:tick! h))
  (let [{:keys [limit-watts capacity-watts]} (get-in (model h) [:variables :lighting/budget :global])]
    (/ (Math/round (* 1000.0 (/ limit-watts capacity-watts))) 1000.0)))

(defn- level [h id] (get-in (model h) [:instances id :params :level]))

(defn- clear-level-hold! [{:keys [rt tick!]} id]
  (let [reply (show/clear-holds! rt {:target :param :instance-id id :param :level})]
    (tick!)
    (is (= :accepted (:status (deref reply 1000 ::missing))))))

(defn- refused? [ack]
  (and (= :rejected (:status ack))
       (= :agent-budget-loosening (or (get-in ack [:details :code]) (:code ack)))))

(defn- operator-limit!
  "Launch the operator's limit cue at 0.5 from Studio; return its instance ID."
  [h]
  (let [ack (send! h studio {:op :cue/launch :cue-id :limit-cue :launch {:params {:level 0.5}}})]
    (is (= :accepted (:status ack)))
    (is (= 0.5 (effective h)))
    (:instance-id ack)))

(defn- recent-status [h event-id]
  (some #(when (= event-id (:event-id %)) %) (get-in (show/snapshot (:rt h)) [:schedule :recent])))

(defn- schedule! [h event]
  (let [ack (tool! h "schedule_events" {:events [(assoc event :in {:beats 1})]})]
    (is (= :accepted (:status ack)) (pr-str ack))
    ;; One beat at 120 BPM is 500 ms; let it fire.
    (dotimes [_ 30] ((:tick! h)))
    (recent-status h (:id event))))

(deftest parameter-writes-cannot-raise-a-bound-limit
  (let [h (harness)]
    (try
      (let [id (operator-limit! h)]
        (testing "set_parameter above the operator's value is refused and changes nothing"
          (is (refused? (tool! h "set_parameter" {:instance-id id :param "level" :value 0.8})))
          (is (= 0.5 (level h id)))
          (is (= 0.5 (effective h))))
        (testing "the agent may tighten it and relax its own tightening, never past the operator's value"
          (is (= :accepted (:status (tool! h "set_parameter" {:instance-id id :param "level" :value 0.3}))))
          (is (= 0.3 (effective h)))
          (is (= :accepted (:status (tool! h "set_parameter" {:instance-id id :param "level" :value 0.5}))))
          (is (refused? (tool! h "set_parameter" {:instance-id id :param "level" :value 0.51})))
          (is (= 0.5 (effective h))))
        (testing "another conversation cannot relax the first one's tightening"
          (is (= :accepted (:status (tool! h "set_parameter" {:instance-id id :param "level" :value 0.2}))))
          (is (refused? (driven h #(show/dispatch-tool! (:rt h) "set_parameter" {:instance-id id :param "level" :value 0.4}
                                                        {:conversation-id "conversation-2" :command-id (str (random-uuid))}))))
          (is (= 0.2 (effective h))))
        (testing "a scheduled param/set fires and is refused there"
          (let [outcome (schedule! h {:id "raise" :op "param/set" :instance-id id :param "level" :value 0.9})]
            (is (= :rejected (:status outcome)) (pr-str outcome))
            (is (= :agent-budget-loosening (:code outcome)))
            (is (re-find #"bound to a cue parameter" (str (:message outcome)))))
          (is (= 0.2 (effective h))))
        (testing "a scheduled ramp to a higher level is refused when it would start"
          (let [outcome (schedule! h {:id "swell" :op "param/ramp" :instance-id id :param "level" :to 0.9
                                      :over {:beats 2}})]
            (is (= :rejected (:status outcome)) (pr-str outcome))
            (is (= :agent-budget-loosening (:code outcome))))
          (let [outcomes (set (:recent (tool! h "inspect_schedule" {})))]
            (is (contains? outcomes ["raise" :rejected :agent-budget-loosening]))
            (is (contains? outcomes ["swell" :rejected :agent-budget-loosening])))
          (let [outcomes (set (get-in (show/agent-observation (:rt h)) ["sched" "recent"]))]
            (is (contains? outcomes ["raise" "rejected" "agent-budget-loosening"]))
            (is (contains? outcomes ["swell" "rejected" "agent-budget-loosening"])))
          (is (empty? (get-in (model h) [:event-subscribers :ramps])))
          (dotimes [_ 60] ((:tick! h)))
          (is (= 0.2 (effective h))))
        (testing "a ramp down whose curve overshoots is admitted: the allocator reads only committed values"
          (let [ack (tool! h "schedule_events" {:events [{:id "dip" :op "param/ramp" :instance-id id :param "level" :to 0.0
                                                           :over {:beats 2} :in {:beats 1}
                                                           :curve {:type :cubic-bezier :points [0.1 -6.0 0.5 1.0]}}]})
                seen (vec (repeatedly 80 #(effective h)))]
            (is (= :accepted (:status ack)))
            (is (not= :rejected (:status (recent-status h "dip"))))
            (is (<= (apply max seen) 0.2) "The overshoot never reaches the limit")
            (is (= 0.0 (level h id)))))
        (testing "a ramp down is admitted and lands"
          (let [outcome (schedule! h {:id "fade" :op "param/ramp" :instance-id id :param "level" :to 0.1
                                      :over {:beats 1}})]
            (is (not= :rejected (:status outcome)) (pr-str outcome)))
          (dotimes [_ 60] ((:tick! h)))
          (is (= 0.1 (level h id)))
          (is (= 0.1 (effective h))))
        (testing "an ordinary cancellation still reports its lifecycle reason"
          (is (= :accepted (:status (send! h studio {:op :schedule/post
                                                     :events [{:id "cancelled-by-operator" :at {:bar 8}
                                                               :op :param/set :instance-id id :param :level :value 0.2}]}))))
          (is (= :accepted (:status (send! h studio {:op :schedule/cancel :event-ids ["cancelled-by-operator"]}))))
          (is (= {:status :cancelled :reason :operator-cancel}
                 (select-keys (recent-status h "cancelled-by-operator") [:status :reason :code])))
          (is (contains? (set (:recent (tool! h "inspect_schedule" {})))
                         ["cancelled-by-operator" :cancelled :operator-cancel]))
          (is (contains? (set (get-in (show/agent-observation (:rt h)) ["sched" "recent"]))
                         ["cancelled-by-operator" "cancelled" "operator-cancel"])))
        (testing "Studio and the REPL stay unrestricted"
          (is (= :accepted (:status (send! h studio {:op :param/set :instance-id id :param :level :value 0.8}))))
          (is (= 0.8 (effective h)))
          (is (= :accepted (:status (send! h repl {:op :param/set :instance-id id :param :level :value 0.95}))))
          (is (= 0.95 (effective h))))
        (testing "the operator's write is the new ceiling"
          (is (= :human-held (:code (tool! h "set_parameter" {:instance-id id :param "level" :value 0.9}))))
          (clear-level-hold! h id)
          (is (refused? (tool! h "set_parameter" {:instance-id id :param "level" :value 1.0})))
          (is (= :accepted (:status (tool! h "set_parameter" {:instance-id id :param "level" :value 0.9}))))))
      (finally (show/stop! (:rt h))))))

(deftest a-bound-ceiling-and-an-ordinary-parameter-have-separate-admission-rules
  (let [h (harness (assoc-in (live-model) [:registry :effects :wash :params :detail]
                            {:type :number :default 0.0 :bounds [0.0 1.0]}))
        other-agent (assoc agent-source :session-id "conversation-2")]
    (try
      (let [id (operator-limit! h)
            write! (fn [source param value]
                     (send! h source {:op :param/set :instance-id id :param param :value value}))
            ramp! (fn [source event-id param value]
                    (let [ack (send! h source {:op :param/ramp :event-id event-id :instance-id id
                                              :param param :to value :in {:beats 1/4} :over {:beats 1/4}})]
                      (is (= :accepted (:status ack)) (pr-str ack)))
                    (dotimes [_ 12] ((:tick! h)))
                    (->> (show/schedule (:rt h)) :recent
                         (filter #(= event-id (:event-id %))) last))]
        (testing "direct changes and scheduled ramps share the allowance across agent sessions"
          (is (= :accepted (:status (write! agent-source :detail 0.2))))
          (is (= :completed (:status (ramp! other-agent "detail-ramp" :detail 0.7))))
          (is (= [:rejected :rate-limited]
                 ((juxt :status :code) (write! agent-source :detail 0.9))))
          (is (= 0.7 (get-in (model h) [:instances id :params :detail]))))
        (testing "the bound parameter on the same instance still uses the operator's ceiling"
          (is (= :accepted (:status (write! agent-source :level 0.4))))
          (is (= :accepted (:status (write! agent-source :level 0.3))))
          (is (= :completed (:status (ramp! agent-source "limit-ramp" :level 0.2))))
          (is (= 0.2 (effective h)))
          (is (refused? (write! other-agent :level 0.25)))
          (is (refused? (write! agent-source :level 0.6)))
          (is (= :accepted (:status (write! agent-source :level 0.5))))
          (is (= 0.5 (effective h)))
          (is (< (get-in (model h) [:transport :beat]) 4)
              "Both admission rules were exercised before the bar reset")))
      (finally (show/stop! (:rt h))))))

(deftest rebinding-a-budget-uses-the-current-performer-level
  (doseq [intermediate [0.2 (assoc bound :cue-id :other)]]
    (let [h (harness)
          set-limit! (fn [limit]
                       (let [reply (show/submit! (:rt h) :settings
                                                 {:scope :lighting-budget :origin studio
                                                  :values {:enabled? true :global {:limit limit}}})]
                         ((:tick! h))
                         (is (= :accepted (:status (deref reply 1000 ::missing))))))]
      (try
        (let [id (operator-limit! h)
              set-agent-level! #(tool! h "set_parameter" {:instance-id id :param "level" :value %})]
          (is (= :accepted (:status (set-agent-level! 0.2))))
          (schedule! h {:id "recover-level" :op "param/ramp" :instance-id id :param "level"
                        :to 0.5 :over {:beats 4}})
          (is (= ["recover-level"] (mapv :event-id (get-in (model h) [:event-subscribers :ramps]))))
          (set-limit! intermediate)
          (set-limit! bound)
          (dotimes [_ 85] ((:tick! h)))
          (let [cancelled (last (filter #(= "recover-level" (:event-id %))
                                        (:recent (show/schedule (:rt h)))))]
            (is (= [:cancelled :commit-refused :agent-budget-loosening]
                   ((juxt :status :reason :code) cancelled)))
            (is (contains? (set (:recent (tool! h "inspect_schedule" {})))
                           ["recover-level" :cancelled :commit-refused nil :agent-budget-loosening]))
            (is (contains? (set (get-in (show/agent-observation (:rt h)) ["sched" "recent"]))
                           ["recover-level" "cancelled" "commit-refused" "agent-budget-loosening"])))
          (is (refused? (set-agent-level! 0.5)))
          (is (= 0.2 (effective h)))
          (is (= :accepted (:status (set-agent-level! 0.1))))
          (is (= :accepted (:status (set-agent-level! 0.2)))))
        (finally (show/stop! (:rt h)))))))

(deftest a-relaxed-agent-cap-cannot-unmask-a-raised-parameter
  (let [h (harness)]
    (try
      (let [id (operator-limit! h)]
        (testing "the agent caps the operator's binding at 0.3"
          (is (= :accepted (:status (tool! h "set_lighting_budget" {:limit 0.3}))))
          (is (= 0.3 (effective h))))
        (testing "raising the bound parameter under its own cap is still refused"
          (is (refused? (tool! h "set_parameter" {:instance-id id :param "level" :value 0.95})))
          (is (= 0.5 (level h id))))
        (testing "relaxing the cap returns the operator's value, not more"
          (is (= :accepted (:status (tool! h "set_lighting_budget" {:limit 1.0}))))
          (is (= 0.5 (effective h)))))
      (finally (show/stop! (:rt h))))))

(deftest masked-parameters-cannot-be-raised
  (let [h (harness)]
    (try
      (testing "an older operator instance under a newer one"
        (let [older (:instance-id (send! h studio {:op :cue/launch :cue-id :limit-cue :launch {:params {:level 0.4}}}))
              newer (:instance-id (send! h studio {:op :cue/launch :cue-id :limit-cue :launch {:params {:level 0.5}}}))]
          (is (= 0.5 (effective h)))
          (is (refused? (tool! h "set_parameter" {:instance-id older :param "level" :value 0.95})))
          (is (= :accepted (:status (send! h studio {:op :instance/end :instance-id newer}))))
          (dotimes [_ 10] ((:tick! h)))
          (is (= 0.4 (effective h)) "Ending the newer one exposes the operator's own value")))
      (testing "an operator :min of two bindings"
        (is (= :accepted (:status (send! h studio {:op :cue/launch :cue-id :other :launch {:params {:level 0.6}}}))))
        (let [reply (show/submit! (:rt h) :settings
                                  {:scope :lighting-budget
                                   :values {:enabled? true
                                            :global {:limit {:op :min :default 0.9
                                                             :args [bound {:cue-id :other :param :level :default 0.9}]}}}})]
          ((:tick! h))
          (is (= :accepted (:status (deref reply 1000 ::missing)))))
        (is (= 0.4 (effective h)))
        (let [other (some (fn [[k v]] (when (= :other (:cue-id v)) k)) (:instances (model h)))]
          (is (refused? (tool! h "set_parameter" {:instance-id other :param "level" :value 1.0}))
              "The masked binding cannot be raised either")
          (is (= 0.6 (level h other)))))
      (finally (show/stop! (:rt h))))))

(deftest another-conversation-keeps-an-agents-own-lowering
  (let [h (harness)]
    (try
      (operator-limit! h)
      (let [own (tool-as! h "A" "launch_cue" {:cue-id "limit-cue" :launch {:params {:level 0.3}}})]
        (is (= :accepted (:status own)))
        (is (= 0.3 (effective h)))
        (is (= :accepted (:status (tool-as! h "B" "launch_cue" {:cue-id "other" :launch {:params {:level 0.1}}}))))
        (is (= :accepted (:status (tool-as! h "B" "set_parameter" {:instance-id (:instance-id own) :param "level" :value 0.3})))
            "B writes the same value: nothing moves")
        (is (= :accepted (:status (tool-as! h "A" "stop_instance" {:instance-id (:instance-id own)})))
            "A may still end its own lowering")
        (dotimes [_ 10] ((:tick! h)))
        (is (= 0.5 (effective h))))
      (finally (show/stop! (:rt h))))))

(deftest an-agent-cannot-cut-short-an-operator-fade
  (let [h (harness)]
    (try
      (let [id (operator-limit! h)
            fade (send! h studio {:op :param/ramp :instance-id id :param :level :to 0.1 :over {:beats 8}})]
        (is (= :accepted (:status fade)))
        (dotimes [_ 20] ((:tick! h)))
        (is (= 1 (count (get-in (model h) [:event-subscribers :ramps]))))
        (testing "a write above the fade's target would cancel it, so it is refused"
          (is (= :human-held (:code (tool! h "set_parameter" {:instance-id id :param "level" :value 0.45}))))
          (clear-level-hold! h id)
          (is (refused? (tool! h "set_parameter" {:instance-id id :param "level" :value 0.45})))
          (is (= 1 (count (get-in (model h) [:event-subscribers :ramps])))))
        (testing "a scheduled write is refused the same way when it fires"
          (let [outcome (schedule! h {:id "cut" :op "param/set" :instance-id id :param "level" :value 0.3})]
            (is (= :rejected (:status outcome)) (pr-str outcome))))
        (testing "a write at or below the target is a tightening"
          (is (= :accepted (:status (tool! h "set_parameter" {:instance-id id :param "level" :value 0.05}))))
          (dotimes [_ 200] ((:tick! h)))
          (is (= 0.05 (effective h)))))
      (finally (show/stop! (:rt h))))))

(deftest launches-and-stops-cannot-raise-a-bound-limit
  (let [h (harness)]
    (try
      (let [id (operator-limit! h)]
        (testing "launch_cue with a higher level is refused"
          (is (refused? (tool! h "launch_cue" {:cue-id "limit-cue" :launch {:params {:level 0.8}}})))
          (is (= 1 (count (get-in (model h) [:instances]))))
          (is (= 0.5 (effective h))))
        (testing "stop_instance on the operator's instance would fall back to the binding's default, so it is refused"
          (is (refused? (tool! h "stop_instance" {:instance-id id})))
          (is (= :running (get-in (model h) [:instances id :phase])))
          (is (= 0.5 (effective h))))
        (let [own (tool! h "launch_cue" {:cue-id "limit-cue" :launch {:params {:level 0.3}}})]
          (testing "a lower launch tightens it"
            (is (= :accepted (:status own)))
            (is (= 0.3 (effective h))))
          (testing "with its own launch on top, the agent still cannot end the operator's"
            (is (refused? (tool! h "stop_instance" {:instance-id id})))
            (is (= :running (get-in (model h) [:instances id :phase]))))
          (testing "it may end its own launch, which returns the operator's value"
            (is (= :accepted (:status (tool! h "stop_instance" {:instance-id (:instance-id own)}))))
            (dotimes [_ 10] ((:tick! h)))
            (is (= 0.5 (effective h)))))
        (testing "a scheduled launch with a higher level is refused when it fires"
          (let [outcome (schedule! h {:id "relaunch" :op "cue/launch" :cue-id "limit-cue"
                                      :launch {:params {:level 1.0}}})]
            (is (= :rejected (:status outcome)) (pr-str outcome)))
          (is (= 0.5 (effective h))))
        (testing "a scheduled stop of the operator's instance is refused when it fires"
          (let [outcome (schedule! h {:id "end" :op "instance/end" :instance-id id})]
            (is (= :rejected (:status outcome)) (pr-str outcome)))
          (is (= :running (get-in (model h) [:instances id :phase]))))
        (testing "the operator may end it from Studio, and the REPL may launch higher"
          (is (= :accepted (:status (send! h studio {:op :instance/end :instance-id id}))))
          (dotimes [_ 10] ((:tick! h)))
          (is (= 0.9 (effective h)))
          (is (= :accepted (:status (send! h repl {:op :cue/launch :cue-id :limit-cue :launch {:params {:level 1.0}}}))))
          (is (= 1.0 (effective h)))))
      (finally (show/stop! (:rt h))))))

(def ^:private loud-auto
  "Auto on the limit cue alone, launching it above the operator's value even
  while the operator plays it."
  {:enabled? true :scope {:cue-ids [:limit-cue]} :interval {:beats 1} :yield-to-performers? false
   :launch {:mode :persistent :params {:level 1.0}}})

(defn- submit-as!
  "Submit a message of `type` as `source` and tick once."
  [{:keys [rt tick!]} type source payload]
  (let [reply (show/submit! rt type (assoc payload :source source))]
    (tick!)
    (deref reply 1000 ::missing)))

(defn- auto-refusals [h]
  (into [] (comp (filter #(= :launch-refused (:reason %))) (mapcat :refused) (map :code))
        (get-in (model h) [:auto :reasons])))

(deftest auto-an-agent-configured-cannot-raise-a-bound-limit
  (testing "auto an agent configures launches as that agent, so its launches cannot raise the operator's limit"
    (let [h (harness)]
      (try
        (operator-limit! h)
        (is (= :accepted (:status (tool! h "configure_auto" {:configuration loud-auto}))))
        (is (= agent-source (get-in (model h) [:auto :configured-by])))
        (dotimes [_ 60] ((:tick! h)))
        (is (= 0.5 (effective h)))
        (is (some #{:agent-budget-loosening} (auto-refusals h)) (pr-str (get-in (model h) [:auto :reasons])))
        (testing "an operator plan edit keeps the agent's mark"
          (is (= :accepted (:status (submit-as! h :auto-plan studio {:plan {:max-lit 2}}))))
          (is (= agent-source (get-in (model h) [:auto :configured-by]))))
        (testing "Studio's Stop and Start keep the agent's plan, so they keep its mark"
          (is (= :accepted (:status (submit-as! h :auto studio {:enabled? false :keep-plan? true}))))
          (is (= :accepted (:status (submit-as! h :auto studio (assoc loud-auto :keep-plan? true)))))
          (is (= agent-source (get-in (model h) [:auto :configured-by])))
          (is (= agent-source (get-in (show/snapshot (:rt h)) [:auto :configured-by])) "Studio sees who configured it")
          (dotimes [_ 60] ((:tick! h)))
          (is (= 0.5 (effective h))))
        (finally (show/stop! (:rt h))))))
  (testing "auto an agent configures on a musical line is marked when the line fires"
    (let [h (harness)]
      (try
        (operator-limit! h)
        (is (= :accepted (:status (tool! h "configure_auto" {:configuration loud-auto :at "next-bar"}))))
        (is (nil? (get-in (model h) [:auto :configured-by])) "nothing is installed before the line")
        ;; The next bar at 120 BPM is 2 s away; play through it and a few decisions.
        (dotimes [_ 140] ((:tick! h)))
        (is (= agent-source (get-in (model h) [:auto :configured-by])))
        (is (= 0.5 (effective h)))
        (is (some #{:agent-budget-loosening} (auto-refusals h)) (pr-str (get-in (model h) [:auto :reasons])))
        (finally (show/stop! (:rt h))))))
  (testing "the same auto configured from Studio launches above it"
    (let [h (harness)]
      (try
        (operator-limit! h)
        (is (= :accepted (:status (submit-as! h :auto studio loud-auto))))
        (is (nil? (get-in (model h) [:auto :configured-by])))
        (dotimes [_ 60] ((:tick! h)))
        (is (= 1.0 (effective h)))
        (is (empty? (auto-refusals h)))
        (finally (show/stop! (:rt h)))))))

(def ^:private scene-bound
  "The operator's limit reads the target of the global-reference scene on :front."
  {:cue-id "Lighting scene :front" :param matching/target-param :default 0.4})

(defn- scene-harness []
  (harness (-> (live-model)
               (update-in [:rig :fixtures] (partial mapv #(assoc % :groups [:front])))
               (assoc-in [:settings :lighting-budget :global :limit] scene-bound))))

(defn- energy!
  "Feed one second of a 100 Hz tone at `amplitude` through the real analyzer,
  as captured audio arrives, then play a second of frames."
  [h analyzer offset amplitude]
  (let [t @offset
        result (analysis/analyze @analyzer
                 {:samples (double-array (map #(* amplitude (Math/sin (* % (/ (* 2 Math/PI 100) 48000)))) (range 48000)))
                  :sample-rate 48000.0 :started-at-ms t :received-at-ms (+ t 1000.0)})
        callbacks (show/audio-callbacks (:rt h))]
    (swap! offset + 1000) (reset! analyzer (:state result))
    ((:features! callbacks) (:features result))
    ((:events! callbacks) (:events result))
    (dotimes [_ 40] ((:tick! h)))))

(defn- scene-generation [h]
  (get-in (model h) [:extensions :tolglow.lighting-scenes/control :groups :front :generation]))

(def ^:private energy-binding
  {:op "save" :group-id "front" :target 0.9 :above 0.2 :below 0.08})

(deftest energy-scenes-an-agent-saved-cannot-raise-a-bound-limit
  (let [h (scene-harness) analyzer (atom (analysis/new-analyzer {:energy-event-ms 50})) offset (atom 0)
        cross! (fn [] (energy! h analyzer offset 0.0) (energy! h analyzer offset 0.9))]
    (try
      (is (= :accepted (:status (submit-as! h :lighting-scene studio {:op :apply :group-id :front :target 0.5
                                                                       :brightness-reference :global}))))
      (is (= 0.5 (effective h)))
      (testing "an agent's binding runs as the agent when audio energy crosses it"
        (is (= :accepted (:status (tool! h "configure_energy_scene" energy-binding))))
        (is (= {:agent.energy/front agent-source} (get-in (model h) [:event-subscribers :agent-owners])))
        (cross!)
        (is (= 1 (scene-generation h)) "the operator's scene stays")
        (is (= 0.5 (effective h)))
        (is (= :agent-budget-loosening (get-in (model h) [:event-subscribers :last-error :code]))
            (pr-str (get-in (model h) [:event-subscribers :last-error])))
        (is (= 1 (count (filter #(= :agent.energy/front (:subscriber-id %))
                                (get-in (model h) [:variables :runtime :handler-faults]))))
            "a refused crossing reports once, then waits for energy to fall below the rearm"))
      (testing "an operator's unchanged save keeps the agent's owner; a changed one takes it over"
        (let [saved (first (get-in (model h) [:event-subscribers :subscribers]))]
          (is (= :accepted (:status (submit-as! h :event-subscriber studio {:op :save :subscriber saved}))))
          (is (= agent-source (get-in (model h) [:event-subscribers :agent-owners :agent.energy/front])))
          (is (= :accepted (:status (submit-as! h :event-subscriber studio
                                                {:op :save :subscriber (assoc-in saved [:actions 0 :scene :target] 0.8)}))))
          (is (nil? (get-in (model h) [:event-subscribers :agent-owners])))
          (cross!)
          (is (< 1 (scene-generation h)) "the operator's binding replaced the scene")
          (is (= 0.8 (effective h)))))
      (finally (show/stop! (:rt h))))))

(deftest energy-scenes-an-operator-saved-may-raise-a-bound-limit
  (let [h (scene-harness) analyzer (atom (analysis/new-analyzer {:energy-event-ms 50})) offset (atom 0)]
    (try
      (is (= :accepted (:status (submit-as! h :lighting-scene studio {:op :apply :group-id :front :target 0.5
                                                                       :brightness-reference :global}))))
      (is (= :accepted (:status (submit-as! h :event-subscriber studio
                                            {:op :save :subscriber {:id :lift :match {:type :audio/energy}
                                                                    :actions [{:op :lighting/scene
                                                                               :scene {:op :vary :group-id :front :target 0.9}
                                                                               :gate {:path [:data :audio/energy] :above 0.2 :below 0.08}}]}}))))
      (energy! h analyzer offset 0.0)
      (energy! h analyzer offset 0.9)
      (is (< 1 (scene-generation h)))
      (is (= 0.9 (effective h)))
      (finally (show/stop! (:rt h))))))

(def ^:private bright-autopilot
  {:enabled? true :scope :global :targets {:brightness 1.0 :activity 0.0} :interval {:beats 1}})

(defn- autopilot-harness
  "No instance plays the limit cue, so the operator's limit is the binding's
  0.3 default; the autopilot's only eligible look is the limit cue, at 0.8,
  whose level it then raises."
  []
  (harness (-> (live-model)
               (assoc-in [:settings :lighting-budget :global :limit :default] 0.3)
               (assoc-in [:registry :effects :wash :params :level :default] 0.8)
               (assoc-in [:registry :cues :other :auto?] false))))

(defn- autopilot-peak [h]
  (let [peak (atom 0.0)]
    (dotimes [_ 200] (swap! peak max (effective h)))
    @peak))

(defn- autopilot-launches [h]
  (into [] (keep #(when (and (= :limit-cue (:cue-id %)) (= :autopilot (get-in % [:source :adapter]))) (:id %)))
        (vals (:instances (model h)))))

(deftest energy-autopilots-an-agent-configured-cannot-raise-a-bound-limit
  (testing "an autopilot an agent configured launches as itself but is admitted as that agent"
    (let [h (autopilot-harness)]
      (try
        (is (= 0.3 (effective h)))
        (is (= :accepted (:status (tool! h "configure_energy_autopilot" bright-autopilot))))
        (is (= agent-source (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
        (is (= agent-source (get-in (show/snapshot (:rt h)) [:autopilot :configured-by])) "Studio sees who configured it")
        (is (not (str/includes? (pr-str (show/dispatch-tool! (:rt h) "inspect_show" {} {:conversation-id "conversation-2"})) "conversation-1"))
            "another agent's inspection does not carry this agent's conversation id")
        (is (= 0.3 (autopilot-peak h)))
        (is (empty? (autopilot-launches h)))
        (is (= :agent-budget-loosening (get-in (model h) [:extensions :tolglow.autopilot/run :last-action :code]))
            (pr-str (get-in (model h) [:extensions :tolglow.autopilot/run :last-action])))
        (testing "an operator's edit keeps the mark; a restart or switching it off clears it"
          (is (= :accepted (:status (submit-as! h :settings studio {:scope :autopilot :values {:step 0.2}}))))
          (is (= agent-source (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
          (is (= :accepted (:status (submit-as! h :settings studio {:scope :autopilot :values {:enabled? true}}))))
          (is (nil? (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
          (is (= :accepted (:status (tool! h "configure_energy_autopilot" bright-autopilot))))
          (is (= agent-source (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
          (is (= :accepted (:status (submit-as! h :settings studio {:scope :autopilot :values {:enabled? false}}))))
          (is (nil? (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
          (is (not (contains? (:autopilot (show/snapshot (:rt h))) :configured-by)) "no tag once cleared"))
        (testing "an agent stopping it leaves no mark for the operator's next start"
          (is (= :accepted (:status (tool! h "configure_energy_autopilot" (assoc bright-autopilot :enabled? true)))))
          (is (= :accepted (:status (tool! h "configure_energy_autopilot" {:enabled? false}))))
          (is (nil? (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
          (is (= :accepted (:status (submit-as! h :settings studio {:scope :autopilot :values {:enabled? true}}))))
          (is (nil? (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
          (is (< 0.3 (autopilot-peak h)) "the operator's own run may raise it"))
        (finally (show/stop! (:rt h))))))
  (testing "the same autopilot configured from Studio raises it"
    (let [h (autopilot-harness)]
      (try
        (is (= :accepted (:status (submit-as! h :settings studio {:scope :autopilot :values bright-autopilot}))))
        (is (nil? (get-in (model h) [:extensions :tolglow.autopilot/configured-by])))
        (is (< 0.3 (autopilot-peak h)))
        (is (seq (autopilot-launches h)))
        (finally (show/stop! (:rt h)))))))

(deftest definitions-cannot-raise-a-bound-limit
  (let [h (harness)]
    (try
      (operator-limit! h)
      (testing "put_cue giving the limit cue a higher level is refused"
        (is (refused? (tool! h "put_cue" {:cue {:id "limit-cue" :effect-id "wash" :params {:level 1.0}}})))
        (is (nil? (get-in (model h) [:registry :cues :limit-cue :params]))))
      (testing "publish_effect raising the default the limit cue launches with is refused"
        (let [ack (tool! h "publish_effect" {:definition (-> wash (assoc :version 2) (assoc-in [:params :level :default] 0.95))})]
          (is (refused? ack) (pr-str ack)))
        (is (= 0.0 (get-in (model h) [:registry :effects :wash :params :level :default]))))
      (testing "the operator may revise both"
        (is (= :accepted (:status (send! h studio {:op :cue/put :cue {:id :limit-cue :effect-id :wash :params {:level 0.6}}}))))
        (is (= :accepted (:status (send! h repl {:op :registry/publish :kind :effects
                                                 :definition (assoc-in (assoc wash :version 2) [:params :level :default] 0.95)})))))
      (testing "then the agent may lower the cue's level, not raise it past the operator's"
        (let [ack (tool! h "put_cue" {:cue {:id "limit-cue" :effect-id "wash" :params {:level 0.2}}})]
          (is (= :accepted (:status ack)) (pr-str ack)))
        (is (refused? (tool! h "put_cue" {:cue {:id "limit-cue" :effect-id "wash" :params {:level 0.7}}})))
        (is (= :accepted (:status (tool! h "put_cue" {:cue {:id "limit-cue" :effect-id "wash" :params {:level 0.6}}})))
            "Its own tightening may be relaxed back to the operator's revision"))
      (testing "a definition refusal leaves the running limit alone"
        (is (= 0.5 (effective h))))
      (finally (show/stop! (:rt h))))))

(deftest macros-and-staged-drafts-cannot-raise-a-bound-limit
  (let [h (harness)]
    (try
      (operator-limit! h)
      (testing "an agent may not run a macro that launches the limit cue, directly or scheduled"
        (is (refused? (send! h agent-source {:op :macro/run :macro-id :with-limit})))
        (is (empty? (:composition-runs (model h))))
        (let [outcome (schedule! h {:id "macro" :op "macro/run" :macro-id "with-limit"})]
          (is (= :rejected (:status outcome)) (pr-str outcome)))
        (is (empty? (:composition-runs (model h))))
        (is (= :accepted (:status (send! h agent-source {:op :macro/run :macro-id :without-limit}))) "A macro without it is fine"))
      (testing "a staged draft that launches the limit cue higher is refused when the agent applies it"
        (let [ops [{:op :cue/launch :cue-id :limit-cue :launch {:params {:level 1.0}}}]
              staged (send! h agent-source {:op :scene-draft/stage :draft-id "room" :operations ops})
              applied (send! h agent-source {:op :scene-draft/apply :draft-id "room" :expected-draft-revision (:draft-revision staged)})]
          (is (= :accepted (:status staged)))
          (is (refused? applied) (pr-str applied))
          (is (= 0.5 (effective h)))
          (testing "a grid apply by the agent is refused at the boundary and reported as rejected"
            (is (= :scheduled (:status (send! h agent-source {:op :scene-draft/apply :draft-id "room" :grid {:beats 1}
                                                              :expected-draft-revision (:draft-revision staged)}))))
            (dotimes [_ 40] ((:tick! h)))
            (is (= :rejected (get-in (show/scene-draft (:rt h)) [:last-outcome :status])))
            (is (= :agent-budget-loosening (get-in (show/scene-draft (:rt h)) [:last-outcome :code])))
            (is (= 0.5 (effective h))))
          (testing "and accepted from Studio"
            (is (= :accepted (:status (send! h studio {:op :scene-draft/apply :draft-id "room"
                                                       :expected-draft-revision (:draft-revision staged)}))))
            (is (= 1.0 (effective h))))))
      (testing "the operator may run the macro"
        (is (= :accepted (:status (send! h studio {:op :macro/run :macro-id :with-limit})))))
      (finally (show/stop! (:rt h))))))

(deftest linked-knob-writes-cannot-raise-a-bound-limit
  (let [h (harness)]
    (try
      (operator-limit! h)
      (is (= :accepted (:status (send! h studio {:op :knob/create :knob-id "k" :name "Limit"
                                                 :links [{:id "l" :destination {:kind :param :cue-id :limit-cue :param :level}
                                                          :range [0 1]}]}))))
      (testing "an agent's knob turn commits the knob but refuses the write that would raise the limit"
        (let [ack (tool! h "knob" {:op "set" :knob-id "k" :value 0.9})
              link (first (:links ack))]
          (is (= :rejected (:status link)) (pr-str ack))
          (is (= :agent-budget-loosening (:code link))))
        (is (= 0.5 (effective h))))
      (testing "a lower turn is a tightening"
        (is (= :applied (:status (first (:links (send! h agent-source {:op :knob/set :knob-id "k" :value 0.2}))))))
        (is (= 0.2 (effective h))))
      (testing "Studio's turn raises it"
        (is (= :applied (:status (first (:links (send! h studio {:op :knob/set :knob-id "k" :value 0.9}))))))
        (is (= 0.9 (effective h))))
      (finally (show/stop! (:rt h))))))

(deftest the-policy-is-one-setting
  (let [h (harness)]
    (try
      (let [id (operator-limit! h)]
        (is (= :tighten-only policy/policy) "Tighten-only is the default")
        (with-redefs [policy/policy :unrestricted]
          (is (= :accepted (:status (tool! h "set_parameter" {:instance-id id :param "level" :value 0.8}))))
          (is (= 0.8 (effective h)))))
      (finally (show/stop! (:rt h))))))

;; Classification ------------------------------------------------------------

(defn- source-forms
  ([resource] (source-forms resource 'tolglow.show))
  ([resource ns-name]
   (with-open [reader (java.io.PushbackReader. (io/reader (io/resource resource)))]
     (binding [*read-eval* false *ns* (the-ns ns-name)]
       (doall (take-while #(not= ::eof %) (repeatedly #(read {:eof ::eof :read-cond :allow} reader))))))))

(defn- calls? [form sym]
  (boolean (some #(and (seq? %) (= sym (first %))) (tree-seq coll? seq form))))

(defn- callers
  "The names of the top-level defns in resource whose bodies call sym."
  [resource ns-name sym]
  (into #{} (keep #(when (and (seq? %) ('#{defn defn-} (first %)) (calls? (drop 2 %) sym)) (second %)))
        (source-forms resource ns-name)))

(defn- defn-body* [resource ns-name name]
  (some #(when (and (seq? %) ('#{defn defn-} (first %)) (= name (second %))) %) (source-forms resource ns-name)))

(defn- defn-body [resource name] (defn-body* resource 'tolglow.show name))

(defn- case-keys
  "The dispatch values of the first (case <sym> ...) inside form."
  [form sym]
  (let [found (first (filter #(and (seq? %) (= 'case (first %)) (= sym (second %))) (tree-seq coll? seq form)))
        clauses (drop 2 found)]
    (into #{} (mapcat (fn [k] (if (seq? k) k [k]))) (take-nth 2 (if (odd? (count clauses)) (butlast clauses) clauses)))))

(deftest run-action-cannot-raise-a-bound-limit
  ;; #1326: an agent's run_action reaches only registry actions offered to
  ;; :agent, and never master, blackout or holds; what remains moves no light.
  (let [sample-args (fn [{:keys [params]}]
                      (into {} (map (fn [[k {:keys [type]}]] [k (if (= "boolean" type) true 0.5)])) params))
        agent-ops (set (keep (fn [action]
                               (when (registry-actions/allowed? action :agent)
                                 (:op (registry-actions/surface-command (:id action) (sample-args action) :agent))))
                             registry-actions/command-actions))]
    (is (= #{:transport/set} agent-ops)
        "A new agent-reachable registry op needs a bound-limit regression here")
    (doseq [id [:show/master-set :show/blackout-set :show/clear-holds]]
      (is (:error (registry-actions/surface-command id {:value 1} :agent)) (str id)))))

(def ^:private tool-coverage
  "How each agent tool meets the bound-limit check: the regression that
  drives it, or why it cannot move a bound limit."
  {"inspect_show" :reads "inspect_lighting" :reads "inspect_schedule" :reads "preview_look" :reads
   "inspect_connections" :reads
   ;; Sync, audio capture and frame presentation only; capacity, budget, fog
   ;; and the pause look are refused. The Live cue and parameter mapping
   ;; tables and MIDI control mode, whose later writes run as the adapter,
   ;; stay as the operator saved them (tolglow.connection-tools-test).
   "configure_connections" :no-light-settings
   "set_parameter" `parameter-writes-cannot-raise-a-bound-limit
   "schedule_events" `parameter-writes-cannot-raise-a-bound-limit
   "launch_cue" `launches-and-stops-cannot-raise-a-bound-limit
   "stop_instance" `launches-and-stops-cannot-raise-a-bound-limit
   "put_cue" `definitions-cannot-raise-a-bound-limit
   "publish_effect" `definitions-cannot-raise-a-bound-limit
   ;; Candidate edits and keep create a knob without writing; an audition
   ;; plays on the private Room model. The knob's writes are checked.
   "knob" `linked-knob-writes-cannot-raise-a-bound-limit
   "knob_candidate" `linked-knob-writes-cannot-raise-a-bound-limit
   "cancel_scheduled" :removes-own-events
   "set_lighting_budget" :settings-admit
   "set_lighting_scene" :admit-scene
   "configure_energy_scene" `energy-scenes-an-agent-saved-cannot-raise-a-bound-limit
   "configure_energy_autopilot" `energy-autopilots-an-agent-configured-cannot-raise-a-bound-limit
   "configure_auto" `auto-an-agent-configured-cannot-raise-a-bound-limit
   "run_action" `run-action-cannot-raise-a-bound-limit
   "decide" `decisions-cannot-raise-a-bound-limit})

(def ^:private action-coverage
  "How each scheduled action meets the check when it fires."
  {:param/set `parameter-writes-cannot-raise-a-bound-limit
   :param/ramp `parameter-writes-cannot-raise-a-bound-limit
   :cue/launch `launches-and-stops-cannot-raise-a-bound-limit
   :instance/end `launches-and-stops-cannot-raise-a-bound-limit
   :macro/run `macros-and-staged-drafts-cannot-raise-a-bound-limit
   ;; Value-checked in submit-command like the steps above.
   :effect/launch :submit-command :instance/kill :submit-command :macro/stop :submit-command
   :instance/opacity :submit-command
   :variable/set :submit-command
   :master/set :agent-refused :blackout/set :agent-refused
   :callback :variables-only
   :lighting/scene :admit-scene
   :auto/configure `auto-an-agent-configured-cannot-raise-a-bound-limit})

(def ^:private reducer-call-sites
  "Each Tolglow call into the shared control reducer outside `show/command`,
  with how it meets the check. A new call site fails this test until it is
  classified here."
  {"tolglow/spatial.clj" [4 "the reducer front itself; its callers are classified"]
   "tolglow/event_subscribers.clj" [3 "inside submit-command, whose callers are counted above"]
   "tolglow/composition.clj" [1 "macro launches as :composition; an agent may not start a run with a bound member"]
   "tolglow/show/scene_draft.clj" [2 "staged steps on a private copy; apply-draft runs guard-result for its applier"]
   "tolglow/knob_candidates.clj" [1 "audition writes on the private Room model only"]
   "tolglow/operator_levels.clj" [1 "ends mixer gestures on a save copy and carries only the edit tree forward"]
   "tolglow/lighting_scenes.clj" [1 "scene commands; admit-scene runs admit-bound for the scene's source"]
   "tolglow/routing.clj" [1 "frame-time routing configured by the operator, not an agent"]
   "tolglow/integrations/audio_return.clj" [1 "audio-return voices; source :audio-return"]
   "tolglow/showcase.clj" [1 "showcase launches from the REPL"]
   "tolglow/rig/calibration.clj" [1 "calibration fixture publishes"]
   "tolglow/rig/photometry.clj" [1 "photometry fixture publishes"]
   "tolglow/automation/prediction.clj" [1 "simulated launch on a throwaway copy"]
   "tolglow/authoring/variation_control.clj" [1 "a domain op inside `show/command`"]})

(deftest decisions-cannot-raise-a-bound-limit
  ;; #853: a decision's post is a schedule_events post, its configure parts are
  ;; admitted per part, and its author parts publish as put_cue/publish_effect.
  (let [h (harness)]
    (try
      (let [id (operator-limit! h)
            ack (tool! h "decide" {:id "raise" :post [{:events [{:id "lift" :op "param/set" :instance-id id :param "level"
                                                               :value 0.9 :in {:beats 1}}]}]})]
        (is (= :accepted (:status ack)) (pr-str ack))
        (dotimes [_ 30] ((:tick! h)))
        (let [outcome (recent-status h "lift")]
          (is (= [:rejected :agent-budget-loosening] ((juxt :status :code) outcome)) (pr-str outcome)))
        (is (= 0.5 (effective h)))
        (testing "a configure part that loosens the budget refuses the whole decision"
          (let [refused (tool! h "decide" {:id "loosen" :configure [{:kind "budget" :configuration {:enabled? false}}]
                                           :post [{:events [{:op "variable/set" :variable "mood" :value 1 :in {:beats 1}}]}]})]
            (is (refused? refused) (pr-str refused))
            (is (= 0.5 (effective h))))))
      (finally (show/stop! (:rt h))))))

(deftest every-path-to-a-bound-limit-is-classified
  (testing "every agent tool has a regression or a reason"
    (is (= '#{dispatch-tool!} (callers "tolglow/show.clj" 'tolglow.show 'dispatch-resolved-tool!))
        "The public tool boundary is the sole caller of the classified dispatch")
    (let [tools (into #{} (filter string?) (case-keys (defn-body "tolglow/show.clj" 'dispatch-resolved-tool!) 'tool))]
      (is (= (set (keys tool-coverage)) tools)
          "Classify a new agent tool in tool-coverage, with a regression showing it cannot raise a bound limit")
      (doseq [[tool covered] tool-coverage :when (symbol? covered)]
        (is (resolve covered) (str tool " names a missing regression " covered)))))
  (testing "every scheduled action has a regression or a reason"
    (is (= (set (keys action-coverage)) (set subscribers/actions))
        "Classify a new scheduled action in action-coverage")
    (doseq [[action covered] action-coverage :when (symbol? covered)]
      (is (resolve covered) (str action " names a missing regression " covered))))
  (testing "every message the owner applies passes the owner check"
    (let [cycle (defn-body "tolglow/show.clj" 'owner-cycle!)
          calls (filter #(and (seq? %) (= 'apply-message (first %))) (tree-seq coll? seq cycle))
          checked (filter #{'(admit-bound-message model message applied)} (tree-seq coll? seq cycle))]
      (is (= 1 (count calls)) "The owner applies messages in one place")
      (is (= 1 (count checked)) "and checks each one there")))
  (testing "all owner reducer paths check the bound limit, including generated envelope samples"
    (let [resource "tolglow/show.clj"
          references (frequencies
                      (for [form (filter seq? (source-forms resource))
                            :let [definition? ('#{defn defn-} (first form))
                                  body (if definition? (drop 2 form) form)
                                  owner (if definition? (second form) (first form))]
                            reference (filter '#{command* command-with-budget} (tree-seq coll? seq body))]
                        [owner reference]))
          [short-arity checked-arity] (filter seq? (drop 2 (defn-body resource 'command-with-budget)))]
      (is (= '{[declare command*] 1
               [command* command*] 1
               [command-with-budget command*] 1
               [command-with-budget command-with-budget] 1
               [command command-with-budget] 1
               [owner-cycle! command-with-budget] 1}
             references)
          "Classify any new direct call or callback that could bypass a guard")
      (is (some #{'(knobs/advance-envelopes time-ms command-with-budget)}
                (tree-seq coll? seq (defn-body resource 'owner-cycle!)))
          "Only generated envelope samples bypass new retarget admission")
      (is (= '([model payload time-ms] (command-with-budget model payload time-ms nil)) short-arity))
      (is (= '([model payload time-ms authority]
               (let [result (command* model payload time-ms authority)]
                 (budget-policy/guard-result
                  model (assoc payload :command-id (or (:command-id payload) (get-in result [:ack :command-id]))) result)))
             checked-arity)
          "Even generated samples return the bound-limit guard's result"))
    ;; held-refusal uses the domain reducer to record a rejection; it cannot admit a write.
    (doseq [[reducer expected] '{control/apply-command #{}
                                control/apply-domain-command #{command* held-refusal}
                                spatial/apply-command #{command*}}]
      (is (= expected (callers "tolglow/show.clj" 'tolglow.show reducer))
          (str "A direct " reducer " call in show.clj skips the bound-limit check"))))
  (testing "every caller of the scheduler's submit-command runs the check"
    (let [submitters (callers "tolglow/event_subscribers.clj" 'tolglow.event-subscribers 'submit-command)]
      (is (= '#{submit-command admit-bound-ramp commit-ramp apply-step} submitters)
          "Classify a new submit-command caller and check its result with guard-result")
      (doseq [caller (disj submitters 'submit-command)]
        (is (calls? (defn-body* "tolglow/event_subscribers.clj" 'tolglow.event-subscribers caller) 'budget-policy/guard-result)
            (str caller " submits without the bound-limit check")))))
  (testing "every direct call into the shared reducer is classified"
    (let [root (io/file "src")
          pattern #"\((?:spatial|control)/apply-(?:domain-)?command\b"
          found (into {} (keep (fn [^java.io.File f]
                                 (let [path (str/replace (str (.relativize (.toPath root) (.toPath f))) "\\" "/")
                                       n (count (re-seq pattern (slurp f)))]
                                   (when (and (pos? n) (not= path "tolglow/show.clj")) [path n]))))
                      (filter #(str/ends-with? (str %) ".clj") (file-seq root)))]
      (is (= (update-vals reducer-call-sites first) found)
          "A new or removed reducer call site: classify how it meets the bound-limit check"))))
